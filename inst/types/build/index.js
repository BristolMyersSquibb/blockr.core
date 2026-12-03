// srcts/build/preset.ts
import { preset as ui } from "@blockr/ui/build";

// srcts/import-map/index.ts
var OTEL_API = "@opentelemetry/api";
var IMPORTS = [
  "@blockr/core/react",
  "@blockr/core/binding",
  "@blockr/core/controls",
  "@blockr/core/components",
  "@blockr/core/ids",
  "@blockr/core/util",
  "@blockr/core/otel",
  OTEL_API
];

// srcts/build/preset.ts
var CORE = new RegExp(`^(${IMPORTS.map((name) => name.replace(/[/.]/g, String.raw`\$&`)).join("|")})$`);
var imports = {
  name: "blockr.core-imports",
  setup(build) {
    build.onResolve({ filter: CORE }, (args) => ({
      path: args.path,
      external: true,
      ...args.path === OTEL_API ? { sideEffects: false } : {}
    }));
  }
};
var preset = {
  ...ui,
  /**
   * The plugins of blockr.ui's preset, after one that leaves each import that
   * core's import map names an import.
   */
  plugins: [imports, ...ui.plugins]
};

// srcts/build/schema.ts
import { createGenerator, createProgram, DEFAULT_CONFIG, ts } from "ts-json-schema-generator";
function typeSchemas(path, options = {}) {
  const config = {
    ...DEFAULT_CONFIG,
    path,
    ...options.tsconfig === void 0 ? {} : { tsconfig: options.tsconfig },
    expose: "export",
    topRef: false,
    additionalProperties: options.additionalProperties ?? false,
    skipTypeCheck: true
  };
  const generator = createGenerator({ ...config, tsProgram: ownComments(createProgram(config)) });
  return (type) => {
    const schema = generator.createSchema(type);
    if (Object.keys(schema.definitions ?? {}).length === 0) {
      delete schema.definitions;
    }
    return schema;
  };
}
function ownComments(program) {
  const options = program.getCompilerOptions();
  const host = ts.createCompilerHost(options);
  const read = host.getSourceFile.bind(host);
  host.getSourceFile = (fileName, languageVersion, onError, shouldCreate) => {
    const file = program.getSourceFile(fileName);
    if (file === void 0) return read(fileName, languageVersion, onError, shouldCreate);
    if (!program.isSourceFileFromExternalLibrary(file)) return file;
    return ts.createSourceFile(fileName, withoutText(fileName, file.text, languageVersion), languageVersion);
  };
  return ts.createProgram({ rootNames: program.getRootFileNames(), options, host, oldProgram: program });
}
function withoutText(fileName, original, languageVersion) {
  const file = ts.createSourceFile(fileName, original, languageVersion, true);
  const blanks = /* @__PURE__ */ new Map();
  const visit = (node) => {
    for (const doc of ts.getJSDocCommentsAndTags(node)) {
      if (ts.isJSDoc(doc)) {
        blanks.set(doc.pos + "/**".length, doc.tags?.[0]?.pos ?? doc.end - "*/".length);
      }
    }
    ts.forEachChild(node, visit);
  };
  visit(file);
  let text = "";
  let at = 0;
  for (const [start, end] of [...blanks].sort(([a], [b]) => a - b)) {
    text += original.slice(at, start) + original.slice(start, end).replace(/[^\n]/g, " ");
    at = end;
  }
  return text + original.slice(at);
}
export {
  preset,
  typeSchemas
};
