// srcts/build/modules.ts
import { mkdir, rm, writeFile } from "node:fs/promises";
import { join, relative, resolve } from "node:path";
import {
  bundledPackages,
  inputPackage,
  licenses,
  staticImports,
  themeCheck,
  vendorBundle,
  vendorCheck,
  vendorImports
} from "@blockr/ui/build";
import * as esbuild from "esbuild";

// srcts/util/index.ts
function listing(items) {
  if (items.length <= 1) return items.join("");
  return `${items.slice(0, -1).join(", ")} and ${items.at(-1) ?? ""}`;
}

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
  setup(build2) {
    build2.onResolve({ filter: CORE }, (args) => ({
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

// srcts/build/modules.ts
async function buildModules(options) {
  const root = resolve(options.root);
  const out = resolve(root, options.out);
  const { modules, vendors = [] } = options;
  checkModules(modules);
  await rm(out, { recursive: true, force: true });
  await mkdir(out, { recursive: true });
  const schemas = [];
  for (const { name, schema } of modules) {
    if (schema === null) continue;
    const file = join(out, `${name}.schema.json`);
    await writeFile(file, `${JSON.stringify(schema, null, 2)}
`);
    schemas.push(relative(root, file));
  }
  const bundles = [];
  for (const { file, name } of vendors) {
    bundles.push(await vendorBundle(file, name, { root, out, preset }));
  }
  const common = { absWorkingDir: root, outdir: out, logLevel: "warning", metafile: true };
  const scripts = modules.length === 0 ? void 0 : await esbuild.build({
    ...preset,
    ...common,
    plugins: [vendorImports(bundles), ...preset.plugins, vendorCheck],
    entryPoints: modules.map(({ name, script }) => ({ in: script, out: name }))
  });
  const sheets = modules.flatMap(({ name, stylesheet }) => stylesheet === void 0 ? [] : [{ in: stylesheet, out: name }]);
  const styles = sheets.length === 0 ? void 0 : await esbuild.build({ ...common, bundle: true, plugins: [vendorImports(bundles), vendorCheck], entryPoints: sheets });
  const results = [scripts, styles].filter((result) => result !== void 0);
  if (results.some((result) => result.warnings.length > 0)) {
    throw new Error("esbuild warned, as printed above");
  }
  await themeCheck({
    stylesheets: Object.keys(styles?.metafile.outputs ?? {}).map((file) => join(root, file)),
    code: ownCode(root, scripts?.metafile)
  });
  const metafiles = [...bundles.map(({ metafile }) => metafile), ...results.map(({ metafile }) => metafile)];
  const bundled = new Map(metafiles.flatMap((metafile) => [...bundledPackages(metafile, root)]));
  const listed = await licenses(out, bundled, options.kept === void 0 ? {} : { kept: resolve(root, options.kept) });
  const preload = join(out, "preload.json");
  await writeFile(preload, `${JSON.stringify(staticImports(metafiles), null, 2)}
`);
  return [
    ...metafiles.flatMap((metafile) => Object.keys(metafile.outputs)),
    ...schemas,
    ...listed === void 0 ? [] : [relative(root, listed)],
    relative(root, preload)
  ].sort();
}
function checkModules(modules) {
  const names = modules.map(({ name }) => name);
  const twice = [...new Set(names.filter((name, i) => names.indexOf(name) !== i))];
  if (twice.length > 0) {
    throw new Error(
      twice.length === 1 ? `The name ${listing(twice)} names more than one module, whose files would replace each other.` : `The names ${listing(twice)} each name more than one module, whose files would replace each other.`
    );
  }
  const missing = modules.filter((module) => module.schema === void 0);
  if (missing.length > 0) {
    const names2 = listing(missing.map(({ name }) => name));
    const lacking = missing.length === 1 ? `The module ${names2} names no schema.` : `The modules ${names2} name no schema.`;
    throw new Error(`${lacking} Give each module the JSON Schema that it ships, or null if it ships none.`);
  }
}
function ownCode(root, metafile) {
  const files = /* @__PURE__ */ new Set();
  for (const { inputs } of Object.values(metafile?.outputs ?? {})) {
    for (const [input, { bytesInOutput }] of Object.entries(inputs)) {
      if (bytesInOutput === 0 || input.includes(":") || !/\.[cm]?[jt]sx?$/.test(input)) continue;
      const path = resolve(root, input);
      if (inputPackage(path) === void 0) files.add(path);
    }
  }
  return [...files].sort();
}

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
  buildModules,
  preset,
  typeSchemas
};
