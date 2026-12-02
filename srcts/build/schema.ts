// The JSON Schemas of types, which core's build writes of its outputs, of a
// JSON board and of its block states, and which a package's build writes of
// the states of its modules, through typeSchemas() from `@blockr/core/build`.
// The file imports nothing but ts-json-schema-generator, since a package's
// build loads it with the build preset.

import { createGenerator, createProgram, DEFAULT_CONFIG, ts } from "ts-json-schema-generator";
import type { Config, Schema } from "ts-json-schema-generator";

/**
 * The options of typeSchemas().
 */
export interface TypeSchemaOptions {
  /**
   * The tsconfig.json with whose compiler options TypeScript reads the file,
   * such as the package's `tsconfig.client.json`.
   * Without one, TypeScript reads it with the options that
   * ts-json-schema-generator sets.
   */
  readonly tsconfig?: string;
  /**
   * Whether the schema of an object allows the properties that the object's
   * type does not declare, where the type gives no index signature.
   * False by default, as in the schema of a block's state, which allows no
   * property but the state args of the block's class.
   */
  readonly additionalProperties?: boolean;
}

/**
 * Reads the file at `path`, and gives the function that returns the JSON
 * Schema of a type that the file exports, by the type's name.
 * So a package's build writes the schema of a module's state, which it ships
 * beside the module, as in
 * `typeSchemas("srcts/head-block/state.ts", { tsconfig: "tsconfig.json" })("State")`.
 * Each exported type that the type names, such as one of core's, is a
 * definition of its own in the schema, which the schema refers to, and a
 * schema that refers to none has no definitions.
 *
 * The comment on a type or a property becomes its description in the schema,
 * and annotations such as `@pattern` and `@minimum` become the keywords of
 * their names.
 * The descriptions come from the comments in the package's own files alone.
 * A type or a property that the package takes from what npm installs, such as
 * core's declarations, keeps its keywords but gets no description, since the
 * reference of the package that declares it documents it.
 * So an edit of a comment in core leaves the schemas of other packages as they
 * are.
 */
export function typeSchemas(path: string, options: TypeSchemaOptions = {}): (type: string) => Schema {
  const config = {
    ...DEFAULT_CONFIG,
    path,
    ...(options.tsconfig === undefined ? {} : { tsconfig: options.tsconfig }),
    expose: "export",
    topRef: false,
    additionalProperties: options.additionalProperties ?? false,
    skipTypeCheck: true,
  } satisfies Config;
  const generator = createGenerator({ ...config, tsProgram: ownComments(createProgram(config)) });

  return (type) => {
    const schema = generator.createSchema(type);
    if (Object.keys(schema.definitions ?? {}).length === 0) {
      delete schema.definitions;
    }
    return schema;
  };
}

// The program that `program` is, but that reads each file it takes from a
// package that npm installs, such as core's declarations, without the text of
// its comments.
// The generator then writes no description from such a file, while the tags of
// its comments, such as `@pattern`, still give their keywords.
// The rest of the files, the package's own and TypeScript's library, stay as
// `program` read them.
// The generator brings a TypeScript of its own, which can differ from the
// package's, so the program is made with the generator's.
function ownComments(program: ts.Program): ts.Program {
  const options = program.getCompilerOptions();
  const host = ts.createCompilerHost(options);
  const read = host.getSourceFile.bind(host);
  host.getSourceFile = (fileName, languageVersion, onError, shouldCreate) => {
    const file = program.getSourceFile(fileName);
    if (file === undefined) return read(fileName, languageVersion, onError, shouldCreate);
    if (!program.isSourceFileFromExternalLibrary(file)) return file;
    return ts.createSourceFile(fileName, withoutText(fileName, file.text, languageVersion), languageVersion);
  };
  return ts.createProgram({ rootNames: program.getRootFileNames(), options, host, oldProgram: program });
}

// The text of a file, with the text of each comment of a block, as /** ... */,
// blanked out up to its first tag.
// The text keeps its length and its line breaks, and each comment its tags.
// TypeScript finds the comments of a node through the node's parents, which
// only a file parsed to set them has before the checker binds it.
function withoutText(
  fileName: string,
  original: string,
  languageVersion: ts.ScriptTarget | ts.CreateSourceFileOptions,
): string {
  const file = ts.createSourceFile(fileName, original, languageVersion, true);
  // The start of the text of each comment, and where its first tag starts, or
  // else the comment's end.
  const blanks = new Map<number, number>();
  const visit = (node: ts.Node): void => {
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
