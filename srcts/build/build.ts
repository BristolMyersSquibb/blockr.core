// Builds core's client into inst/js, which the R package ships and git keeps,
// since R CMD check and CRAN run no Node. Run: npm run build
//
// - Core's runtime, srcts/runtime/index.ts, is bundled into blockr-core.js.
// - A module, srcts/modules/<name>/index.ts or index.tsx, is bundled into
//   <name>.js on its own, by the build preset of ./preset.ts.
// - Core's React SDK, srcts/react, the components that core draws,
//   srcts/components, its binding, srcts/binding, its controls,
//   srcts/controls, its helpers for ids, srcts/ids, and its plain-data
//   helpers, srcts/util/util.ts, are bundled into files of their own,
//   blockr-core-react.js, blockr-core-components.js, blockr-core-binding.js,
//   blockr-core-controls.js, blockr-core-ids.js and blockr-core-util.js, and
//   so is its OpenTelemetry module, srcts/otel, into blockr-core-otel.js.
//   Each of them is a folder of srcts but the plain-data helpers, which are
//   one file of srcts/util, since that folder holds core's other helpers too.
// - The parts of OpenTelemetry's SDK that the OpenTelemetry module uses, which
//   srcts/otel/sdk.ts names, are bundled, minified, into a file of their own,
//   opentelemetry-<hash>.js, which the module imports by that name, so that
//   blockr-core-otel.js holds core's own code alone.
// - OpenTelemetry's API is bundled, minified, into opentelemetry-api.js, where
//   one of the files above imports it, as core's runtime and that bundle of
//   the SDK do. So the page runs one copy of the API, through which the
//   modules of packages record spans as well.
// - The packages that core's code imports, the signals of
//   @preact/signals-core and the JSON Schema validator of @cfworker/json-schema,
//   are bundled, minified, into one file, vendor-<hash>.js, since the page
//   loads all of them up front.
//   The icons of Lucide that core's UIs draw, which srcts/icons/index.ts
//   lists from `@blockr/ui/icons`, go into that file as well, and no others
//   of the entry's icons.
//   The runtime, the modules and the SDK, the binding, the controls and the
//   OpenTelemetry module import them from that file by its name.
//   So blockr-core.js holds core's own code alone, and the page runs one copy
//   of each package.
//   The vendor check of `@blockr/ui/build` fails the build where one of those
//   files would bundle any other package from node_modules.
// - React, React Aria and blockr.ui's components are blockr.ui's, in files of
//   its own, which the page's import map names beside core's files
//   (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-bundle).
//   So core's files hold none of them, and neither does its vendor file.
// - The runtime, the modules and the SDK, the binding and the controls leave
//   their imports of React, of blockr.ui's components, of React Aria, of
//   OpenTelemetry's API and of each other imports, which the page that R
//   serves resolves through its import map, as core's inst/js/import-map.json
//   and blockr.ui's lay it out. So the page runs one copy of each, and so do a
//   package's modules.
//   The runtime leaves its import of the OpenTelemetry module an import as
//   well, so that a page loads the module only where it imports it.
// - A source in srcts that one of these files imports with import() is
//   bundled, as that file is bundled, into the file beside it that holds the
//   source, and the file imports it by that file's name, as it loads it.
//   Two files hold those sources, as ON_DEMAND below lays out: the block
//   file holds the card of a single block that serve() serves, and the board
//   file what core draws on a board with blockr.ui's components.
//   A file's name is followed by a hash of its content, as in
//   block-3f2a9c1d.js, since R serves a file beside a module at its path,
//   and no browser should run an old copy from its cache.
//   So a page loads that code, and through it what the code imports up
//   front, such as blockr.ui's components, only as the code first runs, as
//   core's runtime loads its forms as it first draws one of them.
//   Otherwise esbuild would put the code into the file that imports it, and
//   the code's imports would load up front with that file
//   (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-bundle).
//   The runtime's import of the OpenTelemetry module is the exception, which
//   it imports by its name, as above.
// - What each file imports up front, the static imports of `@blockr/ui/build`,
//   goes into preload.json.
//   R names those files in the page's head, so that the browser fetches them at
//   once, rather than each once the file that imports it has loaded.
// - An index.css beside either is its stylesheet, built with Tailwind CSS into
//   blockr-core.css or <name>.css, through the Tailwind half of blockr.ui's
//   build preset, which the stylesheet imports as `@blockr/ui/preset.css`.
//   The build then runs the check of that half, themeCheck() of
//   `@blockr/ui/build`, on the stylesheets and on the files that Tailwind
//   scanned for them.
//   So a class that names a colour of Tailwind's palette, or a step that the
//   theme variables lack, fails the build, as does a stylesheet that reads a
//   variable of blockr.ui's that its list lacks.
// - Each output type in srcts/types/outputs.ts gets its JSON Schema in
//   inst/outputs, by which R writes the outputs of its class.
// - A JSON board, JsonBoard in srcts/types/board.ts, gets its JSON Schema in
//   inst/board, by which R writes the board an app script built.
// - The schema of each of core's board options, in srcts/options/schemas.ts,
//   goes beside the board option's module, srcts/modules/<name>-option, into
//   <name>-option.schema.json, where <name> is the board option's id with
//   dashes, by which R writes the value of one that an app script gives.
// - A block class's UI module whose folder holds a state.ts
//   ships the JSON Schema of the block's state beside it,
//   as <name>.schema.json, from the type State that the file exports.
//   R writes the state of the blocks it builds by it.
//   That schema, and those of the outputs and of a JSON board, come from
//   typeSchemas(), which a package's build imports from `@blockr/core/build`
//   for the schemas of its own modules' states.
// - The types that modules are written against, srcts/index.ts, and the stubs
//   of the hosts, srcts/stubs/index.ts, go into inst/types, which a package's
//   build resolves as `@blockr/core`, and so do core's React SDK, srcts/react,
//   the components that core draws, srcts/components, its binding,
//   srcts/binding, and the build preset with typeSchemas(), srcts/build, each
//   as the export of its name, such as `@blockr/core/react`: their
//   declarations, the SDK, the components and the binding bundled for a
//   package's tests, whose build leaves its imports of them to the page's
//   import map, the preset and typeSchemas() bundled for a package's build,
//   with the preset of blockr.ui left an import, the stubs bundled for a test
//   runner, and the package.json that names them.
//   That package.json names React, React Aria's components and
//   OpenTelemetry's API as its peers.
//   The bundles leave their imports of blockr.ui an import, which a package
//   resolves to the `@blockr/ui` that blockr.core::install_js_types()
//   installs beside `@blockr/core`.
//   It names @preact/signals-core and @cfworker/json-schema as its
//   dependencies, since core's code imports them beside React, and
//   ts-json-schema-generator, which typeSchemas() imports.
//   The bundles leave each package that it names an import, which a
//   package's tests resolve to the copy that npm installs with `@blockr/core`.
//   So the stubs hold core's own code alone.
//   The controls, srcts/controls/index.ts, go there as the SDK does,
//   as `@blockr/core/controls`, for a package that writes its modules without
//   React.
//   So do the helpers for ids, srcts/ids/index.ts, as `@blockr/core/ids`,
//   and the plain-data helpers, srcts/util/util.ts, as `@blockr/core/util`,
//   which go there beside the declarations of srcts/util/util.ts, as
//   util/util.js.
// - The licenses of what the files in inst/js, inst/types and inst/ids hold
//   from other projects go into LICENSES in each of these directories.
//   Each has a line for each package from node_modules, with its version, its
//   author where its package.json names one, and the files that hold its code.
//   Each project whose work one of core's own sources holds gets a line too,
//   as COPIED names it, such as the word lists that the words of ids are
//   picked from.
//   The text of a license follows the lines that share it.
//   Tailwind CSS counts as a package of each stylesheet, since it writes them.
//   A package that npm installs without a license file takes the one in
//   srcts/build/licenses under its name.
//   The build fails for a package with neither, so that no code ships without
//   its license.
//
// - The words that ids are made of, in srcts/store/words.ts, go into inst/ids,
//   one word a line, for R's rand_names() to draw from as the client's
//   mintId() does.
//
// The build owns inst/js and inst/types and empties them first, so that
// nothing is left of a module that is gone. In inst/outputs and inst/board, it
// owns the schemas only, and in inst/ids the files of words and LICENSES.

import { createHash } from "node:crypto";
import { existsSync, readFileSync } from "node:fs";
import { mkdir, readdir, readFile, rm, writeFile } from "node:fs/promises";
import { dirname, join, relative, resolve } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import tailwindcss from "@tailwindcss/postcss";
import * as esbuild from "esbuild";
import postcss from "postcss";
import ts from "typescript";
import { staticImports, themeCheck, vendorCheck } from "@blockr/ui/build";
import { IMPORTS, importFile, OTEL_API } from "../import-map/index.ts";
import type { Import } from "../import-map/index.ts";
import { listing } from "../util/index.ts";
import { preset } from "./preset.ts";
import { typeSchemas } from "./schema.ts";

// Core's repo, whose node_modules holds the packages that the build writes
// into inst/js.
const repo = resolve(dirname(fileURLToPath(import.meta.url)), "../..");

interface Entry {
  name: string;
  dir: string;
}

// The file a module's directory starts from, index.ts or, where it draws
// with React, index.tsx.
function entryFile(dir: string): string {
  const tsx = join(dir, "index.tsx");
  return existsSync(tsx) ? tsx : join(dir, "index.ts");
}

// Core's runtime and its modules, each by the name of the file it is bundled
// into and its directory.
async function entries(src: string): Promise<{ runtime: Entry; modules: Entry[] }> {
  const modules = join(src, "modules");
  const dirs = existsSync(modules)
    ? await readdir(modules, { withFileTypes: true })
    : [];
  return {
    runtime: { name: "blockr-core", dir: join(src, "runtime") },
    modules: dirs
      .filter((dir) => dir.isDirectory())
      .map((dir) => ({ name: dir.name, dir: join(modules, dir.name) })),
  };
}

// Builds a stylesheet with Tailwind CSS, unminified, resolving its imports,
// such as `@blockr/ui/preset.css`, and the files that its `@source` names from
// the stylesheet's directory.
// It returns the stylesheet and the files that Tailwind scanned for classes, by
// their paths.
// Tailwind reports each of those files to PostCSS as a dependency of the
// stylesheet, beside each stylesheet that the stylesheet imports.
export async function stylesheet(file: string): Promise<{ css: string; scanned: string[] }> {
  const plugin = tailwindcss({
    base: dirname(file),
    optimize: { minify: false },
  });
  const result = await postcss([plugin]).process(await readFile(file, "utf8"), {
    from: file,
  });
  const scanned = result.messages
    .filter((message) => message.type === "dependency")
    .map((message) => (message as { file?: unknown }).file)
    .filter((path): path is string => typeof path === "string" && !path.endsWith(".css"));
  return { css: result.css, scanned: [...new Set(scanned)].sort() };
}

// Bundles code that core ships from other projects, minified and with its
// license comments, into one file in `out`, which it resolves from core's
// repo, and returns the file's name and the imports that the file leaves to
// the page's import map, those that `input` names external.
// It returns what the file holds from other projects too, as
// licensedSources() gives it.
// The name holds a hash of the content, as vendor-3f2a9c1d.js, so that no
// browser runs an old copy from its cache, since what imports the file imports
// it by that name.
// A file that the import map names, which R serves at a URL that holds a hash
// of the content, is named as given instead.
async function vendored(
  out: string,
  name: string,
  input: Pick<esbuild.BuildOptions, "stdin" | "entryPoints" | "nodePaths" | "external">,
  hashed = true,
): Promise<{ file: string; imports: string[]; sources: string[] }> {
  const result = await esbuild.build({
    absWorkingDir: repo,
    ...input,
    bundle: true,
    write: false,
    metafile: true,
    format: "esm",
    platform: "browser",
    target: preset.target,
    define: preset.define,
    minify: true,
    legalComments: "inline",
    logLevel: "warning",
  });
  if (result.warnings.length > 0) {
    throw new Error("esbuild warned, as printed above");
  }

  const text = result.outputFiles[0]?.text ?? "";
  const file = hashed ? hashedFile(name, text) : `${name}.js`;
  await writeFile(join(out, file), text);
  return {
    file,
    imports: externalImports(result.metafile),
    sources: [...licensedSources(result.metafile, repo).values()].flat(),
  };
}

// The name of a file that holds the code given, with a hash of the code, as
// vendor-3f2a9c1d.js, which changes whenever the code does.
function hashedFile(name: string, code: string): string {
  return `${name}-${createHash("sha256").update(code).digest("hex").slice(0, 8)}.js`;
}

// The imports that the files of a build leave imports, by their specifiers.
function externalImports(metafile: esbuild.Metafile): string[] {
  return Object.values(metafile.outputs).flatMap((output) =>
    output.imports.flatMap((entry) => (entry.external === true ? [entry.path] : [])),
  );
}

// What each file of a build holds from other projects, by the file's path:
// the directory of each package from node_modules whose code it bundles, and
// each of core's sources that COPIED names. The metafile gives each path from
// `dir`, the working directory of the build, whose srcts holds core's sources.
// An input that puts no code into the file counts for none, as a module that
// only passes on another's exports, such as `@blockr/ui/icons`, which passes
// on Lucide's icons.
function licensedSources(metafile: esbuild.Metafile, dir: string): Map<string, string[]> {
  const src = join(dir, "srcts");
  const bundled = new Map<string, string[]>();
  for (const [output, { inputs }] of Object.entries(metafile.outputs)) {
    const sources = new Set(
      Object.entries(inputs).flatMap(([input, { bytesInOutput }]) => {
        if (bytesInOutput === 0) return [];
        const found = /^(.*node_modules\/(?:@[^/]+\/)?[^/]+)\//.exec(input)?.[1];
        if (found !== undefined) return [resolve(dir, found)];
        const file = resolve(dir, input);
        return COPIED.has(relative(src, file)) ? [file] : [];
      }),
    );
    if (sources.size > 0) bundled.set(resolve(dir, output), [...sources]);
  }
  return bundled;
}

// The packages that core's code imports, which the build bundles into
// vendor-<hash>.js, rather than into each file that imports them.
// A package that core's code starts to import goes here, or the vendor check
// fails the build.
const VENDOR_IMPORTS = ["@preact/signals-core", "@cfworker/json-schema"] as const;

// The module of core's code that lists the icons of Lucide that core's UIs
// draw, from @blockr/ui/icons, which offers some 2,100 of them, and the one
// module that imports them
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.3#the-icons).
// The build bundles what it exports into vendor-<hash>.js, so that the vendor
// file holds those icons alone, and core's own files import them from there.
function iconsEntry(src: string): string {
  return join(src, "icons", "index.ts");
}

// Bundles the packages that VENDOR_IMPORTS names, and the icons that
// srcts/icons/index.ts exports, where srcts holds that file, into one minified
// file in `out`, as vendor-3f2a9c1d.js, and returns its name and what it holds
// from other projects.
// The file exports the names of the packages and of the icons as they are,
// which core's code imports.
async function vendorBundle(src: string, out: string): Promise<{ file: string; sources: string[] }> {
  const icons = iconsEntry(src);
  return vendored(out, "vendor", {
    stdin: {
      contents: [...VENDOR_IMPORTS, ...(existsSync(icons) ? [icons] : [])]
        .map((name) => `export * from ${JSON.stringify(name)};`)
        .join("\n"),
      resolveDir: repo,
      loader: "js",
    },
    nodePaths: [join(repo, "node_modules")],
  });
}

// Leaves each import of a package that VENDOR_IMPORTS names, and each import
// of srcts/icons/index.ts, an import of the vendor file, `file`, by its name
// beside the file that imports it.
// The packages have no side effects, as their package.json files say, and
// neither have the icons.
// So a file that imports none of their names, as from code of core's that it
// bundles, keeps no import of the vendor file.
function vendorImports(src: string, file: string): esbuild.Plugin {
  const names: readonly string[] = VENDOR_IMPORTS;
  const icons = iconsEntry(src);
  const vendor = { path: `./${file}`, external: true, sideEffects: false };
  return {
    name: "blockr.core-vendor-imports",
    setup(build) {
      build.onResolve({ filter: /^[^./]/ }, (args) => (names.includes(args.path) ? vendor : undefined));
      build.onResolve({ filter: /^\.\.?\// }, (args) => (resolve(args.resolveDir, args.path) === icons ? vendor : undefined));
    },
  };
}

// Core's libraries for modules, each by its name in the import map and the
// file of its source in srcts, and its OpenTelemetry module, which the
// runtime imports by its name too.
const LIBRARIES = [
  ["@blockr/core/react", "react/index.ts"],
  ["@blockr/core/binding", "binding/index.ts"],
  ["@blockr/core/controls", "controls/index.ts"],
  ["@blockr/core/components", "components/index.ts"],
  ["@blockr/core/ids", "ids/index.ts"],
  ["@blockr/core/util", "util/util.ts"],
  ["@blockr/core/otel", "otel/index.ts"],
] as const;

// Maps the imports in core's sources of core's React SDK, its components, its
// binding, its controls, its helpers for ids and its plain-data helpers, from
// their sources in srcts, to their names in the import map, which the preset
// leaves imports.
// Core's code imports the plain-data helpers through srcts/util/index.ts,
// which takes them from srcts/util/util.ts, so that import is the one mapped.
// The build of a library bundles the library's own sources, which `own` names.
// No library does anything as it loads.
// So a file that uses none of a library's names keeps no import of it.
// That matters for srcts/util/index.ts: a file may take a helper for ids from
// it, and use none of the plain-data helpers that it takes from
// srcts/util/util.ts.
function sourceImports(src: string, own?: Import): esbuild.Plugin {
  const libraries: readonly (readonly [Import, string])[] = LIBRARIES;
  const names = new Map(
    libraries.filter(([name]) => name !== own).map(([name, file]) => [join(src, file), name] as const),
  );
  return {
    name: "blockr.core-source-imports",
    setup(build) {
      build.onResolve({ filter: /^\.\.?\// }, async (args) => {
        const name = names.get(resolve(args.resolveDir, args.path));
        if (name === undefined) return undefined;
        return { ...(await build.resolve(name, { kind: args.kind, resolveDir: args.resolveDir })), sideEffects: false };
      });
    },
  };
}

// The files that hold the sources in srcts that core's code imports with
// import(), as the header describes, each by its name, with its sources by
// their paths in srcts.
// A page loads such a file as core first draws one of the UIs that it holds,
// and with it what the file imports up front. So a file holds UIs that a page
// draws together, and a page draws either a board or a single block that
// serve() serves:
// - The block file holds the card in which core draws a single block
//   (../page/alone.ts), so a board never loads it.
// - The board file holds what core draws on a board with blockr.ui's
//   components: its dialog of advanced actions, the advanced actions of its
//   board actions and the UIs of its board options.
//   The card draws none of them, so a single block loads the file only where
//   its UI draws one of them.
//   The first of them that a page draws loads blockr.ui's components and React
//   Aria, many times the size of all of them, so a file for each would spare
//   a page little.
const ON_DEMAND: Readonly<Record<string, readonly string[]>> = {
  block: ["page/card.tsx"],
  board: [
    "actions/dialog.tsx",
    "actions/inputs.tsx",
    "actions/link-form.tsx",
    "actions/stack-form.tsx",
    "options/ui.tsx",
    "picker/index.ts",
  ],
};

// Bundles each source in srcts that one of core's files imports with import()
// into the file of ON_DEMAND that holds it, as the header describes. It gives
// these:
// - The plugin that plugin() makes, which leaves each such import an import
//   of the file that holds the source, by the file's name.
// - The metafile of each file that it wrote, which metafiles() gives.
// A file exports what each of its sources exports, by the same names, so that
// an import() of a source finds what it imports. So a file of which two
// sources export one name fails the build, where esbuild would silently
// export neither.
// So does a source that core's code imports with import() and that no file
// holds.
// The build of such a file runs the plugins that `plugins` gives, so that the
// file imports React, blockr.ui, core's libraries and core's vendor file as
// the file that imports it does.
// Those plugins hold this one too, so a source that the file imports with
// import() comes from the file that holds it in turn, or from the file itself
// where it holds the source, which then bundles the source as esbuild would.
// Each file is written once, however many files import its sources, and
// holds those of its sources that srcts holds.
// Each build knows the chain of files whose builds led to it. So a file that
// imports itself with import(), through other files, fails the build, where
// the builds would otherwise wait on each other without end.
interface Apart {
  plugin(chain: readonly string[]): esbuild.Plugin;
  metafiles(): readonly esbuild.Metafile[];
}

function apart(
  root: string,
  options: esbuild.BuildOptions & { readonly outdir: string; readonly metafile: true },
  plugins: (chain: readonly string[]) => esbuild.Plugin[],
): Apart {
  const src = join(root, "srcts");
  // The name of the file that holds each source, by the source's path.
  const holders = new Map(
    Object.entries(ON_DEMAND).flatMap(([name, sources]) => sources.map((source) => [join(src, source), name] as const)),
  );
  const files = new Map<string, Promise<string>>();
  const metafiles: esbuild.Metafile[] = [];

  async function write(name: string, chain: readonly string[]): Promise<string> {
    const sources = (ON_DEMAND[name] ?? []).filter((source) => existsSync(join(src, source)));
    // The source that exports each name, by the name.
    const exporters = new Map<string, string>();
    const reexports: string[] = [];
    for (const source of sources) {
      const alone = await esbuild.build({ ...options, plugins: plugins(chain), entryPoints: [join(src, source)], write: false });
      const names = Object.values(alone.metafile.outputs).flatMap((output) => output.exports);
      for (const exported of names) {
        const other = exporters.get(exported);
        if (other !== undefined) {
          throw new Error(`srcts/${other} and srcts/${source} both export ${exported}, and the ${name} file, which holds both, can export it only once.`);
        }
        exporters.set(exported, source);
      }
      reexports.push(`export { ${names.join(", ")} } from ${JSON.stringify(`./${source}`)};\n`);
    }
    const result = await esbuild.build({
      ...options,
      plugins: plugins(chain),
      stdin: { contents: reexports.join(""), resolveDir: src, sourcefile: name, loader: "ts" },
      write: false,
    });
    if (result.warnings.length > 0) {
      throw new Error("esbuild warned, as printed above");
    }
    const [output, ...others] = result.outputFiles;
    const [built] = Object.values(result.metafile.outputs);
    if (output === undefined || built === undefined || others.length > 0) {
      throw new Error(`The build of the ${name} file, which holds sources that core's code imports with import(), wrote other files than one module.`);
    }
    const file = hashedFile(name, output.text);
    await writeFile(join(options.outdir, file), output.text);
    metafiles.push({ inputs: result.metafile.inputs, outputs: { [relative(root, join(options.outdir, file))]: built } });
    return file;
  }

  return {
    plugin: (chain) => ({
      name: "blockr.core-apart",
      setup(build) {
        build.onResolve({ filter: /^\.\.?\// }, async (args) => {
          if (args.kind !== "dynamic-import") return undefined;
          const source = resolve(args.resolveDir, args.path);
          if (relative(src, source).startsWith("..")) return undefined;
          const name = holders.get(source);
          if (name === undefined) {
            throw new Error(
              `${relative(root, args.importer)} imports ${relative(root, source)} with import(), but no file of ON_DEMAND in srcts/build/build.ts holds it.`,
            );
          }
          if (name === chain.at(-1)) return undefined;
          if (chain.includes(name)) {
            const through = chain.slice(chain.indexOf(name) + 1);
            throw new Error(
              `The ${name} file imports itself with import(), through the ${listing(through)} ${through.length === 1 ? "file" : "files"}, as ${relative(root, args.importer)} imports ${relative(root, source)}, so core's build would wait for it without end.`,
            );
          }
          let file = files.get(name);
          if (file === undefined) {
            file = write(name, [...chain, name]);
            files.set(name, file);
          }
          return { path: `./${await file}`, external: true };
        });
      },
    }),
    metafiles: () => metafiles,
  };
}

// Bundles the parts of OpenTelemetry's SDK that srcts/otel/sdk.ts names into
// one file in `out`, as opentelemetry-3f2a9c1d.js, as it bundles React, and
// returns its name with the imports that it leaves to the import map and what
// it holds from other projects, or writes nothing where srcts holds no such
// file.
// The bundle leaves its imports of OpenTelemetry's API imports, so that the
// SDK records through the API that core's runtime and the modules of packages
// use.
async function otelSdk(
  src: string,
  out: string,
): Promise<{ file: string; imports: string[]; sources: string[] } | undefined> {
  const entry = join(src, "otel", "sdk.ts");
  if (!existsSync(entry)) return undefined;
  return vendored(out, "opentelemetry", { entryPoints: [entry], nodePaths: [join(repo, "node_modules")], external: [OTEL_API] });
}

// Bundles OpenTelemetry's API into the file in `out` that the import map names
// for it, opentelemetry-api.js, with its default export too, and returns the
// file's name and what it holds from other projects.
async function otelApi(out: string): Promise<{ file: string; sources: string[] }> {
  return vendored(
    out,
    importFile(OTEL_API).replace(/\.js$/, ""),
    {
      stdin: {
        contents: `export * from ${JSON.stringify(OTEL_API)};\nexport { default } from ${JSON.stringify(OTEL_API)};\n`,
        resolveDir: repo,
        loader: "js",
      },
    },
    false,
  );
}

// Fails where a file other than core's runtime holds core's table of ids,
// srcts/util/interned.ts, as a module or a library of core's would where it
// made an id itself, and so would a file of the UIs that core loads as it
// first draws them (apart(), above). A copy of the table makes ids of its own,
// which are never === to core's, so each file but the runtime takes its ids
// from CoreApi's id() or from a host's id().
function tableCheck(root: string, src: string, out: string, runtime: Entry, metafiles: readonly esbuild.Metafile[]): void {
  const table = relative(root, join(src, "util", "interned.ts"));
  const own = relative(root, join(out, `${runtime.name}.js`));
  for (const metafile of metafiles) {
    for (const [file, output] of Object.entries(metafile.outputs)) {
      if (file !== own && (output.inputs[table]?.bytesInOutput ?? 0) > 0) {
        throw new Error(
          `The build put core's table of ids, ${table}, into ${file}. A copy of the table makes ids of its own, which are never === to core's, so take the ids there from CoreApi's id() or from a host's id().`,
        );
      }
    }
  }
}

// Leaves the OpenTelemetry module's import of srcts/otel/sdk.ts an import of
// the file that otelSdk() wrote, by its name beside the module.
function vendoredSdk(src: string, file: string): esbuild.Plugin {
  const sdk = join(src, "otel", "sdk.ts");
  return {
    name: "blockr.core-otel-sdk",
    setup(build) {
      build.onResolve({ filter: /^\.\.?\// }, (args) =>
        resolve(args.resolveDir, args.path) === sdk ? { path: `./${file}`, external: true } : undefined,
      );
    },
  };
}

export async function build(root: string): Promise<string[]> {
  const out = join(root, "inst", "js");
  const src = join(root, "srcts");
  const { runtime, modules } = await entries(src);

  await rm(out, { recursive: true, force: true });
  await mkdir(out, { recursive: true });

  const options = {
    ...preset,
    absWorkingDir: root,
    outdir: out,
    logLevel: "warning",
    metafile: true,
  } satisfies esbuild.BuildOptions;
  const vendor = await vendorBundle(src, out);
  const plugins = (own?: Import, chain: readonly string[] = []) => [
    vendorImports(src, vendor.file),
    sourceImports(src, own),
    apartFiles.plugin(chain),
    ...preset.plugins,
    vendorCheck,
  ];
  const apartFiles = apart(root, options, (chain) => plugins(undefined, chain));
  const libraries = LIBRARIES.filter(([, file]) => existsSync(join(src, file)));
  const otel = await otelSdk(src, out);
  const sdk = otel?.file;

  const results = [
    await esbuild.build({
      ...options,
      plugins: plugins(),
      entryPoints: [{ in: entryFile(runtime.dir), out: runtime.name }],
    }),
    ...(modules.length === 0
      ? []
      : [
          await esbuild.build({
            ...options,
            plugins: plugins(),
            entryPoints: modules.map((entry) => ({ in: entryFile(entry.dir), out: entry.name })),
          }),
        ]),
    ...(await Promise.all(
      libraries.map(([name, file]) =>
        esbuild.build({
          ...options,
          plugins: [...(name === "@blockr/core/otel" && sdk !== undefined ? [vendoredSdk(src, sdk)] : []), ...plugins(name)],
          entryPoints: [{ in: join(src, file), out: importFile(name).replace(/\.js$/, "") }],
        }),
      ),
    )),
  ];

  if (results.some((result) => result.warnings.length > 0)) {
    throw new Error("esbuild warned, as printed above");
  }

  // The metafiles of every file that the builds above wrote, those that they
  // bundled apart among them.
  const metafiles = [...results.map((result) => result.metafile), ...apartFiles.metafiles()];
  tableCheck(root, src, out, runtime, metafiles);
  const written = metafiles.flatMap((metafile) => Object.keys(metafile.outputs));
  // What each file holds from other projects, by the file's path.
  const bundled = new Map(metafiles.flatMap((metafile) => [...licensedSources(metafile, root)]));
  written.push(relative(root, join(out, vendor.file)));
  bundled.set(join(out, vendor.file), vendor.sources);
  if (otel !== undefined) {
    written.push(relative(root, join(out, otel.file)));
    bundled.set(join(out, otel.file), otel.sources);
  }
  // OpenTelemetry's API, where core's runtime, a module, a library or the
  // bundle of the SDK imports it.
  if ([...metafiles.flatMap(externalImports), ...(otel?.imports ?? [])].includes(OTEL_API)) {
    const api = await otelApi(out);
    written.push(relative(root, join(out, api.file)));
    bundled.set(join(out, api.file), api.sources);
  }

  // The entries of core's files in the import map that the page R serves
  // holds, as R reads them: each import by the file in inst/js that it
  // resolves to. R puts them into the map beside those of blockr.ui. It serves
  // the files that core's files import by their names, the vendor file and
  // OpenTelemetry's bundle, as files beside them.
  const imports = Object.fromEntries(
    IMPORTS.filter((name) => existsSync(join(out, importFile(name)))).map((name) => [name, importFile(name)]),
  );
  const map = join(out, "import-map.json");
  await writeJson(map, { imports });
  written.push(relative(root, map));

  // What each file imports up front, and what the bundle of OpenTelemetry's
  // SDK imports, its API.
  const preload = join(out, "preload.json");
  const imported: Record<string, readonly string[]> = {
    ...staticImports(metafiles),
    ...(otel === undefined || otel.imports.length === 0 ? {} : { [otel.file]: otel.imports }),
  };
  await writeJson(preload, Object.fromEntries(Object.entries(imported).sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0))));
  written.push(relative(root, preload));

  // The stylesheets, and the check of the Tailwind half of blockr.ui's preset
  // on them and on the files that Tailwind scanned for them, which names each
  // file by its path.
  const sheets: string[] = [];
  const scanned = new Set<string>();
  for (const entry of [runtime, ...modules]) {
    const css = join(entry.dir, "index.css");
    if (!existsSync(css)) continue;
    const file = join(out, `${entry.name}.css`);
    const built = await stylesheet(css);
    await writeFile(file, built.css);
    sheets.push(file);
    for (const path of built.scanned) scanned.add(path);
    written.push(relative(root, file));
    bundled.set(file, [join(repo, "node_modules", "tailwindcss")]);
  }
  await themeCheck({ stylesheets: sheets, code: [...scanned].sort() });

  written.push(...(await licenses(root, out, bundled)));
  return written.sort();
}

// The parts of a package's package.json that LICENSES names.
interface Manifest {
  name: string;
  version: string;
  author?: string | { name?: string };
}

// The sources of core that hold work from other projects, by their paths in
// srcts. For each, the lines that LICENSES names the projects by, and the
// directory in srcts/build/licenses that holds their license.
// The words that ids are made of are picked from the word lists of two
// projects, which share one license text.
const COPIED = new Map([
  [
    "store/words.ts",
    {
      projects: [
        "The word lists of adjective-adjective-animal, by Grant Forrest",
        "The word lists of the R package ids, by Rich FitzJohn",
      ],
      license: "word-lists",
    },
  ],
]);

// The text of each license file in a package's directory, such as LICENSE or
// LICENSE.md, or none where the directory holds none or does not exist.
async function licenseTexts(dir: string): Promise<string[]> {
  if (!existsSync(dir)) return [];
  const files = (await readdir(dir)).filter((file) => /^(licen[cs]e|copying)/i.test(file)).sort();
  return Promise.all(files.map(async (file) => (await readFile(join(dir, file), "utf8")).replace(/\r\n/g, "\n").trimEnd()));
}

// The author that a package's package.json names, without an email or a URL.
function authorName(manifest: Manifest): string | undefined {
  const name = typeof manifest.author === "string" ? manifest.author.replace(/\s*[<(].*$/, "") : manifest.author?.name;
  return name === undefined || name === "" ? undefined : name;
}

// Writes the licenses of what the files in `dir` hold from other projects
// into `dir`, as LICENSES, and returns its path from `root`.
// For each file, `bundled` gives what it holds, by the file's path: the
// directories of packages from node_modules and the sources that COPIED names.
// A package whose directory holds no license file takes the one that
// srcts/build/licenses in core's repo holds under its name, as the packages
// come from core's node_modules, and the build fails for a package with
// neither.
// Where the files hold nothing from other projects, it writes nothing.
export async function licenses(
  root: string,
  dir: string,
  bundled: ReadonlyMap<string, readonly string[]>,
): Promise<string[]> {
  const holders = new Map<string, string[]>();
  for (const [file, sources] of bundled) {
    for (const source of sources) holders.set(source, [...(holders.get(source) ?? []), relative(dir, file)]);
  }
  if (holders.size === 0) return [];

  const src = join(root, "srcts");
  const kept = join(repo, "srcts", "build", "licenses");
  const entries = await Promise.all(
    [...holders].map(async ([source, files]) => {
      const held = listing(files.sort());
      const copied = COPIED.get(relative(src, source));
      if (copied !== undefined) {
        const texts = await licenseTexts(join(kept, copied.license));
        if (texts.length === 0) {
          throw new Error(
            `${relative(root, source)} holds the work of other projects, but srcts/build/licenses/${copied.license} holds no license file.`,
          );
        }
        return copied.projects.map((project) => ({ line: `${project}, in ${held}`, text: texts.join("\n\n") }));
      }
      const manifest = JSON.parse(await readFile(join(source, "package.json"), "utf8")) as Manifest;
      const own = await licenseTexts(source);
      const texts = own.length > 0 ? own : await licenseTexts(join(kept, manifest.name));
      if (texts.length === 0) {
        throw new Error(
          `The code of ${manifest.name} in ${held} comes with no license: neither its directory in node_modules nor srcts/build/licenses/${manifest.name} holds a license file.`,
        );
      }
      const author = authorName(manifest);
      return [
        {
          line: `${manifest.name} ${manifest.version}${author === undefined ? "" : `, by ${author}`}, in ${held}`,
          text: texts.join("\n\n"),
        },
      ];
    }),
  );

  // Each license once, after the lines of the packages that share it, in the
  // order of the packages' names.
  const byLicense = new Map<string, string[]>();
  for (const { line, text } of entries.flat().sort((a, b) => (a.line < b.line ? -1 : 1))) {
    byLicense.set(text, [...(byLicense.get(text) ?? []), line]);
  }
  const file = join(dir, "LICENSES");
  await writeFile(
    file,
    [...byLicense].map(([text, lines]) => `${lines.join("\n")}\n\n${text}\n`).join(`\n${"-".repeat(78)}\n\n`),
  );
  return [relative(root, file)];
}

// The output types: every exported interface of the file named <Name>Output,
// but BlockOutput, which they all extend.
export function outputTypes(file: string, source: string): string[] {
  const parsed = ts.createSourceFile(file, source, ts.ScriptTarget.Latest);
  return parsed.statements
    .filter(ts.isInterfaceDeclaration)
    .filter((node) =>
      node.modifiers?.some((mod) => mod.kind === ts.SyntaxKind.ExportKeyword),
    )
    .map((node) => node.name.text)
    .filter((name) => name.endsWith("Output") && name !== "BlockOutput");
}

// The file name of a type's schema, as table-output.schema.json for
// TableOutput.
export function schemaFile(type: string): string {
  return `${type.replace(/([a-z0-9])([A-Z])/g, "$1-$2").toLowerCase()}.schema.json`;
}

// Writes the JSON Schema of each output type in srcts/types/outputs.ts into
// inst/outputs, and removes the schema of a type that is gone, then the schema
// of a JSON board, those of the board options' values and those of the block
// states beside the modules.
// A schema leaves out no property that a later version may add,
// since both sides of the wire protocol skip properties they do not know,
// but for a block's state, which holds its class's state args alone.
export async function schemas(root: string): Promise<string[]> {
  return [
    ...(await outputSchemas(root)),
    ...(await boardSchema(root)),
    ...(await optionSchemas(root)),
    ...(await stateSchemas(root)),
  ].sort();
}

async function outputSchemas(root: string): Promise<string[]> {
  const types = join(root, "srcts", "types", "outputs.ts");
  if (!existsSync(types)) return [];

  const out = join(root, "inst", "outputs");
  const names = outputTypes(types, await readFile(types, "utf8"));
  const files = new Set(names.map(schemaFile));

  await mkdir(out, { recursive: true });

  for (const file of await readdir(out)) {
    if (file.endsWith(".schema.json") && !files.has(file)) {
      await rm(join(out, file));
    }
  }

  const schema = rootSchemas(root, types, true);
  const written: string[] = [];

  for (const name of names) {
    const file = join(out, schemaFile(name));
    await writeJson(file, schema(name));
    written.push(relative(root, file));
  }

  return written;
}

// The JSON Schema of a JSON board, by which R writes core's objects in the
// board an app script built, so that a stack's blocks stay an array and an
// empty collection an object.
// It removes every other schema in inst/board, such as that of a type that is
// gone.
async function boardSchema(root: string): Promise<string[]> {
  const types = join(root, "srcts", "types", "board.ts");
  if (!existsSync(types)) return [];

  const out = join(root, "inst", "board");
  const file = join(out, schemaFile("JsonBoard"));

  await mkdir(out, { recursive: true });
  for (const name of await readdir(out)) {
    if (name.endsWith(".schema.json") && name !== schemaFile("JsonBoard")) {
      await rm(join(out, name));
    }
  }
  await writeJson(file, rootSchemas(root, types, true)("JsonBoard"));

  return [relative(root, file)];
}

// The JSON Schema of the value of each of core's board options, beside the
// board option's module, in a file named by the module, as
// n-rows-option.schema.json beside n-rows-option.js for n_rows, as a package
// puts the schemas of its board options and of its plugin classes' state beside
// their modules. R writes the value of a board option that an app script gives
// by it.
async function optionSchemas(root: string): Promise<string[]> {
  const source = join(root, "srcts", "options", "schemas.ts");
  if (!existsSync(source)) return [];

  const { optionSchemas: schemas } = (await import(pathToFileURL(source).href)) as {
    optionSchemas: Readonly<Record<string, unknown>>;
  };
  const out = join(root, "inst", "js");

  await mkdir(out, { recursive: true });

  const written: string[] = [];

  for (const [id, schema] of Object.entries(schemas)) {
    const file = join(out, `${optionModuleName(id)}.schema.json`);
    await writeJson(file, schema);
    written.push(relative(root, file));
  }

  return written;
}

// The name of the module of core's board option with the id given, as
// n-rows-option for n_rows, which core lists in R with the board option.
export function optionModuleName(id: string): string {
  return `${id.replaceAll("_", "-")}-option`;
}

// The JSON Schema of the block's state that each block class's UI module
// ships beside it,
// from the type State that state.ts in the module's folder exports,
// such as inst/js/head-block.schema.json
// from srcts/modules/head-block/state.ts.
// R reads it when it registers the class,
// and refuses one whose properties are not the class's state args,
// so it allows no other property.
async function stateSchemas(root: string): Promise<string[]> {
  const modules = join(root, "srcts", "modules");
  if (!existsSync(modules)) return [];

  const written: string[] = [];

  for (const dir of await readdir(modules, { withFileTypes: true })) {
    const source = join(modules, dir.name, "state.ts");
    if (!dir.isDirectory() || !existsSync(source)) continue;

    const file = join(root, "inst", "js", `${dir.name}.schema.json`);
    const schema = rootSchemas(root, source, false)("State");

    await mkdir(dirname(file), { recursive: true });
    // A state with no state args has no properties,
    // which the schema still lists, as R reads them.
    await writeJson(file, { ...schema, properties: schema.properties ?? {} });
    written.push(relative(root, file));
  }

  return written;
}

// The JSON Schema of each type that the file at `path` exports, by the type's
// name, through typeSchemas(), with the compiler options of the
// tsconfig.client.json at `root`, where it has one.
function rootSchemas(root: string, path: string, additionalProperties: boolean) {
  const tsconfig = join(root, "tsconfig.client.json");
  return typeSchemas(path, { ...(existsSync(tsconfig) ? { tsconfig } : {}), additionalProperties });
}

// Writes the words that ids are made of, from srcts/store/words.ts, into
// inst/ids, one word a line, adjectives.txt and animals.txt, and the license of
// the word lists they are picked from beside them, into LICENSES.
export async function idWords(root: string): Promise<string[]> {
  const source = join(root, "srcts", "store", "words.ts");
  if (!existsSync(source)) return [];

  const words = (await import(pathToFileURL(source).href)) as Record<
    "adjectives" | "animals",
    readonly string[]
  >;
  const out = join(root, "inst", "ids");

  await mkdir(out, { recursive: true });

  const written: string[] = [];

  for (const kind of ["adjectives", "animals"] as const) {
    const file = join(out, `${kind}.txt`);
    await writeFile(file, `${words[kind].join("\n")}\n`);
    written.push(relative(root, file));
  }
  written.push(...(await licenses(root, out, new Map(written.map((file) => [join(root, file), [source]])))));

  return written;
}

async function writeJson(file: string, value: unknown): Promise<void> {
  await writeFile(file, `${JSON.stringify(value, null, 2)}\n`);
}

// The version of a package that core's build resolves, from the package.json
// in core's node_modules, which the exports of a package such as
// OpenTelemetry's API do not name.
function packageVersion(name: string): string {
  return (JSON.parse(readFileSync(join(repo, "node_modules", name, "package.json"), "utf8")) as { version: string }).version;
}

// The package that inst/types is: the types modules are written against, as
// `@blockr/core`, the stubs of the hosts, as `@blockr/core/stubs`, and core's
// React SDK, the components that core draws, its binding, the build preset
// with typeSchemas(), its controls, its helpers for ids and its plain-data
// helpers, as `@blockr/core/react`, `@blockr/core/components`,
// `@blockr/core/binding`, `@blockr/core/build`, `@blockr/core/controls`,
// `@blockr/core/ids` and `@blockr/core/util`.
// Its bundles leave React an import, so it names the React that blockr.ui's
// files hold, at that version, as its peer.
// So npm installs that React with `@blockr/core` where a package has none, and
// refuses a package that asks for another, so that a package's tests run on
// one copy of the app's React, the stubs drawing core's UIs with it, while a
// package's build leaves its imports of React, and of the SDK, the binding
// and the controls, to the page's import map.
// Core's code, which the stubs bundle, draws with parts of React Aria that no
// component of blockr.ui gives, such as the Input of the filter of core's
// menu of board actions, from react-aria-components.
// The bundles leave that import an import too, so the package names
// react-aria-components as its peer in the same way, at the version that
// blockr.ui's files hold, which the build preset checks.
// It names OpenTelemetry's API, which the page's import map names, as its peer
// too, at the version that core ships, since core's declarations name the
// API's types and its bundles leave the API an import. So a package's modules
// type their spans, and its tests record core's spans and its own, through
// the API of the page.
// Core's code, which the stubs bundle, imports @preact/signals-core and
// @cfworker/json-schema.
// The bundles leave both packages imports, so the package names them as its
// dependencies, at the versions that core's runtime bundles.
// So npm installs them with `@blockr/core`, and the stubs hold core's own code
// alone, as the Conventions of State in JS ask
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1#conventions).
// They are not peers, as React is, since core's declarations name neither.
// So no signal or validator passes between the stubs and a package's code,
// and a package may depend on other versions of the two packages.
// Then npm puts core's versions in the node_modules of `@blockr/core`.
// The build's typeSchemas() makes JSON Schemas with ts-json-schema-generator,
// which the bundle of the build leaves an import as well.
// So the package names the generator as a dependency too, at the version that
// core's build makes its own schemas with, and a package's build makes the
// schemas of its modules' states as core's does, with no generator of its own.
// It is no peer either, since what passes between core's code and a package's
// is a schema, which is plain JSON.
// The bundles leave their imports of blockr.ui imports as well: the
// components, which core's UIs draw with, the stubs of blockr.ui, which make
// happy-dom do as a browser does, and its build preset, which core's extends.
// The package names no `@blockr/ui`, which no registry holds.
// A package that imports core gets it from the R package blockr.ui, which
// core imports, as blockr.core::install_js_types() installs it beside
// `@blockr/core`.
export const TYPES_PACKAGE = {
  name: "@blockr/core",
  private: true,
  description:
    "The types that the modules of blockr.core's client are written against, a stub of each host for their tests, the React SDK and its binding, the build preset that they may be built with and the helper that makes the JSON Schemas of their states, the components and the controls they may draw with, the helpers for ids and the plain-data helpers, as the R package blockr.core ships them.",
  type: "module",
  exports: {
    ".": { types: "./index.d.ts" },
    "./binding": { types: "./binding/index.d.ts", default: "./binding/index.js" },
    "./build": { types: "./build/index.d.ts", default: "./build/index.js" },
    "./react": { types: "./react/index.d.ts", default: "./react/index.js" },
    "./components": { types: "./components/index.d.ts", default: "./components/index.js" },
    "./stubs": { types: "./stubs/index.d.ts", default: "./stubs/index.js" },
    "./controls": { types: "./controls/index.d.ts", default: "./controls/index.js" },
    "./ids": { types: "./ids/index.d.ts", default: "./ids/index.js" },
    "./util": { types: "./util/util.d.ts", default: "./util/util.js" },
  },
  dependencies: {
    "@preact/signals-core": packageVersion("@preact/signals-core"),
    "@cfworker/json-schema": packageVersion("@cfworker/json-schema"),
    "ts-json-schema-generator": packageVersion("ts-json-schema-generator"),
  },
  peerDependencies: {
    react: packageVersion("react"),
    "react-dom": packageVersion("react-dom"),
    "react-aria-components": packageVersion("react-aria-components"),
    [OTEL_API]: packageVersion(OTEL_API),
  },
};

// The modules of srcts that the types package bundles, each by the file of its
// source in srcts, for the export that TYPES_PACKAGE names for it.
// Each bundle goes beside the declarations of its source, as stubs/index.js
// beside stubs/index.d.ts and util/util.js beside util/util.d.ts.
const BUNDLED = [
  "stubs/index.ts",
  "binding/index.ts",
  "react/index.ts",
  "components/index.ts",
  "build/index.ts",
  "controls/index.ts",
  "ids/index.ts",
  "util/util.ts",
];

// Leaves each import of a package that `names` holds an import.
// The packages have no side effects, as their package.json files say.
// So a bundle that holds some of core's code, but uses no name of the
// package that the code imports, keeps no import of it.
// Without that, the SDK, the binding and the controls would each import
// @cfworker/json-schema, whose validator they do not use.
function dependencyImports(names: readonly string[]): esbuild.Plugin {
  return {
    name: "blockr.core-dependency-imports",
    setup(build) {
      build.onResolve({ filter: /^[^./]/ }, (args) =>
        names.includes(args.path) ? { path: args.path, external: true, sideEffects: false } : undefined,
      );
    },
  };
}

// Writes inst/types: the declarations of srcts/index.ts and of the modules
// that BUNDLED names, each file's beside where its source sits in srcts, those
// modules bundled, and the package.json that names them.
export async function types(root: string): Promise<string[]> {
  const src = join(root, "srcts");
  const entry = join(src, "index.ts");
  const bundled = BUNDLED.map((path) => ({ file: join(src, path), out: path.replace(/\.ts$/, "") })).filter(({ file }) =>
    existsSync(file),
  );
  if (!existsSync(entry)) return [];

  const dir = join(root, "inst", "types");
  await rm(dir, { recursive: true, force: true });
  await mkdir(dir, { recursive: true });

  const config = ts.readConfigFile(join(root, "tsconfig.client.json"), (file) => ts.sys.readFile(file));
  const { options } = ts.parseJsonConfigFileContent(config.config, ts.sys, root);
  const program = ts.createProgram([entry, ...bundled.map(({ file }) => file)], {
    ...options,
    noEmit: false,
    declaration: true,
    emitDeclarationOnly: true,
    rootDir: src,
    outDir: dir,
    incremental: false,
    tsBuildInfoFile: undefined,
  });

  const written: string[] = [];
  const emitted = program.emit(undefined, (file, text) => {
    ts.sys.writeFile(file, text);
    written.push(relative(root, file));
  });
  const problems = ts.getPreEmitDiagnostics(program).concat(emitted.diagnostics);
  if (problems.length > 0) {
    throw new Error(
      ts.formatDiagnostics(problems, {
        getCanonicalFileName: (file) => file,
        getCurrentDirectory: () => root,
        getNewLine: () => "\n",
      }),
    );
  }

  if (bundled.length > 0) {
    const { metafile, warnings } = await esbuild.build({
      absWorkingDir: root,
      entryPoints: bundled.map(({ file, out }) => ({ in: file, out })),
      outdir: dir,
      bundle: true,
      format: "esm",
      platform: "neutral",
      target: "es2022",
      jsx: "automatic",
      // The peers that the package.json names, React, React Aria's
      // components and OpenTelemetry's API, stay imports, with their
      // subpaths, such as react/jsx-runtime, and so does blockr.ui, with its
      // entries, such as @blockr/ui/build.
      // A package's tests resolve them to those that npm installs with
      // `@blockr/core` and `@blockr/ui`.
      external: [...Object.keys(TYPES_PACKAGE.peerDependencies), "@blockr/ui"].flatMap((name) => [name, `${name}/*`]),
      // So do the packages that the package.json names as its dependencies.
      plugins: [dependencyImports(Object.keys(TYPES_PACKAGE.dependencies))],
      logLevel: "warning",
      metafile: true,
    });
    if (warnings.length > 0) {
      throw new Error("esbuild warned, as printed above");
    }
    written.push(...Object.keys(metafile.outputs));
    written.push(...(await licenses(root, dir, licensedSources(metafile, root))));
  }

  const manifest = join(dir, "package.json");
  await writeJson(manifest, TYPES_PACKAGE);
  written.push(relative(root, manifest));

  return written.sort();
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const root = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
  for (const file of [
    ...(await build(root)),
    ...(await schemas(root)),
    ...(await types(root)),
    ...(await idWords(root)),
  ]) {
    console.log(file);
  }
}
