// The function that builds a package's modules, which core ships to packages as `@blockr/core/build`.
// It bundles them with core's build preset, so it belongs to core rather than to blockr.ui.
// It imports the helpers of `@blockr/ui/build`, Node's own modules and esbuild,
// which the bundle in inst/types leaves imports (./build.ts).
// So it builds with the esbuild that a package installs for its build.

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
  vendorImports,
} from "@blockr/ui/build";
import type { VendorBundle } from "@blockr/ui/build";
import * as esbuild from "esbuild";
import type { Schema } from "ts-json-schema-generator";
import type { JsonSchema } from "../types/json.ts";
import { listing } from "../util/index.ts";
import { preset } from "./preset.ts";

/** A module of a package, which {@link buildModules} bundles, with what the module ships beside it. */
export interface PackageModule {
  /**
   * The module's name, which names each file that the function writes of the module,
   * as `dock` for `dock.js`, `dock.css` and `dock.schema.json`.
   * R names the module by that file, as in `js_module("js/dock.js")`.
   */
  readonly name: string;
  /** The file that the module starts from, as `srcts/modules/dock/index.tsx`, by its path from the package's root or in full. */
  readonly script: string;
  /** The module's stylesheet, as `srcts/modules/dock/index.css`, by its path from the package's root or in full. */
  readonly stylesheet?: string;
  /**
   * The JSON Schema that the module ships beside it, or null for a module that ships none.
   * The schema of a block class's state or of a plugin class's state comes from the state's type,
   * through `typeSchemas()`.
   * The schema of a board option's value is the one that the package declares for it.
   * The property is required, so that a build that leaves out a module's schema fails to type-check.
   */
  readonly schema: JsonSchema | Schema | null;
}

/** A vendor file of a package, which {@link buildModules} bundles with `vendorBundle()` of `@blockr/ui/build`. */
export interface VendorFile {
  /** The vendor file, as `srcts/vendor.ts`, by its path from the package's root or in full. */
  readonly file: string;
  /** The start of the bundle's name, as `vendor` for `vendor-U72F35IT.js`. */
  readonly name: string;
}

/** What {@link buildModules} takes. */
export interface BuildModulesOptions {
  /**
   * The package's directory, the working directory of the builds, by its path in full or from the current directory.
   * The other paths are from there.
   */
  readonly root: string;
  /**
   * The directory that the function writes the files into, as `inst/js`, from which R serves them.
   * The function empties it first, so that no file is left of a module that is gone.
   */
  readonly out: string;
  /** The package's modules. */
  readonly modules: readonly PackageModule[];
  /** The package's vendor files, which the modules import. */
  readonly vendors?: readonly VendorFile[];
  /**
   * A directory of kept license files, as `srcts/build/licenses`, for the packages that npm installs without one,
   * as `licenses()` of `@blockr/ui/build` takes it.
   */
  readonly kept?: string;
}

/**
 * Builds a package's modules into one directory, as `inst/js`, from which R serves them,
 * and gives the paths of the files that it wrote, from the package's root, in order.
 * These are its steps:
 *
 * 1. It empties the directory.
 * 2. It writes the schema of each module that ships one beside the module, as `dock.schema.json`,
 *    since a module may import its own schema.
 * 3. It bundles each vendor file of the package with `vendorBundle()` of `@blockr/ui/build`, minified.
 * 4. It bundles the modules with core's build preset, unminified, so that a diff of the files shows what an edit changed.
 *    The plugin `vendorImports()` replaces each import of a vendor file with an import of its bundle,
 *    and the vendor check fails a module that would hold code from `node_modules`.
 * 5. It bundles the stylesheet of each module that has one, as `dock.css`, with the same two plugins.
 *    It does not run Tailwind: a module's stylesheet is plain CSS.
 * 6. It fails if esbuild printed a warning.
 * 7. It runs `themeCheck()` of `@blockr/ui/build` on the stylesheets and on the package's code that the modules hold.
 * 8. It writes the licenses of the npm packages whose code the files hold into `LICENSES`, with `licenses()`.
 * 9. It writes what each file imports up front into `preload.json`, with `staticImports()`, which R reads.
 *
 * It fails as well if two modules share a name, or if a module names no schema.
 * A package's build writes the files that only it has once the function returns, since the function empties the directory first.
 * The build of the dock, as in this example, writes the schema of its plugin class's state from the type in `srcts/state/types.ts`:
 *
 * ```ts
 * const types = typeSchemas("srcts/state/types.ts", { tsconfig: "tsconfig.client.json" });
 * await buildModules({
 *   root,
 *   out: "inst/js",
 *   modules: [
 *     { name: "dock", script: "srcts/modules/dock/index.tsx", stylesheet: "srcts/modules/dock/index.css", schema: types("DockState") },
 *     { name: "compact-option", script: "srcts/modules/compact-option/index.ts", schema: optionSchemas.compact },
 *     { name: "assistant", script: "srcts/modules/assistant/index.ts", schema: null },
 *   ],
 *   vendors: [{ file: "srcts/vendor.ts", name: "vendor" }, { file: "srcts/vendor.css", name: "vendor" }],
 * });
 * ```
 */
export async function buildModules(options: BuildModulesOptions): Promise<string[]> {
  const root = resolve(options.root);
  const out = resolve(root, options.out);
  const { modules, vendors = [] } = options;
  checkModules(modules);

  await rm(out, { recursive: true, force: true });
  await mkdir(out, { recursive: true });

  const schemas: string[] = [];
  for (const { name, schema } of modules) {
    if (schema === null) continue;
    const file = join(out, `${name}.schema.json`);
    await writeFile(file, `${JSON.stringify(schema, null, 2)}\n`);
    schemas.push(relative(root, file));
  }

  const bundles: VendorBundle[] = [];
  for (const { file, name } of vendors) {
    bundles.push(await vendorBundle(file, name, { root, out, preset }));
  }

  const common = { absWorkingDir: root, outdir: out, logLevel: "warning", metafile: true } satisfies esbuild.BuildOptions;
  const scripts =
    modules.length === 0
      ? undefined
      : await esbuild.build({
          ...preset,
          ...common,
          plugins: [vendorImports(bundles), ...preset.plugins, vendorCheck],
          entryPoints: modules.map(({ name, script }) => ({ in: script, out: name })),
        });
  const sheets = modules.flatMap(({ name, stylesheet }) => (stylesheet === undefined ? [] : [{ in: stylesheet, out: name }]));
  const styles =
    sheets.length === 0
      ? undefined
      : await esbuild.build({ ...common, bundle: true, plugins: [vendorImports(bundles), vendorCheck], entryPoints: sheets });
  const results = [scripts, styles].filter((result) => result !== undefined);
  if (results.some((result) => result.warnings.length > 0)) {
    throw new Error("esbuild warned, as printed above");
  }

  await themeCheck({
    stylesheets: Object.keys(styles?.metafile.outputs ?? {}).map((file) => join(root, file)),
    code: ownCode(root, scripts?.metafile),
  });

  // The metafiles of every file that the builds wrote, the bundles of the vendor files among them.
  const metafiles = [...bundles.map(({ metafile }) => metafile), ...results.map(({ metafile }) => metafile)];
  const bundled = new Map(metafiles.flatMap((metafile) => [...bundledPackages(metafile, root)]));
  const listed = await licenses(out, bundled, options.kept === undefined ? {} : { kept: resolve(root, options.kept) });
  const preload = join(out, "preload.json");
  await writeFile(preload, `${JSON.stringify(staticImports(metafiles), null, 2)}\n`);

  return [
    ...metafiles.flatMap((metafile) => Object.keys(metafile.outputs)),
    ...schemas,
    ...(listed === undefined ? [] : [relative(root, listed)]),
    relative(root, preload),
  ].sort();
}

// Fails if two modules share a name, since the files of one would replace those of the other,
// and if a module names no schema, not even null, as a build that does not type-check may give it.
function checkModules(modules: readonly PackageModule[]): void {
  const names = modules.map(({ name }) => name);
  const twice = [...new Set(names.filter((name, i) => names.indexOf(name) !== i))];
  if (twice.length > 0) {
    throw new Error(
      twice.length === 1
        ? `The name ${listing(twice)} names more than one module, whose files would replace each other.`
        : `The names ${listing(twice)} each name more than one module, whose files would replace each other.`,
    );
  }
  const missing = modules.filter((module) => (module.schema as PackageModule["schema"] | undefined) === undefined);
  if (missing.length > 0) {
    const names = listing(missing.map(({ name }) => name));
    const lacking = missing.length === 1 ? `The module ${names} names no schema.` : `The modules ${names} name no schema.`;
    throw new Error(`${lacking} Give each module the JSON Schema that it ships, or null if it ships none.`);
  }
}

// The package's own files whose code reached one of the files of the build of `metafile`, by their paths in full, in order:
// its scripts outside `node_modules`.
// The theme check looks for the classes that the package names in them, since only that code reaches a page.
// The metafile names a module that a plugin makes, rather than a file, with the plugin's namespace in front, as `ns:path`.
// Such a module is no file of the package's.
function ownCode(root: string, metafile: esbuild.Metafile | undefined): string[] {
  const files = new Set<string>();
  for (const { inputs } of Object.values(metafile?.outputs ?? {})) {
    for (const [input, { bytesInOutput }] of Object.entries(inputs)) {
      if (bytesInOutput === 0 || input.includes(":") || !/\.[cm]?[jt]sx?$/.test(input)) continue;
      const path = resolve(root, input);
      if (inputPackage(path) === undefined) files.add(path);
    }
  }
  return [...files].sort();
}
