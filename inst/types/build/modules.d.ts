import type { Schema } from "ts-json-schema-generator";
import type { JsonSchema } from "../types/json.ts";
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
export declare function buildModules(options: BuildModulesOptions): Promise<string[]>;
