import type { Plugin } from "esbuild";
/**
 * The build preset, with which core's build bundles core's modules, and which
 * core ships to packages as `@blockr/core/build`, so that a package that
 * builds on core bundles its modules alike
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset).
 * It extends the preset of blockr.ui, `@blockr/ui/build`, with core's own
 * entry points.
 * The preset of blockr.ui holds esbuild's options for a module, an ES module
 * for the browser, whose imports of React, of blockr.ui's components and of
 * React Aria's three packages stay imports, and which bundles the icons of
 * `@blockr/ui/icons` that the module imports.
 * It fails a build that imports an entry point of React or a part of React
 * Aria that the page's import map does not name, or one of Lucide's packages.
 * This preset leaves the imports of core's React SDK, its components, its
 * binding, its controls, its helpers for ids and its OpenTelemetry module, and
 * of OpenTelemetry's API, imports as well.
 * The page that R serves resolves all of them through its one import map.
 * So the module's bundle holds none of them.
 * A package's build adds its entry points and where they go, as in
 * `esbuild.build({ ...preset, entryPoints: ["srcts/head-block.tsx"], outdir: "inst/js" })`.
 * To the builds of its own files, it adds the vendor check of
 * `@blockr/ui/build` as well, which the preset's plugins leave out.
 */
export declare const preset: {
    /**
     * The plugins of blockr.ui's preset, after one that leaves each import that
     * core's import map names an import.
     */
    plugins: Plugin[];
    bundle: true;
    format: "esm";
    platform: "browser";
    target: string;
    jsx: "automatic";
    define: {
        "process.env.NODE_ENV": string;
    };
};
