import type { Plugin } from "esbuild";
/**
 * The build preset, with which core's build bundles core's modules, and which
 * core ships to packages as `@blockr/core/build`, so that a package that
 * builds on core bundles its modules alike
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset).
 * It extends the preset of blockr.ui, `@blockr/ui/build`, with core's own
 * entry points.
 * It leaves the imports of core's React SDK, its components, its binding,
 * its controls, its helpers for ids, its plain-data helpers and its
 * OpenTelemetry module, and of OpenTelemetry's API, imports, as blockr.ui's
 * preset leaves its own.
 * The page that R serves resolves all of them through its one import map.
 * So a module's bundle holds none of them.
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
