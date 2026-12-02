import type { ModuleId } from "../types/board.ts";
export declare const API = 1;
export interface Source {
    readonly module: string;
    readonly css?: string;
}
export interface Loader {
    load(source: Source, pkg: string | null): Promise<unknown>;
    module(id: ModuleId): Promise<unknown>;
}
export interface LoaderOptions {
    readonly modules?: () => Readonly<Record<string, Readonly<Record<string, Source>>>>;
    readonly changed?: (pkg: string) => {
        readonly loaded: string;
        readonly now: string;
    } | undefined;
    readonly importer?: (url: string) => Promise<unknown>;
    readonly stylesheet?: (url: string) => Promise<void>;
}
/**
 * Why a module could not be used: it failed to load, declares another major
 * of core's JS API, or failed as core called it. It names the module, by its
 * URL without the query that R adds, and its package.
 */
export declare class ModuleError extends Error {
    /** The module's URL, without the query that R adds. */
    readonly module: string;
    /** The module's package, or null for a module that an app script serves. */
    readonly package: string | null;
    constructor(module: string, pkg: string | null, what: string, options?: ErrorOptions);
}
export declare function createLoader(options?: LoaderOptions): Loader;
