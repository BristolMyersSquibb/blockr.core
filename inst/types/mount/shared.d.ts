import type { Board, OptionId } from "../types/board.ts";
import type { Rendered } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
export interface Mountable<A> {
    render(args: A): Rendered;
}
export declare function moduleExports(exports: unknown, module: string, pkg: string | null): Readonly<Record<string, unknown>>;
export declare function mountableModule<A>(exports: unknown, module: string, pkg: string | null): Mountable<A>;
export declare function optionReader(values: Board["options"], named: readonly OptionId[], unnamed: (id: string) => string): (id: OptionId) => Json;
export declare function withoutOptions(module: string, ids: readonly OptionId[]): string;
export declare function showError(el: HTMLElement, message: string): void;
export declare function attempt(fn: () => void): void;
export declare function onAbort(signal: AbortSignal, fn: () => void): () => void;
export declare const REPLACED = "Another board opened, so core mounts nothing more of the board before.";
export declare function deferMount(start: () => (() => void) | undefined): () => void;
export declare function announceTo<A extends unknown[]>(listeners: Iterable<(...args: A) => void>, ...args: A): void;
