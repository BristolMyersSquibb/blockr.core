import type { Json } from "../types/json.ts";
export declare function without<T>(record: Readonly<Record<string, T>>, keys: readonly string[]): Readonly<Record<string, T>>;
export declare function frozenCopy<T extends Json>(x: T): T;
export declare function quoted(items: readonly string[]): string;
export declare function isPackageName(name: unknown): name is string;
