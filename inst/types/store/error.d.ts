import type { Json } from "../types/json.ts";
/**
 * What the store throws where it refuses a delta, an undo or redo, or a board
 * to open, with each failure in a sentence.
 */
export declare class StoreError extends Error {
    /** Each failure, in a sentence. */
    readonly failures: readonly string[];
    constructor(message: string, failures: readonly string[]);
}
export declare function thrown(of: string, error: unknown, attributes: Readonly<Record<string, Json>>): string;
