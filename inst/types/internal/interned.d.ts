import type { Id } from "../types/board.ts";
/**
 * The id of `id` in `pkg`, the same object for the same pair, or for a pkg of
 * null, the id of what an app script defines.
 * It throws a TypeError for a package or an id that is no non-empty string.
 */
export declare function interned<P extends string | null>(pkg: P, id: string): Id<P>;
