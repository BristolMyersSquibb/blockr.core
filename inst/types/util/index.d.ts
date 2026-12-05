/**
 * What core ships to packages as `@blockr/core/util`: its general helpers.
 * They are helpers for plain data, for errors and for the text of messages,
 * two helpers that move a JSON file between the page and the user's disk, and
 * one that names a board's file.
 * Core's own code uses them too.
 *
 * The page's import map serves them, so that every module imports the one
 * copy, core's runtime too.
 * None of them needs `core`, so code that gets no `core` uses them as well,
 * such as a package's build script, or the code of a plugin's class that reads
 * the plugin's state.
 * Two of them need a page: `download()` and `pickFile()`.
 * They reach for its document only as they run, so a build script, which runs
 * in Node, may still import this entry.
 *
 * The guide to the React SDK, the binding and the controls covers these
 * helpers beside the other entries that a module imports
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html).
 * @module
 */
import type { Board } from "../types/board.ts";
import type { Json } from "../types/json.ts";
/**
 * The value that `record` holds under `key` itself, or undefined, so that a
 * key such as "constructor", as an id may be, is never read off the
 * prototype.
 */
export declare function own<T>(record: Readonly<Record<string, T>>, key: string): T | undefined;
/**
 * What an error says, without the name of its class: the message of an
 * Error, or a thrown value that is no Error as a string.
 */
export declare function errorMessage(error: unknown): string;
/**
 * What was thrown, as an Error. A value that is no Error, such as a string,
 * becomes an Error that says it.
 */
export declare function asError(error: unknown): Error;
/**
 * Whether a JSON value is an object, which an array is not, so that its values
 * are JSON values too.
 */
export declare function isObject(x: Json | undefined): x is Readonly<Record<string, Json>>;
/** Whether `x` is an object, which neither an array nor null is. */
export declare function isObject(x: unknown): x is Readonly<Record<string, unknown>>;
/**
 * Whether two values are equal as JSON values are: the same scalar, arrays of
 * equal values in the same order, or objects of equal values under the same
 * keys, in any order.
 */
export declare function jsonEqual(a: unknown, b: unknown): boolean;
/** A list in prose: "a", "a and b", "a, b and c". */
export declare function listing(items: readonly string[]): string;
/**
 * The number that text holds, such as an environment variable's value, or NaN
 * where it holds no finite number, as "", "a" and "Inf" do, while Number()
 * reads "" as 0.
 */
export declare function asNumber(text: string): number;
/**
 * A logical from text, such as an environment variable's value, as R's
 * as.logical() reads the text without the spaces around it, or undefined where
 * R reads NA.
 */
export declare function asLogical(text: string): boolean | undefined;
/**
 * Has the browser download the text as a JSON file of the name given, as the
 * Save of core's storage plugin downloads a board.
 * It reaches for `doc`, the page's document unless given, only as it runs.
 */
export declare function download(text: string, name: string, doc?: Document): void;
/**
 * Asks the user for a JSON file, and resolves with its text, or with null
 * where the user picks none.
 * It rejects where the browser cannot read the file.
 * A browser shows its file picker only within the user's click or key press.
 * So a caller calls it before it awaits anything, as the Open of core's storage
 * plugin does.
 * It reaches for `doc`, the page's document unless given, only as it runs.
 */
export declare function pickFile(doc?: Document): Promise<string | null>;
/**
 * The name of a board's file, as today's stack names it: the board's id and
 * the local time of `now`, as "brisk_otter_2026-11-06_14-03-09.json".
 * Unless given, `now` is the time of the call.
 * The Save of core's storage plugin calls it, and another storage plugin may
 * call it too, so that both name a board's file alike.
 */
export declare function fileName(board: Pick<Board, "id">, now?: Date): string;
