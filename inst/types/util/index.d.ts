/**
 * What core ships to packages as `@blockr/core/util`: its helpers for plain
 * data, for errors and for the text of messages, which core's own code uses
 * too.
 *
 * The page's import map serves them, so that every module imports the one
 * copy, core's runtime too.
 * None of them needs `core`, so code that gets no `core` uses them as well,
 * such as a package's build script, or the code of a plugin's class that reads
 * the plugin's state.
 *
 * The guide to the React SDK, the binding and the controls covers these
 * helpers beside the other entries that a module imports
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html).
 * @module
 */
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
