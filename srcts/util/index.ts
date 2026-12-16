/**
 * What core ships to packages as `@blockr/core/util`: its general helpers.
 * They are helpers for plain data, for errors and for the text of messages,
 * helpers for keyboard shortcuts as core writes them, such as "Mod+S", the
 * rule by which core's searches keep what the user searches for, and two
 * helpers that move a file between the page and the user's disk.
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
 * The helper `onMac()` reads the window that it is given.
 *
 * The guide to the React SDK, the binding and the controls covers these
 * helpers beside the other entries that a module imports
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html).
 * @module
 */

// The helpers that core keeps to itself are in ../internal, its other helpers
// for plain data in ../internal/data.ts.

import type { Json } from "../types/json.ts";

export { ariaShortcuts, matchesShortcut, onMac, shortcutLabel } from "./shortcuts.ts";
export { matchesSearch } from "./search.ts";

/**
 * The value that `record` holds under `key` itself, or undefined, so that a
 * key such as "constructor", as an id may be, is never read off the
 * prototype.
 */
export function own<T>(
  record: Readonly<Record<string, T>>,
  key: string,
): T | undefined {
  return Object.hasOwn(record, key) ? record[key] : undefined;
}

/**
 * What an error says, without the name of its class: the message of an
 * Error, or a thrown value that is no Error as a string.
 */
export function errorMessage(error: unknown): string {
  return error instanceof Error ? error.message : String(error);
}

/**
 * What was thrown, as an Error. A value that is no Error, such as a string,
 * becomes an Error that says it.
 */
export function asError(error: unknown): Error {
  return error instanceof Error ? error : new Error(String(error));
}

/**
 * Whether a JSON value is an object, which an array is not, so that its values
 * are JSON values too.
 */
export function isObject(x: Json | undefined): x is Readonly<Record<string, Json>>;
/** Whether `x` is an object, which neither an array nor null is. */
export function isObject(x: unknown): x is Readonly<Record<string, unknown>>;
export function isObject(x: unknown): boolean {
  return typeof x === "object" && x !== null && !Array.isArray(x);
}

/**
 * Whether two values are equal as JSON values are: the same scalar, arrays of
 * equal values in the same order, or objects of equal values under the same
 * keys, in any order.
 */
export function jsonEqual(a: unknown, b: unknown): boolean {
  if (a === b) return true;
  if (Array.isArray(a)) {
    return (
      Array.isArray(b) &&
      a.length === b.length &&
      a.every((x, i) => jsonEqual(x, b[i]))
    );
  }
  if (isObject(a) && isObject(b)) {
    const keys = Object.keys(a);
    return (
      keys.length === Object.keys(b).length &&
      keys.every((key) => Object.hasOwn(b, key) && jsonEqual(a[key], b[key]))
    );
  }
  return false;
}

/** A list in prose: "a", "a and b", "a, b and c". */
export function listing(items: readonly string[]): string {
  if (items.length <= 1) return items.join("");
  return `${items.slice(0, -1).join(", ")} and ${items.at(-1) ?? ""}`;
}

/**
 * The number that text holds, such as an environment variable's value, or NaN
 * where it holds no finite number, as "", "a" and "Inf" do, while Number()
 * reads "" as 0.
 */
export function asNumber(text: string): number {
  const number = text.trim() === "" ? NaN : Number(text);
  return Number.isFinite(number) ? number : NaN;
}

/**
 * A logical from text, such as an environment variable's value, as R's
 * as.logical() reads the text without the spaces around it, or undefined where
 * R reads NA.
 */
export function asLogical(text: string): boolean | undefined {
  const trimmed = text.trim();
  if (["TRUE", "true", "True", "T"].includes(trimmed)) return true;
  if (["FALSE", "false", "False", "F"].includes(trimmed)) return false;
  return undefined;
}

/**
 * Has the browser download a file of the name given.
 * It downloads text as a JSON file, as the Save of core's storage plugin
 * downloads a board.
 * It downloads a Blob as it is, such as a zip file.
 * It reaches for `doc`, the page's document unless given, only as it runs.
 */
export function download(file: string | Blob, name: string, doc: Document = document): void {
  const blob = typeof file === "string" ? new Blob([file], { type: "application/json" }) : file;
  const url = URL.createObjectURL(blob);
  const link = doc.createElement("a");
  link.href = url;
  link.download = name;
  link.hidden = true;
  doc.body.append(link);
  link.click();
  link.remove();
  // The download has started once click() returns.
  setTimeout(() => {
    URL.revokeObjectURL(url);
  }, 0);
}

/**
 * Asks the user for a JSON file, and resolves with its text, or with null
 * where the user picks none.
 * It rejects where the browser cannot read the file.
 * A browser shows its file picker only within the user's click or key press.
 * So a caller calls it before it awaits anything, as the Open of core's storage
 * plugin does.
 * It reaches for `doc`, the page's document unless given, only as it runs.
 */
export function pickFile(doc: Document = document): Promise<string | null> {
  return new Promise((resolve, reject) => {
    const input = doc.createElement("input");
    input.type = "file";
    input.accept = ".json,application/json";
    input.hidden = true;
    input.addEventListener(
      "change",
      () => {
        const file = input.files?.[0];
        input.remove();
        if (file === undefined) resolve(null);
        else file.text().then(resolve, reject);
      },
      { once: true },
    );
    input.addEventListener(
      "cancel",
      () => {
        input.remove();
        resolve(null);
      },
      { once: true },
    );
    doc.body.append(input);
    input.click();
  });
}
