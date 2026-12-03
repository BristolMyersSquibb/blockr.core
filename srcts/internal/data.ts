// The helpers for plain data that core keeps to itself, beside those that it
// ships to packages in ../util/index.ts: a record without some of its keys, a
// copy of JSON that nothing can change, a list of quoted items in prose, and
// whether a name is one that core takes for a package's.

import type { Json } from "../types/json.ts";
import { listing } from "../util/index.ts";

export function without<T>(
  record: Readonly<Record<string, T>>,
  keys: readonly string[],
): Readonly<Record<string, T>> {
  if (!keys.some((key) => Object.hasOwn(record, key))) return record;
  return Object.fromEntries(
    Object.entries(record).filter(([key]) => !keys.includes(key)),
  );
}

// A copy that nothing can change, for code that the store hands plain data and
// that could change it in place, such as a migration.
export function frozenCopy<T extends Json>(x: T): T {
  return freeze(structuredClone(x));
}

function freeze<T extends Json>(x: T): T {
  if (typeof x === "object" && x !== null) {
    for (const value of Object.values(x)) freeze(value);
    Object.freeze(x);
  }
  return x;
}

export function quoted(items: readonly string[]): string {
  return listing(items.map((item) => `"${item}"`));
}

// Whether a name is one that core takes for a package's: any string that is
// not empty. Core checks no more of it, as it checks no more of an id.
// R keys what it holds by package, such as the block registry and a board's
// plugins, and takes no empty name as a key.
export function isPackageName(name: unknown): name is string {
  return typeof name === "string" && name !== "";
}
