// What core ships for the ids of what packages define, beside CoreApi's id(),
// which makes one: how a message names an id, and whether a value holds one as
// JSON holds one.
// Core ships them as `@blockr/core/ids`, which the page's import map serves,
// so that every module imports the one copy, core's runtime too.
// Neither keeps a table of ids, so code that gets no `core` uses them as well,
// such as the code of a plugin's class that reads the plugin's state.

import { isPackageName } from "../util/index.ts";

// How a message names an id, as "head_block of blockr.core", or by the id
// alone for what an app script defines.
export function idText(x: { readonly package: string | null; readonly id: string }): string {
  return x.package === null ? x.id : `${x.id} of ${x.package}`;
}

// Whether `x` holds a package and an id as an id does, as JSON gives one: an
// object of exactly `package`, named as R names a package, or null where
// `nullable` is true, and `id`, a non-empty string.
// These are the pairs that CoreApi's id() takes.
export function isIdRecord(x: unknown, nullable?: false): x is { readonly package: string; readonly id: string };
export function isIdRecord(x: unknown, nullable: true): x is { readonly package: string | null; readonly id: string };
export function isIdRecord(x: unknown, nullable = false): boolean {
  if (typeof x !== "object" || x === null || Array.isArray(x)) return false;
  const keys = Object.keys(x);
  if (keys.length !== 2 || !keys.includes("package") || !keys.includes("id")) return false;
  const { package: pkg, id } = x as Record<string, unknown>;
  return (pkg === null ? nullable : isPackageName(pkg)) && typeof id === "string" && id !== "";
}
