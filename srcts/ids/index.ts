/**
 * What core ships for the ids of what packages define, beside CoreApi's id(),
 * which makes one, as `@blockr/core/ids`: how a message names an id, and
 * whether a value holds one as JSON holds one.
 *
 * The page's import map serves them, so that every module imports the one
 * copy, core's runtime too.
 * Neither keeps a table of ids, so code that gets no `core` uses them as well,
 * such as the code of a plugin's class that reads the plugin's state.
 *
 * The guide to the React SDK, the binding and the controls covers these
 * helpers beside the other entries that a module imports
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html).
 * @module
 */

import { isPackageName } from "../internal/index.ts";

/**
 * How a message names an id, as "head_block of blockr.core", or by the id
 * alone for what an app script defines.
 */
export function idText(x: { readonly package: string | null; readonly id: string }): string {
  return x.package === null ? x.id : `${x.id} of ${x.package}`;
}

/**
 * Whether `x` holds a package and an id as an id does, as JSON gives one: an
 * object of exactly `package`, a non-empty string, or null where `nullable`
 * is true, and `id`, a non-empty string.
 * These are the pairs that CoreApi's id() takes.
 */
export function isIdRecord(
  x: unknown,
  nullable?: false,
): x is {
  /** The package, a non-empty string. */
  readonly package: string;
  /** The id within the package, a non-empty string. */
  readonly id: string;
};
/**
 * Whether `x` holds a package and an id, or null and an id, where `nullable` is
 * true.
 */
export function isIdRecord(
  x: unknown,
  nullable: true,
): x is {
  /**
   * The package, a non-empty string, or null for what an app script defines.
   */
  readonly package: string | null;
  /** The id within the package, a non-empty string. */
  readonly id: string;
};
export function isIdRecord(x: unknown, nullable = false): boolean {
  if (typeof x !== "object" || x === null || Array.isArray(x)) return false;
  const keys = Object.keys(x);
  if (keys.length !== 2 || !keys.includes("package") || !keys.includes("id")) return false;
  const { package: pkg, id } = x as Record<string, unknown>;
  return (pkg === null ? nullable : isPackageName(pkg)) && typeof id === "string" && id !== "";
}
