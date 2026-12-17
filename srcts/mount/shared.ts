// What the mounts of block UIs, outputs and board options share: checking what
// a module exports, giving a module the values of the board options that R
// names for it, saying why a module cannot draw without them, showing why core
// cannot draw the page, running a cleanup, and waiting for the frontend's work
// to be done before a mount starts or ends.

import type { Board, OptionId } from "../types/board.ts";
import type { Rendered } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import { log } from "../log/index.ts";
import { asError, givenOptionId, idText, isObject, nestedValue, quoted } from "../internal/index.ts";
import { API, ModuleError } from "./load.ts";

// What a module that core mounts exports as its default: its render().
export interface Mountable<A> {
  render(args: A): Rendered;
}

// What a module exports, where it declares the major of core's JS API that
// core speaks, as `export const api = 1`, or a ModuleError that says why it
// declares none.
export function moduleExports(exports: unknown, module: string, pkg: string | null): Readonly<Record<string, unknown>> {
  if (!isObject(exports) || typeof exports.api !== "number") {
    throw new ModuleError(module, pkg, "declares no major of core's JS API, as `export const api = 1`.");
  }
  if (exports.api !== API) {
    throw new ModuleError(
      module,
      pkg,
      `was built against major ${String(exports.api)} of core's JS API, where core's is ${String(API)}.`,
    );
  }
  return exports;
}

// What a module exports, as a module that core mounts, or a ModuleError that
// says why it is none.
export function mountableModule<A>(exports: unknown, module: string, pkg: string | null): Mountable<A> {
  const mod = moduleExports(exports, module, pkg).default;
  if (!isObject(mod) || typeof mod.render !== "function") {
    throw new ModuleError(module, pkg, "has no default export with a render() function.");
  }
  return mod as unknown as Mountable<A>;
}

// What gives a module the value of a board option that R names for it, by its
// id, from `values`, the values that the board holds, by package and then by
// id, of those that `named` holds.
// It throws for any other id, a misspelled one included, with what `unnamed`
// says of the id, as idText() names it: that what the module draws for names
// no such board option in R.
// It takes the id that core gives, and a record of the package and the id
// that a module in plain JS may give.
export function optionReader(
  values: Board["options"],
  named: readonly OptionId[],
  unnamed: (id: string) => string,
): (id: OptionId) => Json {
  return (given) => {
    const id = givenOptionId(given, "option()");
    if (!named.includes(id)) throw new Error(unnamed(idText(id)));
    return nestedValue(values, id) as Json;
  };
}

// Why a module cannot draw while board options that it requires are not on
// the board, as core's notification about what the module belongs to says it,
// beside the notification about each board option, which says why that is not
// on the board.
export function withoutOptions(module: string, ids: readonly OptionId[]): string {
  return `Without the board option${ids.length === 1 ? "" : "s"} ${quoted(ids.map(idText))}, ${module} cannot draw.`;
}

// Shows why core cannot draw the page in the page's element, in place of
// what it held, where no frontend draws.
export function showError(el: HTMLElement, message: string): void {
  const box = document.createElement("div");
  box.setAttribute("role", "alert");
  box.className =
    "bc:rounded-sm bc:border bc:border-destructive bc:p-2 bc:font-sans bc:text-sm bc:text-destructive-text bc:whitespace-pre-wrap";
  box.textContent = message;
  el.replaceChildren(box);
}

// Runs a cleanup, logging what it throws.
export function attempt(fn: () => void): void {
  try {
    fn();
  } catch (error) {
    log.error(asError(error));
  }
}

// Calls `fn` once the signal aborts, and returns what stops that.
export function onAbort(signal: AbortSignal, fn: () => void): () => void {
  signal.addEventListener("abort", fn, { once: true });
  return () => {
    signal.removeEventListener("abort", fn);
  };
}

// Why core mounts nothing on a board that another has replaced.
export const REPLACED = "Another board opened, so core mounts nothing more of the board before.";

// Calls `start` once the work is done in which the frontend called a mount,
// such as mountBlock(), and returns the mount's cleanup.
// The cleanup ends the mount once the work in which the frontend called the
// cleanup is done.
// So a frontend may call both from a React effect.
// A module written in React unmounts its own root in its cleanup.
// Within React's work, React would put that unmount off until core had
// emptied the element, and then fail to remove what the module drew.
// The call of `start` returns what ends the mount, or undefined if core has
// nothing to mount by then, as for a block that has left the board.
// Core does not call `start` if the frontend has called the cleanup first.
// Every mount and every cleanup waits in the same queue, the browser's queue
// of microtasks.
// So a cleanup and the next mount in one element keep their order.
export function deferMount(start: () => (() => void) | undefined): () => void {
  let end: (() => void) | undefined;
  let stopped = false;
  queueMicrotask(() => {
    if (!stopped) end = start();
  });
  return () => {
    if (stopped) return;
    stopped = true;
    queueMicrotask(() => {
      end?.();
    });
  };
}

// Calls each listener with the args given, logging what one throws, so that
// the others still hear of it.
export function announceTo<A extends unknown[]>(listeners: Iterable<(...args: A) => void>, ...args: A): void {
  for (const fn of [...listeners]) {
    attempt(() => {
      fn(...args);
    });
  }
}
