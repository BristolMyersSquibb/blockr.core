// What the stubs of the hosts share.

import { act } from "react";
import { writingLog } from "../log/index.ts";
import type { BlockStatus } from "../scheduler/index.ts";
import type { Board, OptionId } from "../types/board.ts";
import type { CoreApi, Raised } from "../types/core-api.ts";
import type { BlockContext } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import type { Log, LogLine } from "../types/log.ts";
import { checkRaised, idText, isIdRecord, jsonEqual, nestedValue, own } from "../internal/index.ts";

/**
 * The status of a block that R evaluated at its first revision, with no
 * conditions.
 */
export const READY: BlockStatus = Object.freeze({
  status: "ready",
  revision: 1,
  evaluated: 1,
  running: false,
  conditions: Object.freeze([]),
  stdout: "",
  stderr: "",
  summary: null,
  reason: null,
  keptWaiting: null,
  unsent: null,
});

/**
 * What a test gives a stub's block context: the block's name, status, linked
 * inputs and whether a demand keeps it evaluated, and in `options` the values of the board options that the
 * block's class reads, by the package of each and then by its id, as the board
 * holds them, as `{ "blockr.core": { n_rows: 5 } }`.
 */
export interface StubContext {
  /** The block's name, "Block" unless given. */
  readonly name?: string;
  /** The block's status, that of a ready block unless given. */
  readonly status?: BlockStatus;
  /** The block's linked inputs, none unless given. */
  readonly inputs?: BlockContext["inputs"];
  /** Whether a demand keeps the block evaluated, true unless given. */
  readonly demanded?: boolean;
  /**
   * The values of the board options that the block's class reads, by the
   * package of each and then by its id, none unless given.
   */
  readonly options?: Board["options"];
}

// A block's context, a ready block named "Block" that a demand keeps evaluated,
// with no linked inputs and no board options, but for what is given.
// Its option() gives the value of each board option that `options` holds, and
// throws for any other id, as a block's host throws for a board option that
// the block's class does not read.
export function stubBlockContext(given: StubContext = {}): BlockContext {
  const values = given.options ?? {};
  return Object.freeze({
    name: given.name ?? "Block",
    status: given.status ?? READY,
    inputs: given.inputs ?? [],
    demanded: given.demanded ?? true,
    option: (id: OptionId): Json => optionValue(values, id, "context"),
  });
}

// The value of a board option that a stub host holds among `values`, by
// package and then by id. It throws for any other id, naming `where` in the
// stub, where a test gives the values.
export function optionValue(values: Board["options"], id: OptionId, where: string): Json {
  const value = isIdRecord(id) ? nestedValue(values, id) : undefined;
  if (value === undefined) {
    const named = isIdRecord(id) ? idText(id) : JSON.stringify(id);
    throw new Error(`The stub's ${where} holds no board option "${named}", whose value a test gives in its \`options\`.`);
  }
  return value;
}

// Whether `values` holds each board option value that `recorded` holds, as a
// fixture records the values that R was asked with, both by package and then
// by id.
export function holdsValues(values: Board["options"], recorded: Board["options"]): boolean {
  return Object.entries(recorded).every(([pkg, byId]) =>
    Object.entries(byId).every(([id, value]) => jsonEqual(own(own(values, pkg) ?? {}, id), value)),
  );
}

// Gives a stub's host the CoreApi that the test gives in the stub's option
// `core`, such as the `core` of stubCore(). The host carries it as `core`, as
// a host that core makes does.
// Where the test gives none, reading `core` throws, naming the option. So a
// module that reads the board through its host fails its test with what the
// stub lacks. The host then holds `core` as a property that neither a spread
// nor a deep comparison reads, such as vitest's toMatchObject(). So a test
// that compares the host, and reads nothing of `core`, does not throw.
export function withCore<H extends object>(host: H, core: CoreApi | undefined): H & { readonly core: CoreApi } {
  if (core !== undefined) return Object.assign(host, { core });
  return Object.defineProperty(host, "core", {
    get(): never {
      throw new Error("The stub's host holds no CoreApi, which a test gives in its `core`, such as the `core` of stubCore().");
    },
  }) as H & { readonly core: CoreApi };
}

// The listeners of a stub's events. A listener that throws throws from what
// announced the event, so that a test sees it.
export function announcer<E extends string>(
  events: readonly E[],
): { listen: (event: E, fn: () => void) => () => void; announce: (event: E) => void } {
  const listeners = new Map<string, Set<() => void>>(events.map((event) => [event, new Set()]));
  return {
    listen: (event, fn) => {
      const heard = listeners.get(event);
      if (heard === undefined) {
        throw new Error(`The host announces ${events.map((name) => `"${name}"`).join(" and ")}, not ${JSON.stringify(event)}.`);
      }
      const wrapped = (): void => {
        fn();
      };
      heard.add(wrapped);
      return () => {
        heard.delete(wrapped);
      };
    },
    announce: (event) => {
      for (const fn of [...(listeners.get(event) ?? [])]) fn();
    },
  };
}

// The notifications that a module raised through a stub's notify(), each
// while it holds, in the order they came, checked as core checks them.
export function raisedHolder(): { notified: readonly Raised[]; notify: (notification: Raised) => () => void } {
  const notified: Raised[] = [];
  return {
    notified,
    notify(notification) {
      const given = checkRaised(notification);
      notified.push(given);
      let withdrawn = false;
      return () => {
        if (withdrawn) return;
        withdrawn = true;
        notified.splice(notified.indexOf(given), 1);
      };
    },
  };
}

// The lines that a module logged through a stub's log, at every level, in the
// order they came, each naming the package given, or none.
export function lineHolder(pkg: string | null = null): { logged: readonly LogLine[]; log: Log } {
  const logged: LogLine[] = [];
  return {
    logged,
    log: writingLog(pkg, (line) => {
      logged.push(line);
    }),
  };
}

// Whether React runs what the test does through act(), as a test runner sets
// it up for React, which then warns of an update outside act().
function reactActs(): boolean {
  return (globalThis as { IS_REACT_ACT_ENVIRONMENT?: boolean }).IS_REACT_ACT_ENVIRONMENT === true;
}

// Does what the test does, and then what a module that draws with React
// scheduled in turn, and gives what the test's function gave.
export async function acting<T>(fn: () => T | Promise<T>): Promise<T> {
  return reactActs() ? await act(async () => await fn()) : await fn();
}

// Does what the test does, as acting() does, for a step that the test does not
// wait for, which runs and draws before it returns.
export function actingNow(fn: () => void): void {
  if (reactActs()) {
    act(fn);
  } else {
    fn();
  }
}
