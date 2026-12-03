// A stub of the host of a board option's UI, for the module's tests.

import type { OptionId } from "../types/board.ts";
import type { CoreApi, Raised } from "../types/core-api.ts";
import type { HostRequestOpts, OptionHost } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import type { LogLine } from "../types/log.ts";
import { asError, idText, isObject, jsonEqual } from "../internal/index.ts";
import { announcer, lineHolder, raisedHolder, withCore } from "./util.ts";

/** What a request answers, given its name and the args it is called with. */
export interface Answered {
  /** The request's name. */
  readonly name: string;
  /** The args that the request is called with, none unless given. */
  readonly args?: Readonly<Record<string, Json>>;
  /** What the request answers. */
  readonly answer: Json;
}

/** What stubOptionHost() takes. */
export interface StubOptionHostOptions<V extends Json = Json> {
  /** The board option's id. */
  readonly option: OptionId;
  /** The board option's value as the module mounts. */
  readonly value: V;
  /** What the board option's requests answer. */
  readonly requests?: readonly Answered[];
  /**
   * The CoreApi that the host carries as `core`, such as the `core` of
   * stubCore(). Where the test gives none, reading `core` throws.
   */
  readonly core?: CoreApi;
}

/**
 * The stub of a board option's host that stubOptionHost() returns: an
 * `OptionHost` that keeps a record of what the module did, and through which
 * a test sets the value from outside the module.
 */
export interface StubOptionHost<V extends Json = Json> extends OptionHost<V> {
  /** Each value that the module submitted. */
  readonly submitted: readonly V[];
  /** Each request that the module made, with its args. */
  readonly requested: readonly {
    /** The request's name. */
    readonly name: string;
    /** The args that the module passed. */
    readonly args: Readonly<Record<string, Json>>;
  }[];
  /**
   * Each notification that the module raised and that holds, in the order
   * they came.
   */
  readonly notified: readonly Raised[];
  /**
   * Each line that the module logged through `log`, at every level, in the
   * order they came, naming no package.
   */
  readonly logged: readonly LogLine[];
  /**
   * Sets the value from outside the module, as the assistant or another
   * frontend's control does, and announces it.
   */
  setValue(value: V): void;
}

/**
 * A stub of the host of a board option's UI, which holds the board option's
 * value, keeps a record of what the module submitted, and answers the board
 * option's requests from the answers that a test gives.
 */
export function stubOptionHost<V extends Json = Json>(options: StubOptionHostOptions<V>): StubOptionHost<V> {
  let value = options.value;
  const submitted: V[] = [];
  const requested: { name: string; args: Readonly<Record<string, Json>> }[] = [];
  const on = announcer(["value"] as const);
  const { notified, notify } = raisedHolder();
  const { logged, log } = lineHolder();

  const host: Omit<StubOptionHost<V>, "core"> = {
    option: options.option,
    value: () => value,
    on: on.listen,
    submitted,
    requested,
    notified,
    notify,
    logged,
    log,
    submit(next) {
      submitted.push(next);
      value = next;
      on.announce("value");
      return Promise.resolve();
    },
    request<T = Json>(
      name: string,
      args: Readonly<Record<string, Json>> = {},
      opts: HostRequestOpts = {},
    ): Promise<T | Blob> {
      requested.push({ name, args });
      if (opts.signal?.aborted === true) return Promise.reject(asError(opts.signal.reason));
      return answer<T>(options.requests ?? [], name, args, `the board option "${idText(options.option)}"`);
    },
    setValue(next) {
      value = next;
      on.announce("value");
    },
  };
  return withCore(host, options.core);
}

// The answer that a test gives for the request with these args, or a
// rejection that names the request.
export function answer<T>(
  answers: readonly Answered[],
  name: string,
  args: Readonly<Record<string, Json>>,
  of: string,
): Promise<T> {
  if (!isObject(args)) {
    return Promise.reject(new TypeError(`The args of the request "${name}" are an object.`));
  }
  const found = answers.find((call) => call.name === name && jsonEqual(call.args ?? {}, args));
  return found === undefined
    ? Promise.reject(new Error(`No answer is given for the request "${name}" of ${of} with the args ${JSON.stringify(args)}.`))
    : Promise.resolve(found.answer as T);
}
