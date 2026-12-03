// A stub of the host of an output's renderer, for the renderer's tests.

import type { Condition } from "../protocol/index.ts";
import type { BlockId, Board } from "../types/board.ts";
import type { CoreApi, CoreFailure, Raised } from "../types/core-api.ts";
import type { OutputHost, OutputRequestOpts } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import type { OutputFixtures } from "../types/outputs.ts";
import type { LogLine } from "../types/log.ts";
import { asError, interned, jsonEqual } from "../internal/index.ts";
import { answer } from "./option.ts";
import type { Answered } from "./option.ts";
import { announcer, holdsValues, lineHolder, optionValue, raisedHolder, withCore } from "./util.ts";

/** What stubOutputHost() takes. */
export interface StubOutputHostOptions {
  /** The output that the host holds, the first of the fixtures unless given. */
  readonly output?: Json;
  /** The output's body, that of the first of the fixtures unless given. */
  readonly body?: Blob | null;
  /**
   * The parameters that the output was asked with, those of the first of the
   * fixtures unless given.
   */
  readonly params?: Json;
  /** The block's id, "block" unless given. */
  readonly block?: BlockId;
  /**
   * The output class's fixtures, from which setParams() takes the output asked
   * with those parameters.
   */
  readonly fixtures?: OutputFixtures;
  /**
   * The values of the board options, which option() gives, throwing for any
   * other id, by the package of each and then by its id: those given, or else
   * those of the first of the fixtures where the host holds it.
   */
  readonly options?: Board["options"];
  /**
   * What the output class's requests answer, and with the scope "renderer"
   * the renderer's own.
   */
  readonly requests?: readonly (Answered & {
    /**
     * Whether the request is of the output class, as unless given, or of the
     * renderer.
     */
    readonly scope?: "class" | "renderer";
  })[];
  /**
   * The CoreApi that the host carries as `core`, such as the `core` of
   * stubCore(). Where the test gives none, reading `core` throws.
   */
  readonly core?: CoreApi;
}

/**
 * The stub of an output's host that stubOutputHost() returns: an `OutputHost`
 * that keeps a record of what the renderer did, and through which a test
 * hands the renderer another output.
 */
export interface StubOutputHost extends OutputHost {
  /** Each event the renderer emitted. */
  readonly emitted: readonly {
    /** The event's name. */
    readonly name: string;
    /** What the renderer emitted with it. */
    readonly payload: Json;
  }[];
  /** The parameters of each setParams(). */
  readonly asked: readonly Json[];
  /** Each request that the renderer made, with its args and its scope. */
  readonly requested: readonly {
    /** The request's name. */
    readonly name: string;
    /** The args that the renderer passed. */
    readonly args: Readonly<Record<string, Json>>;
    /** Whether the request is of the output class or of the renderer. */
    readonly scope: "class" | "renderer";
  }[];
  /**
   * Each notification that the renderer raised and that holds, in the order
   * they came.
   */
  readonly notified: readonly Raised[];
  /**
   * Each line that the renderer logged through `log`, at every level, in the
   * order they came, naming no package.
   */
  readonly logged: readonly LogLine[];
  /**
   * Hands the renderer another output, as core does once R sends one, and
   * announces it.
   */
  setOutput(output: Json, body?: Blob | null, params?: Json): void;
  /** Says whether core is asking R for a newer output, and announces it. */
  setLoading(loading: boolean): void;
  /**
   * Says why the latest ask failed, or with null that none failed, and
   * announces it.
   */
  setError(error: Condition | CoreFailure | null): void;
}

/**
 * A stub of the host of an output's renderer, which holds an output, answers
 * the renderer's change of parameters from its output class's fixtures, those
 * that R's constructor writes, and keeps a record of what the renderer
 * emitted and asked for.
 */
export function stubOutputHost(options: StubOutputHostOptions = {}): StubOutputHost {
  const first = options.fixtures?.outputs[0];
  let output: Json = options.output ?? (first?.output as unknown as Json | undefined) ?? null;
  let body = options.body ?? null;
  let params: Json = options.params ?? (options.output === undefined ? (first?.params ?? {}) : {});
  const values = options.options ?? (options.output === undefined ? (first?.options ?? {}) : {});
  let loading = false;
  let error: Condition | CoreFailure | null = null;
  const emitted: { name: string; payload: Json }[] = [];
  const asked: Json[] = [];
  const requested: { name: string; args: Readonly<Record<string, Json>>; scope: "class" | "renderer" }[] = [];
  const on = announcer(["output"] as const);
  const { notified, notify } = raisedHolder();
  const { logged, log } = lineHolder();

  const host: Omit<StubOutputHost, "core"> = {
    block: options.block ?? "block",
    output: () => output,
    body: () => body,
    params: () => params,
    option: (id) => optionValue(values, id, "output host"),
    id: interned,
    loading: () => loading,
    error: () => error,
    on: on.listen,
    emitted,
    asked,
    requested,
    notified,
    notify,
    logged,
    log,
    setParams(next) {
      asked.push(next);
      const found = options.fixtures?.outputs.find(
        (fixture) =>
          jsonEqual(fixture.params, next) &&
          holdsValues(values, fixture.options),
      );
      if (found === undefined) {
        error = {
          severity: "error",
          class: ["blockr_error", "error", "condition"],
          message: `The fixtures hold no output asked with the parameters ${JSON.stringify(next)}.`,
        };
      } else {
        output = found.output as unknown as Json;
        params = next;
        error = null;
      }
      on.announce("output");
    },
    request<T = Json>(
      name: string,
      args: Readonly<Record<string, Json>> = {},
      opts: OutputRequestOpts = {},
    ): Promise<T | Blob> {
      const scope = opts.scope ?? "class";
      requested.push({ name, args, scope });
      if (opts.signal?.aborted === true) return Promise.reject(asError(opts.signal.reason));
      const answers = (options.requests ?? []).filter((call) => (call.scope ?? "class") === scope);
      return answer<T>(answers, name, args, scope === "class" ? "the output class" : "the renderer");
    },
    emit(name, payload) {
      emitted.push({ name, payload });
    },
    setOutput(next, nextBody = null, nextParams) {
      output = next;
      body = nextBody;
      if (nextParams !== undefined) params = nextParams;
      loading = false;
      error = null;
      on.announce("output");
    },
    setLoading(next) {
      loading = next;
      on.announce("output");
    },
    setError(next) {
      error = next;
      on.announce("output");
    },
  };
  return withCore(host, options.core);
}
