// A stub of the host of a block's UI module, for the module's tests.

import type { BlockStatus } from "../scheduler/index.ts";
import type { BlockId, Board } from "../types/board.ts";
import type { CoreApi, Raised } from "../types/core-api.ts";
import type { BlockHost, HostRequestOpts, State } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import type { LogLine } from "../types/log.ts";
import { asError, interned, isObject, jsonEqual, nestedValue, own, without } from "../internal/index.ts";
import { announcer, holdsValues, lineHolder, raisedHolder, stubBlockContext, withCore } from "./util.ts";
import type { StubContext } from "./util.ts";

/**
 * A block class's fixture file, which the class's R tests write with
 * expect_block_fixture().
 */
export interface BlockFixture {
  /**
   * The states that a block of the class may hold, each as the block holds it.
   */
  readonly states: readonly State[];
  /** What the class's requests answered in R. */
  readonly requests: readonly {
    /** The request's name. */
    readonly name: string;
    /** The args that it was called with. */
    readonly args: Readonly<Record<string, Json>>;
    /**
     * The values of the board options that it was called with, by the package
     * of each and then by its id.
     */
    readonly options: Board["options"];
    /**
     * The file it was sent, where it was sent one, as Shiny's fileInput()
     * gives a file.
     */
    readonly file?: Json;
    /** What R answered. */
    readonly answer: Json;
  }[];
}

/** What stubBlockHost() takes beside the fixture. */
export interface StubBlockHostOptions<S extends State = State> {
  /** The block's state, the first that the fixture lists unless given. */
  readonly state?: S;
  /** The block's id, "block" unless given. */
  readonly block?: BlockId;
  /** The block's class, `{ package: null, id: "stub" }` unless given. */
  readonly class?: {
    /**
     * The package of the class, or null for a class that an app script defines.
     */
    readonly package: string | null;
    /** The class's id within its package. */
    readonly id: string;
  };
  /**
   * What the context holds, a ready block with no linked inputs and no board
   * options unless given.
   */
  readonly context?: StubContext;
  /**
   * What evaluate() resolves with, the status that the context holds unless
   * given.
   */
  readonly evaluate?: (params: Record<string, Json>) => BlockStatus | Promise<BlockStatus>;
  /**
   * The modules that other packages offer, by package and then by id, as
   * `{ "blockr.core": { controls: … } }`.
   */
  readonly modules?: Readonly<Record<string, Readonly<Record<string, unknown>>>>;
  /**
   * The CoreApi that the host carries as `core`, such as the `core` of
   * stubCore(). Where the test gives none, reading `core` throws.
   */
  readonly core?: CoreApi;
}

/**
 * The stub of a block's host that stubBlockHost() returns: a `BlockHost` that
 * keeps a record of what the module did, and through which a test changes the
 * block from outside the module.
 */
export interface StubBlockHost<S extends State = State> extends BlockHost<S> {
  /**
   * Each state that the module submitted, as the block would hold it once
   * the submit applied, whether the fixture lists it or not.
   */
  readonly submitted: readonly S[];
  /** Each request that the module made, with the args it passed. */
  readonly requested: readonly {
    /** The request's name. */
    readonly name: string;
    /** The args that the module passed. */
    readonly args: Readonly<Record<string, Json>>;
    /** The file that the module sent, where it sent one. */
    readonly file?: File;
  }[];
  /** The parameters of each one-time evaluation that the module asked for. */
  readonly evaluated: readonly Record<string, Json>[];
  /**
   * Each notification that the module raised and that holds, in the order
   * they came.
   */
  readonly notified: readonly Raised[];
  /**
   * Each line that the module logged through `log`, at every level, in the
   * order they came, naming the package of the block's class.
   */
  readonly logged: readonly LogLine[];
  /**
   * Sets the block's state from outside the module, as undo, the assistant or
   * a plugin does, and announces it.
   */
  setState(state: S): void;
  /**
   * Changes what the context holds, as a new status or a new revision of an
   * input does, and announces it.
   */
  setContext(context: StubContext): void;
}

/**
 * A stub of the host of a block's UI module, which answers the module's
 * requests from its class's fixture file, the one that the class's R tests
 * write with expect_block_fixture(), and keeps a record of what the module
 * submitted.
 * It refuses a submit that would leave the block in a state the file does not
 * list, so that the module tests check that the module submits only states
 * that R has checked to run, the pattern of consumer-driven contract tests
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.5#testing).
 * A file that the module sends, such as an upload, answers a request that R
 * recorded with that file.
 */
export function stubBlockHost<S extends State = State>(
  fixture: BlockFixture,
  options: StubBlockHostOptions<S> = {},
): StubBlockHost<S> {
  let state = (options.state ?? fixture.states[0] ?? {}) as S;
  // What the test gave of the context, the values of the board options among
  // it.
  let contextGiven: StubContext = options.context ?? {};
  let context = stubBlockContext(contextGiven);
  const submitted: S[] = [];
  const requested: { name: string; args: Readonly<Record<string, Json>>; file?: File }[] = [];
  const evaluated: Record<string, Json>[] = [];
  const on = announcer(["state", "context"] as const);
  const { notified, notify } = raisedHolder();
  const cls = interned(options.class?.package ?? null, options.class?.id ?? "stub");
  const { logged, log } = lineHolder(cls.package);

  const host: Omit<StubBlockHost<S>, "core"> = {
    block: options.block ?? "block",
    class: cls,
    id: interned,
    state: () => state,
    context: () => context,
    on: on.listen,
    submitted,
    requested,
    evaluated,
    notified,
    notify,
    logged,
    log,
    submit(change) {
      if (!isObject(change)) {
        return Promise.reject(new TypeError("A submit takes the state args it changes, as an object."));
      }
      // A state arg that the change gives as undefined, the host unsets.
      const unset = Object.entries(change).flatMap(([arg, value]) => (value === undefined ? [arg] : []));
      const next = without({ ...state, ...defined(change) }, unset) as S;
      submitted.push(next);
      if (!fixture.states.some((listed) => jsonEqual(listed, next))) {
        return Promise.reject(
          new Error(`The module submitted the state ${JSON.stringify(next)}, which the fixture does not list.`),
        );
      }
      state = next;
      on.announce("state");
      return Promise.resolve();
    },
    request<T = Json>(
      name: string,
      args: Readonly<Record<string, Json | undefined>> = {},
      opts: HostRequestOpts = {},
    ): Promise<T | Blob> {
      const given = defined(args);
      requested.push({ name, args: given, ...(opts.file === undefined ? {} : { file: opts.file }) });
      if (opts.signal?.aborted === true) return Promise.reject(asError(opts.signal.reason));
      const found = fixture.requests.find(
        (call) =>
          call.name === name &&
          Object.keys(given).every((arg) => Object.hasOwn(call.args, arg)) &&
          // The host fills in a state arg from the block's state
          // where the module passes none.
          Object.entries(call.args).every(([arg, value]) =>
            jsonEqual(Object.hasOwn(given, arg) ? given[arg] : own(state, arg), value),
          ) &&
          (call.file === undefined ? opts.file === undefined : opts.file !== undefined && sameFile(call.file, opts.file)) &&
          holdsValues(contextGiven.options ?? {}, call.options),
      );
      if (found === undefined) {
        return Promise.reject(
          new Error(
            `The fixture records no answer of the request "${name}" with the args ${JSON.stringify(given)}, on the state ${JSON.stringify(state)} and the board options ${JSON.stringify(contextGiven.options ?? {})}.`,
          ),
        );
      }
      return Promise.resolve(found.answer as T);
    },
    async evaluate(params) {
      if (!isObject(params)) {
        throw new TypeError("A host's evaluate() takes the parameters that the block's block_eval() method reads, as an object.");
      }
      evaluated.push(params);
      return options.evaluate === undefined ? context.status : await options.evaluate(params);
    },
    module<T = unknown>(id: { readonly package: string; readonly id: string }): Promise<T> {
      const offered = nestedValue(options.modules ?? {}, interned(id.package, id.id));
      return offered === undefined
        ? Promise.reject(new Error(`${id.package} offers no module "${id.id}".`))
        : Promise.resolve(offered as T);
    },
    setState(next) {
      state = next;
      on.announce("state");
    },
    setContext(changes) {
      contextGiven = { ...contextGiven, ...changes };
      context = stubBlockContext(contextGiven);
      on.announce("context");
    },
  };
  return withCore(host, options.core);
}

// Whether a file that R recorded for a request,
// as Shiny's fileInput() gives a file, is the one the module sends,
// by its name, type and size, since its `datapath` is where R wrote it.
function sameFile(recorded: Json, file: File): boolean {
  return (
    isObject(recorded) &&
    recorded.name === file.name &&
    recorded.type === file.type &&
    recorded.size === file.size
  );
}

// The values of an object that are defined, as JSON keeps them.
function defined(x: Readonly<Record<string, unknown>>): Readonly<Record<string, Json>> {
  return Object.fromEntries(Object.entries(x).filter(([, value]) => value !== undefined)) as Readonly<
    Record<string, Json>
  >;
}
