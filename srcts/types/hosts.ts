// The hosts that core gives the modules it mounts inside a frontend's layout:
// a block's UI gets a BlockHost, a board option's UI an OptionHost, and an
// output's renderer an OutputHost. A module gets everything it shares with the
// page through its host, but for a library it imports as it loads, such as
// React (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract).
// A host holds what concerns the one thing that the module draws, such as the
// block's state and the submit() that edits it. It also carries the CoreApi of
// its board as `core`, the one that frontends and plugins get (./core-api.ts).
// Through `core`, a module reads and edits the rest of the board, as a plugin
// does: it reads a blockr option or the status of another block, or mounts
// another block's output.
//
// A host follows changes through a getter and a subscription. The getter
// returns the same object until the event that announces a change fires, since
// React's useSyncExternalStore compares what it returns by identity.

import type { Condition } from "../protocol/index.ts";
import type { BlockStatus } from "../scheduler/index.ts";
import type { BlockId, Id, ModuleId, OptionId, RegistryId } from "./board.ts";
import type { CoreApi, CoreFailure, Notification, Raised, RequestOpts } from "./core-api.ts";
import type { Json } from "./json.ts";
import type { Log } from "./log.ts";

/** A block's state: its values for the formals of its class's `expr`. */
export type State = Readonly<Record<string, Json>>;

/**
 * What a module that core mounts exports as its default, beside the JS API
 * major it was built against, as `export const api = 1`: a block class's UI
 * module, a board option's UI, or an output's renderer. Core calls
 * render() whenever it mounts the module, with the element to draw in, the
 * host, and a signal that it aborts when it unmounts the module. The render()
 * function may be async and may return its cleanup, which core runs when it
 * aborts the signal. No module names the board options that it reads: R names
 * them in its reply to `hello`, as a block class names those of its UI module
 * and its requests, and an output family those of its outputs, which every
 * renderer of them reads. Core adds each to the board, with its definition's
 * default where the board lacks it, before it calls render(), and the host
 * gives the module their values through option(), which throws for any other
 * id.
 * The guide Mounting modules follows how core loads and mounts each kind of
 * module, and how long each mount lasts
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html).
 */
export interface BlockModule<S extends State = State> {
  /**
   * Draws the block's UI in `el`, and returns its cleanup, at once or once it
   * resolves.
   */
  render(args: { el: HTMLElement; host: BlockHost<S>; signal: AbortSignal }): Rendered;
}

/**
 * What the UI module of a board option exports as its default, as
 * `BlockModule` has it for the UI module of a block class.
 * A board option's UI reads its own board option's value alone, so it names no
 * board options.
 * The guide Mounting modules follows how core mounts it
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html).
 */
export interface OptionModule<V extends Json = Json> {
  /**
   * Draws the board option's UI in `el`, and returns its cleanup, at once or
   * once it resolves.
   */
  render(args: { el: HTMLElement; host: OptionHost<V>; signal: AbortSignal }): Rendered;
}

/**
 * What a renderer exports as its default, as `BlockModule` has it for the UI
 * module of a block class.
 * The guide Mounting modules follows when core mounts a renderer within the
 * mount of a block's output
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html).
 */
export interface OutputModule {
  /**
   * Draws the output that the host holds in `el`, and returns its cleanup, at
   * once or once it resolves.
   */
  render(args: { el: HTMLElement; host: OutputHost; signal: AbortSignal }): Rendered;
}

/**
 * What render() returns: its cleanup, or nothing, at once or once it resolves.
 */
export type Rendered = (() => void) | undefined | Promise<(() => void) | undefined>;

/**
 * What core gives the UI module of a block class: what concerns the block that
 * it draws, its state and context, its requests, its notifications and its
 * log, and the CoreApi of its board as `core`, through which the module reads
 * and edits the rest of the board, as a plugin does.
 * A module gets everything that it shares with the page through its host, but
 * for a library that it imports as it loads, such as React
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract).
 * The host follows changes through a getter and a subscription.
 * The getter returns the same object until the event that announces a change
 * fires, since React's useSyncExternalStore compares what it returns by
 * identity.
 * The guide Core API and the hosts follows what each host gives, and how long
 * it stays bound to its board
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html).
 */
export interface BlockHost<S extends State = State> {
  /** The block's id. */
  readonly block: BlockId;
  /** Its block class, since one module may serve several. */
  readonly class: RegistryId;
  /** The block's current state. */
  state(): S;
  /** What the client knows of the block besides its state. */
  context(): BlockContext;
  /**
   * Calls `fn` whenever the block's state or its context changes, as "state"
   * and "context" announce, until the function that it returns runs.
   */
  on(event: "state" | "context", fn: () => void): () => void;
  /**
   * One edit, on a user's action only, through core's command that sets the
   * block's state. It rejects with what refused it. Core also tells the user
   * why, through a notification of the code `board_edit_failed` about the
   * block, unless the module takes it through the notifier in `opts`, as
   * core's inputs do, which show why below themselves.
   * A state arg that the change gives as undefined, it unsets, as where the
   * user clears an arg without a default, which then stays out of the block's
   * state until something sets it.
   * The guide Editing the board follows a submit through the command
   * registry and the store, until the scheduler has raised the revisions
   * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/editing-the-board.html).
   */
  submit(change: Partial<S>, opts?: { notifier?(notifications: readonly Notification[]): void }): Promise<void>;
  /**
   * A request of the block class, with state args and parameters. It resolves
   * with the answer as R writes it, every vector as an array, or with a File
   * for a download.
   */
  request<T = Json>(
    name: string,
    args?: Partial<S> & Record<string, Json>,
    opts?: HostRequestOpts,
  ): Promise<T | Blob>;
  /**
   * A one-time evaluation of the block with parameters, which its
   * block_eval() method reads, such as a save button's `{ save: true }`.
   */
  evaluate(params: Record<string, Json>): Promise<BlockStatus>;
  /**
   * The id of what a package defines, as CoreApi's id() gives it, for the
   * module's calls that take one, as
   * module(host.id("blockr.dplyr", "filter")).
   */
  id<P extends string | null>(pkg: P, id: string): Id<P>;
  /**
   * A module another package offers, by its id, as
   * id("blockr.dplyr", "filter") gives it.
   */
  module<T = unknown>(id: ModuleId): Promise<T>;
  /**
   * Raises a notification of the module's, which concerns the block unless it
   * names another board object, and holds until the function that it returns
   * runs or the mount ends, as CoreApi's notify() raises a plugin's.
   */
  notify(notification: Raised): () => void;
  /**
   * A log whose lines name the package of the block's class, or none for a
   * class that is defined outside a package, as CoreApi's log() gives a
   * plugin's.
   */
  readonly log: Log;
  /**
   * The CoreApi of the board that the host was made on, as frontends and
   * plugins get it, for what the module reads or does beyond its own block.
   */
  readonly core: CoreApi;
}

/**
 * What the client knows of a block besides its state, as `BlockHost.context()`
 * gives it.
 */
export interface BlockContext {
  /** Its name, as "Head". */
  readonly name: string;
  /**
   * Its status, revision, conditions and summary, as the scheduler has them.
   */
  readonly status: BlockStatus;
  /**
   * Its linked inputs, in the order of its class's inputs, whose revisions
   * say when the data changed.
   */
  readonly inputs: readonly {
    /** The data input that a link feeds. */
    readonly input: string;
    /** The revision of the upstream block whose result the link carries. */
    readonly revision: number;
  }[];
  /**
   * Whether a demand keeps it evaluated, as the scheduler's demanded() has it:
   * whether what the frontend shows needs it, as a view that shows it or a
   * block downstream of it does. A request that the module follows (follow())
   * waits while it is false.
   */
  readonly demanded: boolean;
  /**
   * The value of a board option that its class reads, as the board holds it:
   * one that the class names in `options` in R, or that a request of the
   * class reads. It throws for any other id, a misspelled one included, naming
   * the class and the id.
   */
  option(id: OptionId): Json;
}

/**
 * The options of a host's request, such as the file of an upload or the bitmap
 * of a chart. The host fills in the blocks it reads, from the block's inputs or
 * the output it holds.
 * The conditions of R's reply raise notifications about the module's block or
 * board option, which the frontend shows, as on the block's card, unless the
 * module takes them through the request's notifier, as a module that shows
 * them itself does.
 */
export type HostRequestOpts = Omit<RequestOpts, "reads">;

/**
 * The options of an output's request: as a host's, with the request's scope.
 */
export interface OutputRequestOpts extends HostRequestOpts {
  /**
   * The scope of the request: "class" for one of the output class, as unless
   * given, or "renderer" for one of the renderer's own, which the host sends
   * naming the renderer.
   */
  scope?: "class" | "renderer";
}

/**
 * What core gives the UI module of a board option: what concerns the board
 * option that it draws, and the CoreApi of its board as `core`, as
 * `BlockHost` has it for a block.
 * The guide Core API and the hosts follows what each host gives, and how long
 * it stays bound to its board
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html).
 */
export interface OptionHost<V extends Json = Json> {
  /** The board option's id. */
  readonly option: OptionId;
  /**
   * The board option's value in the board, which core adds to the board with
   * the board option's default before it calls render(), where the board
   * lacks it. The host announces each change of it through "value".
   */
  value(): V;
  /**
   * Calls `fn` whenever the board option's value changes, as "value"
   * announces, until the function that it returns runs.
   */
  on(event: "value", fn: () => void): () => void;
  /**
   * Runs core's command that sets a board option. It rejects with what
   * refused it, which core also raises, about the board option, unless the
   * notifier in `opts` takes it, as for a block's submit().
   * The guide Editing the board follows a submit through the command
   * registry and the store
   * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/editing-the-board.html).
   */
  submit(value: V, opts?: { notifier?(notifications: readonly Notification[]): void }): Promise<void>;
  /** A request of the board option, never kept. */
  request<T = Json>(
    name: string,
    args?: Record<string, Json>,
    opts?: HostRequestOpts,
  ): Promise<T | Blob>;
  /**
   * Raises a notification of the module's, which concerns the board option
   * unless it names another board object, and holds until the function that
   * it returns runs or the mount ends.
   */
  notify(notification: Raised): () => void;
  /** A log whose lines name the package that defines the board option. */
  readonly log: Log;
  /**
   * The CoreApi of the board that the host was made on, as frontends and
   * plugins get it, for what the module reads or does beyond its own board
   * option.
   */
  readonly core: CoreApi;
}

/**
 * What core gives a renderer: what concerns the output of one block, and the
 * CoreApi of its board as `core`, as `BlockHost` has it for the UI module of a
 * block class.
 * The guide Core API and the hosts follows what each host gives
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html).
 */
export interface OutputHost {
  /** The id of the block whose output it holds. */
  readonly block: BlockId;
  /**
   * The output it holds, which its block class's coercion made from the
   * block's result.
   */
  output(): Json;
  /** The binary body it came with, if any, such as a plot's PNG. */
  body(): Blob | null;
  /**
   * The parameters that the output it holds was made with, such as a table's
   * page and sort.
   */
  params(): Json;
  /**
   * The value of a board option that the output family of its block's class
   * names for its outputs, as the output it holds was asked with. It throws
   * for any other id, a misspelled one included, naming the block's class, the
   * renderer and the id.
   */
  option(id: OptionId): Json;
  /**
   * The id of what a package defines, as CoreApi's id() gives it, for the
   * renderer's calls that take one, as
   * `option(host.id("blockr.core", "n_rows"))`.
   */
  id<P extends string | null>(pkg: P, id: string): Id<P>;
  /** Whether core is asking R for a newer output. */
  loading(): boolean;
  /**
   * Why the latest ask failed, while output() keeps what it held: R's
   * condition where R's error reply holds one, and core's failure otherwise.
   * Core raises it as a notification about the block too, which the frontend
   * places, so a renderer need not show it.
   */
  error(): Condition | CoreFailure | null;
  /**
   * Calls `fn` whenever what the host gives changes: the output, its body and
   * its parameters, whether core is asking R for a newer output, or why the
   * latest ask failed, as "output" announces, until the function that it
   * returns runs.
   */
  on(event: "output", fn: () => void): () => void;
  /**
   * Asks R for an output made with these, which params() returns once it
   * arrives.
   */
  setParams(params: Json): void;
  /**
   * A request of its output class, or with the scope "renderer" one of the
   * renderer's own, which R runs with the result that the output was made
   * from. The host holds it while the block reads stale or unevaluated, sends
   * it for the output of the block's current revision once core holds that
   * output, and rejects it at once where the block reads failed, invalid or
   * waiting, with the block's status.
   */
  request<T = Json>(
    name: string,
    args?: Record<string, Json>,
    opts?: OutputRequestOpts,
  ): Promise<T | Blob>;
  /**
   * Reports what the user did on the output, such as a selection, for a
   * plugin to act on.
   */
  emit(name: string, payload: Json): void;
  /**
   * Raises a notification of the renderer's, which comes from the block,
   * naming the renderer, concerns the block unless it names another board
   * object, and holds until the function that it returns runs or the renderer
   * is unmounted.
   */
  notify(notification: Raised): () => void;
  /** A log whose lines name the package of the renderer. */
  readonly log: Log;
  /**
   * The CoreApi of the board that the host was made on, as frontends and
   * plugins get it, for what the renderer reads or does beyond the output it
   * draws.
   */
  readonly core: CoreApi;
}
