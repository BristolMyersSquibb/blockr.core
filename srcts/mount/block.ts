// Mounting a block class's UI module, with a host made for the mount, as the
// contract has it (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract):
// 1. Core loads the module of the block's class, with its stylesheet, once
//    per page, and refuses one that declares another major of its JS API.
// 2. It adds to the board the board options that the class reads, as the
//    class's registry entry names them: those that the class names for its UI
//    module in `options`, and those that its requests read. It adds each with
//    its definition's default where the board lacks it, and adds again each
//    that a delta removes while the module is mounted, so that the board holds
//    the value of every board option that the module reads.
// 3. It calls the module's render() with the element, a host of the block's
//    own and a signal, which it aborts once the mount ends, and runs the
//    cleanup that render() returns. The host's context gives the module the
//    value of each of those board options through option(), which throws for
//    any other id.
// Where the module fails to load, declares another major or throws in
// render(), core leaves the element empty, so that the frontend alone says
// where the failure shows, while the page and the block's evaluation carry on.
// It raises a notification that names the module and concerns the block, with
// the module's package, which holds until the next board opens or the block
// leaves the board. So it raises one where a board option that the class
// reads does not go onto the board, as where its default fails: the module
// goes without none of them, and core ends a module that it has drawn once one
// does not go onto the board again. The notification that concerns the board
// option says why it is not on the board, once for the board, and names the
// board option's module where a loaded package defines the board option.
//
// A host keeps nothing of its own: the state is the store's, the status the
// scheduler's and the answers core's, so one block mounts in several places
// at once, each with a host of its own. A host is bound to the board it was
// made on and to its block. Once another board opens or the block leaves the
// board, core ends the mount, and the host's submit() and evaluate() reject.
// Every host that the mounts make carries the CoreApi of the board as `core`:
// the host of a block's UI, of a board option's UI and of a renderer. Core
// gives the mounts that CoreApi as it makes them.
// Where the store or the command registry refuses a submit, core tells the
// user why through a notification of the code `board_edit_failed` about the
// block, unless the submit's notifier takes it, and submit() rejects with the
// reason.
// What the module raises through its host's notify() names the block's UI
// module as its source, with the package of the block's class, and holds
// until the mount ends at the latest.
// Core makes the mounts anew for each board that opens, with a signal that
// aborts as the next board opens, which ends every mount.

import type { Commands } from "../commands/index.ts";
import { unevaluated } from "../scheduler/index.ts";
import type { Scheduler } from "../scheduler/index.ts";
import type { OptionEntry } from "../protocol/index.ts";
import { migratedOption, StoreError } from "../store/index.ts";
import type { Option, Store } from "../store/index.ts";
import type { Block, BlockId, Board, ModuleId, OptionId } from "../types/board.ts";
import type { CoreApi, SourceModule } from "../types/core-api.ts";
import type {
  BlockContext,
  BlockHost,
  BlockModule,
  HostRequestOpts,
  State,
} from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import type { RegistryEntry } from "../types/registry.ts";
import { createLog, log } from "../log/index.ts";
import {
  asError,
  coreNotification,
  errorMessage,
  isObject,
  jsonEqual,
  own,
  checkRaised,
  givenModuleId,
  givenNotifier,
  idText,
  interned,
  internedRecord,
  nestedRecord,
  nestedValue,
  notifyNothing,
  raiseNothing,
  refusedNothing,
  repliedNothing,
  sourceModule,
} from "../internal/index.ts";
import type { Notify, Raise, Refused, Replied } from "../internal/index.ts";
import { createAnswers } from "./answers.ts";
import type { Answers } from "./answers.ts";
import { ModuleError } from "./load.ts";
import type { Loader } from "./load.ts";
import { domMeasure } from "./measure.ts";
import type { Measure } from "./measure.ts";
import { mountOption } from "./option.ts";
import { createShelves, mountOutput } from "./output.ts";
import type { OnScreenOf, OutputEvent } from "./output.ts";
import { blockRequest } from "./requests.ts";
import { attempt, deferMount, mountableModule, onAbort, optionReader, REPLACED, withoutOptions } from "./shared.ts";
import { createUserPicks, memoryStorage } from "./user-picks.ts";
import type { UserPicks } from "./user-picks.ts";

// Each mount below starts once the work is done in which the frontend called
// it, and ends once the work is done in which the frontend called the cleanup
// that it returned (deferMount(), ./shared.ts).
export interface Mounts {
  // Mounts the UI module of the block's class in the element until the
  // returned cleanup runs. It throws where the board holds no such block.
  mountBlock(el: HTMLElement, block: BlockId): () => void;
  // Mounts the block's output, measured, asked of R while it is on screen and
  // drawn by the renderer that R names in it, until the returned cleanup runs
  // (./output.ts). It throws where the board holds no such block.
  mountOutput(el: HTMLElement, block: BlockId): () => void;
  // Mounts a board option's UI until the returned cleanup runs (./option.ts).
  // It throws where no package registers such a board option.
  mountOption(el: HTMLElement, option: OptionId): () => void;
  // Adds the board options to the board, each with its definition's default
  // where the board lacks it, and resolves with why any did not go onto the
  // board, as core logs it and raises a notification of it, naming `by`,
  // what requires the board option.
  // Mounts that add a board option at once share one call of a default that
  // is a function, and core keeps nothing of a default once the board holds
  // it. The origin of what it adds is "blockr.core".
  // A board option that keeps its value with the user goes onto the board
  // with the user's pick in place of its default, where the browser holds one
  // that the board takes (./user-picks.ts).
  addOptions(ids: readonly OptionId[], by: string): Promise<readonly string[]>;
  // Keeps the board options on the board while the caller needs them: it adds
  // those that the board lacks now, as addOptions() does, resolving `added`
  // with why any did not go onto the board, and adds again each that a delta
  // removes, until stop() runs. It calls `failed` with why one that a delta
  // removed did not go onto the board again, as core logs it.
  keepOptions(
    ids: readonly OptionId[],
    by: string,
    failed?: (failures: readonly string[]) => void,
  ): { readonly added: Promise<readonly string[]>; readonly stop: () => void };
}

// What R's reply to `hello` lists of a board option that the mounts read: the
// version of the shape of its value.
export type ListedOption = Pick<OptionEntry, "version">;

export interface MountsOptions {
  readonly store: Store;
  readonly commands: Pick<Commands, "run">;
  readonly scheduler: Pick<Scheduler, "evaluate" | "inputs" | "request" | "status" | "subscribe">;
  readonly loader: Loader;
  // Hears each event that an output's renderer emits.
  readonly emit?: (event: OutputEvent) => void;
  // Measures an output's element, through the DOM unless given.
  readonly measure?: Measure;
  // What CoreApi's onScreen says of an output, by its element (./output.ts).
  // Every output is on screen, as far as onScreen goes, unless given.
  readonly onScreen?: OnScreenOf;
  // Ends every mount as it aborts, as another board opens.
  readonly signal?: AbortSignal;
  // The CoreApi of the board. Every host that the mounts make carries it as
  // `core`, and a board option's default that is a function gets it, as one
  // that reads a blockr option does.
  readonly core: () => CoreApi;
  // Raises a notification of the board where a module cannot draw or a board
  // option does not go onto the board (../core/notifications.ts). It raises
  // none unless given.
  readonly raise?: Raise;
  // Holds a notification for each condition of R's latest reply to each
  // request of a mounted module, which concern the block or the board option
  // that the request was made for. It holds none unless given.
  readonly replied?: Replied;
  // Raises the notification that a mounted module gives through its host. It
  // raises none unless given.
  readonly notify?: Notify;
  // Tells the user why the store or the command registry refused what a
  // module submitted through its host, or hands that to the submit's
  // notifier (../core/core.ts). It tells nothing unless given.
  readonly refused?: Refused;
  // The board options that the loaded packages list, from R's reply to
  // `hello`, by package and then by id, each with the version of the shape of
  // its value, which the user's pick of a board option that keeps its value
  // with the user records (./user-picks.ts). The mounts know none unless
  // given.
  readonly listedOptions?: Readonly<Record<string, Readonly<Record<string, ListedOption>>>>;
  // The user's picks of the board options that keep their value with the
  // user, which outlive the board (./user-picks.ts). Unless given, the mounts
  // keep each pick for the board alone.
  readonly userPicks?: UserPicks;
}

// The origin of what core changes on the board itself, such as the board
// options that a module requires.
const CORE = "blockr.core";

// Core's commands that the mounts run.
const SET_OPTION = interned(CORE, "set_option");
const CHANGE_BLOCK = interned(CORE, "change_block");

// The status of a block that the scheduler has not seen yet.
const NO_STATUS = Object.freeze(unevaluated(0, false));

// What onScreen says of every output where core is given nothing, as a test
// may give: that it holds what the output sits in.
const EVERY_OUTPUT_ON_SCREEN: OnScreenOf = { holds: () => true, subscribe: () => () => undefined };

export function createMounts(options: MountsOptions): Mounts {
  const { store, commands, scheduler, loader } = options;
  // Aborts as another board opens in place of this one.
  const replaced = options.signal ?? new AbortController().signal;
  const answers = createAnswers(scheduler, replaced);
  const shelves = createShelves();
  const measure = options.measure ?? domMeasure();
  const emit = options.emit ?? ((): void => undefined);
  const raise = options.raise ?? raiseNothing;
  const replied = options.replied ?? repliedNothing;
  const notify = options.notify ?? notifyNothing;
  const refused = options.refused ?? refusedNothing;
  const listedOptions = options.listedOptions ?? {};
  const onScreen = options.onScreen ?? EVERY_OUTPUT_ON_SCREEN;

  // What core keeps of the board, which goes with the mounts as another board
  // opens: the answers of requests, and of each block's output its parameters
  // and its last output.
  store.subscribe((change) => {
    if ("opened" in change) return;
    for (const id of change.delta.blocks?.rm ?? []) shelves.drop(id);
  });

  // Keeps the user's pick of each board option that keeps its value with the
  // user, as anything but core sets the board option's value: its UI, a
  // command or the assistant. Where anything but core removes the value, core
  // forgets the pick, so that the default applies again. Core stores nothing
  // for a default that it puts on the board, so that a default that reads the
  // system's preference follows that preference until the user picks.
  const userPicks = options.userPicks ?? createUserPicks(memoryStorage());
  // The version of the shape of a board option that keeps its value with the
  // user, as R's reply to `hello` lists it, which the user's pick of it
  // records, and undefined for any other board option. Mounts built without
  // the reply, as in a test, know none, and keep no pick.
  const pickVersion = (id: OptionId): number | undefined =>
    store.options.registered().get(id)?.scope === "user" ? nestedValue(listedOptions, id)?.version : undefined;
  store.subscribe((change) => {
    if ("opened" in change || change.origin === CORE) return;
    for (const { id, value } of change.delta.options?.set ?? []) {
      const version = pickVersion(id);
      if (version !== undefined) userPicks.set(id, { value, version });
    }
    for (const id of change.delta.options?.unset ?? []) {
      if (pickVersion(id) !== undefined) userPicks.remove(id);
    }
  });

  // The defaults that core resolves, each only until it settles, so that the
  // mounts that need one at once share one call of a default that is a
  // function.
  const resolving = new Map<OptionId, Promise<Json>>();
  // What core has logged for the board, each once.
  const reported = new Set<string>();

  // Logs why a board option did not go onto the board, and raises a
  // notification of it that concerns the board option, once for the board.
  // Where a loaded package defines the board option, its default failed or
  // does not fit its schema, so the notification names the board option's
  // module.
  function failure(option: OptionId, message: string): readonly string[] {
    if (!replaced.aborted && !reported.has(message)) {
      reported.add(message);
      log.error(message);
      const concerns = store.options.registered().has(option)
        ? { module: sourceModule({ option }, option.package) }
        : { about: { option } };
      raise(coreNotification("board_option_failed", "error", message, concerns));
    }
    return [message];
  }

  function resolveDefault(id: OptionId, def: Option): Promise<Json> {
    const pending = resolving.get(id);
    if (pending !== undefined) return pending;
    const given = def.default;
    const started =
      typeof given === "function" ? Promise.resolve().then(() => given(options.core())) : Promise.resolve(given);
    resolving.set(id, started);
    const settled = (): void => {
      if (resolving.get(id) === started) resolving.delete(id);
    };
    started.then(settled, settled);
    return started;
  }

  async function addOptions(ids: readonly OptionId[], by: string): Promise<readonly string[]> {
    const failures = await Promise.all(
      [...new Set(ids)].map(async (id): Promise<readonly string[]> => {
        if (nestedValue(store.board().options, id) !== undefined) return [];
        const def = store.options.registered().get(id);
        if (def === undefined) {
          return failure(id, `The board option "${idText(id)}", which ${by} requires, is defined by no package loaded.`);
        }
        // A pick waits a turn, as a default does, since the store may be
        // announcing the board's opening, which no subscriber may change.
        const picked = boardPick(def);
        let value: Json;
        try {
          value = await (picked === undefined ? resolveDefault(id, def) : Promise.resolve(picked));
        } catch (error) {
          return failure(id, `The default of the board option "${idText(id)}", which ${by} requires, failed: ${errorMessage(error)}`);
        }
        // Something may have set it while the default resolved, and another
        // board may have opened, which takes the board options its own mounts
        // require.
        if (replaced.aborted || nestedValue(store.board().options, id) !== undefined) return [];
        try {
          await commands.run(SET_OPTION, { id, value }, CORE);
        } catch (error) {
          return failure(
            id,
            `The default of the board option "${idText(id)}", which ${by} requires, did not go onto the board: ${errorMessage(error)}`,
          );
        }
        return [];
      }),
    );
    return failures.flat();
  }

  // The user's pick of a board option that keeps its value with the user,
  // where the browser holds one that the board takes, as the store checks it,
  // and undefined otherwise, as for any other board option.
  // A pick from an earlier version of the board option's shape goes through
  // the board option's `migrate`, as a value that a board records does as the
  // board opens (../store/open.ts), while the browser keeps the pick as it is.
  // Core leaves a pick from a later version alone, as an app on the origin
  // that runs a later version of the package stored, and takes the default,
  // since no migration converts a value back.
  // Core forgets a pick that the board refuses or whose migration fails, and
  // logs it.
  function boardPick(def: Option): Json | undefined {
    const { id } = def;
    const version = pickVersion(id);
    if (version === undefined) return undefined;
    const pick = userPicks.get(id);
    if (pick === undefined) return undefined;
    if (pick.version > version) {
      log.debug(
        `Core takes the default of the board option "${idText(id)}" and leaves the user's pick of it alone, which records version ${String(pick.version)} of its shape, while R gives version ${String(version)}.`,
      );
      return undefined;
    }
    try {
      const value = pick.version === version ? pick.value : migratedOption(def, pick.value, pick.version);
      store.dryRun({ options: { set: [{ id, value }] } });
      return value;
    } catch (error) {
      userPicks.remove(id);
      // The failures of a refusal, without the line that heads them, which
      // names the delta or the board that the store would refuse.
      const why = error instanceof StoreError ? error.failures.join(" ") : errorMessage(error);
      log.warn(`Core forgot the user's pick of the board option "${idText(id)}" and takes its default instead: ${why}`);
      return undefined;
    }
  }

  // Keeps the board options on the board while the caller needs them: it adds
  // those that the board lacks now, and adds again each that a delta removes,
  // until stop() runs. It calls `failed` with why one that a delta removed did
  // not go onto the board again, as core logs it.
  function keepOptions(
    ids: readonly OptionId[],
    by: string,
    failed: (failures: readonly string[]) => void = () => undefined,
  ): { readonly added: Promise<readonly string[]>; readonly stop: () => void } {
    if (ids.length === 0) return { added: Promise.resolve([]), stop: () => undefined };
    let stopped = false;
    const off = store.subscribe((change, board) => {
      if ("opened" in change) return;
      const removed = (change.delta.options?.unset ?? []).filter(
        (id) => ids.includes(id) && nestedValue(board.options, id) === undefined,
      );
      if (removed.length === 0) return;
      void addOptions(removed, by).then((failures) => {
        if (!stopped && failures.length > 0) failed(failures);
      });
    });
    return {
      added: addOptions(ids, by),
      stop: () => {
        stopped = true;
        off();
      },
    };
  }

  // Checks the call at once, and starts the mount once the work in which the
  // frontend called mountBlock() is done (deferMount(), ./shared.ts).
  function mountBlock(el: HTMLElement, block: BlockId): () => void {
    if (replaced.aborted) throw new Error(REPLACED);
    const found = own(store.board().blocks, block);
    if (found === undefined) {
      throw new Error(`The board holds no block "${block}" to mount.`);
    }
    const entry = store.blockRegistry().get(found.registry_id);
    if (entry === undefined) {
      throw new Error(`The block registry has no class "${idText(found.registry_id)}" for block "${block}".`);
    }
    return deferMount(() => startBlock(el, block, entry));
  }

  // Mounts the block's UI module in the element, and returns what ends the
  // mount, or undefined if another board has opened or the block has left the
  // board since the frontend called mountBlock().
  function startBlock(el: HTMLElement, block: BlockId, entry: RegistryEntry): (() => void) | undefined {
    if (replaced.aborted || own(store.board().blocks, block) === undefined) return undefined;
    const pkg = entry.package;
    // The block's UI module, with the package of its class.
    const module = sourceModule({ block }, pkg);
    const by = `the UI module of block class "${idText(entry)}"`;

    // The mount ends as its signal aborts, which may happen whenever the
    // loading below awaits.
    const controller = new AbortController();
    const { signal } = controller;
    const ended = (): boolean => signal.aborted;
    let cleanup: (() => void) | undefined;
    // Stops keeping the module's board options on the board, once it has
    // loaded.
    let stopKeeping: (() => void) | undefined;

    const end = (): void => {
      if (ended()) return;
      offEnd();
      host.drop();
      stopKeeping?.();
      controller.abort();
      // The cleanup runs where render() has returned it, and runs at once
      // where render() resolves with it later.
      if (cleanup !== undefined) attempt(cleanup);
      el.replaceChildren();
    };

    const host = blockHost({
      store,
      commands,
      scheduler,
      loader,
      answers,
      core: options.core(),
      block,
      entry,
      module,
      replaced,
      replied,
      notify,
      refused,
      unbound: end,
    });
    const offEnd = onAbort(replaced, end);

    void (async () => {
      let exports: unknown;
      try {
        exports = await loader.load({ module: entry.module, ...(entry.css === undefined ? {} : { css: entry.css }) }, pkg);
      } catch (error) {
        fail(error);
        return;
      }
      if (ended()) return;

      let mod: BlockModule;
      try {
        mod = mountableModule(exports, entry.module, pkg);
      } catch (error) {
        fail(error);
        return;
      }

      // Where a board option that the class reads does not go onto the
      // board, which core has reported, the module does not draw, and core
      // raises why. A module that has drawn ends then.
      const named = classOptions(entry);
      const kept = keepOptions(named, by, () => {
        if (ended()) return;
        end();
        lacking(named);
      });
      stopKeeping = kept.stop;
      const failures = await kept.added;
      if (ended()) return;
      if (failures.length > 0) {
        kept.stop();
        lacking(named);
        return;
      }
      host.name(named);

      try {
        const rendered = await mod.render({ el, host, signal });
        if (typeof rendered !== "function") return;
        if (ended()) attempt(rendered);
        else cleanup = rendered;
      } catch (error) {
        fail(new ModuleError(entry.module, pkg, `failed in render(): ${errorMessage(error)}`, { cause: error }));
      }
    })();

    // A module that cannot draw, which leaves its element empty.
    function fail(error: unknown): void {
      if (ended()) return;
      log.error(asError(error));
      raise(coreNotification("module_failed", "error", errorMessage(error), { module }));
    }

    // Raises that the module cannot draw without the board options that the
    // class reads and that the board lacks, which concerns the block, beside
    // the notification about each board option.
    function lacking(ids: readonly OptionId[]): void {
      const missing = ids.filter((id) => nestedValue(store.board().options, id) === undefined);
      raise(coreNotification("module_failed", "error", withoutOptions(by, missing), { module }));
    }

    return end;
  }

  return {
    mountBlock,
    mountOutput: (el, block) =>
      mountOutput(
        {
          store,
          scheduler,
          loader,
          answers,
          shelves,
          measure,
          replaced,
          addOptions,
          keepOptions,
          emit,
          raise,
          replied,
          notify,
          onScreen,
          core: options.core(),
        },
        el,
        block,
      ),
    mountOption: (el, option) =>
      mountOption(
        { store, commands, scheduler, replaced, keepOptions, raise, replied, notify, refused, core: options.core() },
        el,
        option,
      ),
    addOptions,
    keepOptions,
  };
}

// The board options that a block class reads, by id, each once, as its
// registry entry names them: those that the class names for its UI module,
// and those that its requests read.
function classOptions(entry: RegistryEntry): readonly OptionId[] {
  const read = Object.values(entry.requests).flatMap((request) => request.options);
  return [...new Set([...(entry.options ?? []), ...read].map(internedRecord))];
}

interface HostDeps {
  readonly store: Store;
  readonly commands: Pick<Commands, "run">;
  readonly scheduler: Pick<Scheduler, "evaluate" | "inputs" | "status" | "subscribe">;
  readonly loader: Loader;
  readonly answers: Answers;
  // The CoreApi of the board, which the host carries as `core`.
  readonly core: CoreApi;
  readonly block: BlockId;
  readonly entry: RegistryEntry;
  // The block's UI module, with the package of its class, which a class
  // defined outside a package lacks.
  readonly module: SourceModule;
  // Aborts as another board opens in place of the host's.
  readonly replaced: AbortSignal;
  readonly replied: Replied;
  readonly notify: Notify;
  readonly refused: Refused;
  // What ends the mount once the host is no longer bound to its board and
  // its block.
  readonly unbound: () => void;
}

// A block's host, with what only its mount calls: name() takes the board
// options that the class reads, whose values the context gives, and drop()
// stops it following the board and withdraws the notifications that the
// module raised.
interface MountedHost extends BlockHost {
  name(options: readonly OptionId[]): void;
  drop(): void;
}

// The values of the board options that the option() of each context gives, by
// the context, which sameContext() compares, by package and then by id, as the
// board holds them.
const contextValues = new WeakMap<BlockContext, Board["options"]>();

function blockHost(deps: HostDeps): MountedHost {
  const { store, commands, scheduler, block, entry } = deps;

  // The board as the host last heard it from the store.
  let seen = store.board();
  let named: readonly OptionId[] = [];
  let state = mountedBlock(seen)?.state ?? {};
  let context = blockContext(mountedBlock(seen));
  // Whether the host follows the board, and whether it saw its block leave,
  // after which it changes nothing.
  let following = true;
  let gone = false;
  const listeners = { state: new Set<() => void>(), context: new Set<() => void>() };
  // What withdraws each notification that the module raised and that holds.
  const notified = new Set<() => void>();

  function mountedBlock(board: typeof seen): Block | undefined {
    return own(board.blocks, block);
  }

  function blockContext(now: Block | undefined): BlockContext {
    const recipe = scheduler.inputs(block)?.recipe ?? [];
    const values = Object.freeze(
      nestedRecord(
        named.flatMap((id): [OptionId, Json][] => {
          const value = nestedValue(seen.options, id);
          return value === undefined ? [] : [[id, value]];
        }),
      ),
    );
    const context: BlockContext = Object.freeze({
      name: now?.name ?? "",
      status: scheduler.status(block) ?? NO_STATUS,
      inputs: Object.freeze(
        recipe.flatMap((input) =>
          input.block === undefined
            ? []
            : [Object.freeze({ input: input.input, revision: scheduler.status(input.block)?.revision ?? 0 })],
        ),
      ),
      option: optionReader(
        values,
        named,
        (id) => `The block class "${idText(entry)}" names no board option "${id}" in R, so its UI module cannot read it.`,
      ),
    });
    contextValues.set(context, values);
    return context;
  }

  // Whether the host is still bound to the board it was made on and to its
  // block, so that an edit never lands on a board opened in the meantime. A
  // host that its mount dropped is bound while the board holds its block, so
  // that a module can submit an edit still pending as it unmounts.
  function bound(): boolean {
    return !gone && !deps.replaced.aborted && Object.hasOwn(store.board().blocks, block);
  }

  function announce(event: keyof typeof listeners): void {
    for (const fn of [...listeners[event]]) {
      try {
        fn();
      } catch (error) {
        log.error(asError(error));
      }
    }
  }

  // Takes the board as it is, and announces what changed of the state and the
  // context, the state first.
  function refresh(): void {
    const now = mountedBlock(seen);
    if (now === undefined) {
      unbind();
      return;
    }
    const stateChanged = now.state !== state;
    if (stateChanged) state = now.state;
    const next = blockContext(now);
    const contextChanged = !sameContext(context, next);
    if (contextChanged) context = next;
    if (stateChanged) announce("state");
    if (contextChanged) announce("context");
  }

  function unbind(): void {
    if (gone) return;
    gone = true;
    stop();
    deps.unbound();
  }

  const offStore = store.subscribe((_change, board) => {
    seen = board;
    refresh();
  });
  // Within a change to the board, the scheduler hears of it before the host
  // does, and the host then waits for the store to tell it, so that it reads
  // the change as the store announces it, the state before the context.
  const offScheduler = scheduler.subscribe(() => {
    if (following && store.board() === seen) refresh();
  });

  function stop(): void {
    following = false;
    offStore();
    offScheduler();
  }

  const unboundError = (): Error =>
    new Error(
      deps.replaced.aborted
        ? `Another board opened, so the host of block "${block}" no longer changes it.`
        : `Block "${block}" left the board, so its host no longer changes it.`,
    );

  return {
    block,
    class: interned(entry.package, entry.id),
    state: () => state,
    context: () => context,
    on(event, fn) {
      // A module in plain JS may name another event, which the types refuse.
      const heard = own(listeners, event);
      if (heard === undefined) {
        throw new Error(`A block's host announces "state" and "context", not ${JSON.stringify(event)}.`);
      }
      const wrapped = (): void => {
        fn();
      };
      heard.add(wrapped);
      return () => {
        heard.delete(wrapped);
      };
    },
    // The store commits what the command sets before submit() returns, as it
    // commits every command that does not prepare.
    async submit(change, opts) {
      if (!bound()) throw unboundError();
      if (!isObject(change)) throw new TypeError("A submit takes the state args it changes, as an object.");
      const notifier = givenNotifier(opts, `a submit of block "${block}"`);
      const set = Object.fromEntries(Object.entries(change).filter(([, value]) => value !== undefined));
      const unset = Object.entries(change).flatMap(([arg, value]) => (value === undefined ? [arg] : []));
      try {
        await commands.run(CHANGE_BLOCK, { id: block, state: set as State, ...(unset.length === 0 ? {} : { unset }) });
      } catch (error) {
        deps.refused(error, { block }, notifier);
        throw error;
      }
    },
    request<T = Json>(
      name: string,
      args: Readonly<Record<string, Json | undefined>> = {},
      opts: HostRequestOpts = {},
    ): Promise<T | Blob> {
      if (!bound()) return Promise.reject(unboundError());
      return blockRequest({ ...deps, bound, unboundError }, block, entry, name, args, opts) as Promise<T | Blob>;
    },
    async evaluate(params) {
      if (!bound()) throw unboundError();
      if (!isObject(params)) {
        throw new TypeError("A host's evaluate() takes the parameters that the block's block_eval() method reads, as an object.");
      }
      const statuses = await scheduler.evaluate([block], params);
      const status = own(statuses, block);
      if (status === undefined) throw unboundError();
      return status;
    },
    id: interned,
    module<T = unknown>(id: ModuleId): Promise<T> {
      return deps.loader.module(givenModuleId(id)) as Promise<T>;
    },
    notify(notification) {
      const given = checkRaised(notification);
      if (!following) return () => undefined;
      const withdraw = deps.notify(deps.module, given);
      const mine = (): void => {
        notified.delete(mine);
        withdraw();
      };
      notified.add(mine);
      return mine;
    },
    log: createLog(deps.module.package ?? null),
    core: deps.core,
    name(options) {
      named = options;
      context = blockContext(mountedBlock(seen));
    },
    drop() {
      stop();
      for (const withdraw of [...notified]) withdraw();
    },
  };
}

function sameContext(a: BlockContext, b: BlockContext): boolean {
  return (
    a.name === b.name &&
    a.status === b.status &&
    a.inputs.length === b.inputs.length &&
    a.inputs.every((input, i) => input.input === b.inputs[i]?.input && input.revision === b.inputs[i].revision) &&
    jsonEqual(contextValues.get(a) ?? {}, contextValues.get(b) ?? {})
  );
}
