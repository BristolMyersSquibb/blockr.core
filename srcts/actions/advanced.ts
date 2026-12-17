// The advanced action of a board action, as Board actions has it
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#the-advanced-action):
// a module that holds every option of its board action, as the block picker
// holds a new block's class, id, name and input, and that core shows in a
// place with enough room. It meets the contract of a UI module, with CoreApi
// in place of a host
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract).
// Core renders it with the element, CoreApi, the target, a signal, which
// aborts as core unmounts it, and done(). Opened from the open icon of a
// quick action, it gets `picked` and `filter` too (./quick.ts). Its render()
// may be async and may return its cleanup.
//
// Core opens a board action's advanced action from the board action's row in a
// menu, where the board action has no quick action or its quick gives no level
// for the target, from trigger() on such a board action, and from the open
// icon of a level of its quick action or of an item (./actions.ts).
// It shows the advanced action in a place, the first of these that is given:
// 1. The `advanced` that the caller of menu() or trigger() gives.
// 2. The `advanced` member of the module of the frontend that draws the
//    board.
// 3. Core's dialog (showDialog(), below).
// Core calls the place with the board action's label as the title, the
// target, a mount() and a close(). The place renders the advanced action
// through mount(), and calls close() as the user closes the place. A place
// shows one advanced action at a time: where core opens another in the same
// place, the one before ends, as at a close(). The place mounts the advanced
// action once, and a second mount() ends the first.
// Core renders the advanced action once the work in which the place called
// mount() is done.
// It renders nothing if the place has ended that mount by then, through its
// cleanup or a later mount().
// Core unmounts the advanced action once the work is done in which the place
// called close() or the cleanup that mount() returned.
// So a place may call them wherever it draws, from a React effect too.
// Within React's work, flushSync() does not flush.
// React would then log an error, and draw a form of core's only once
// drawForm() had returned (../ui/ui.tsx).
// React would also put off unmounting a module written in React until core
// had emptied the element, and then fail to remove what the module drew.
// If the board no longer holds a board object that the target names by the
// time core comes to render the advanced action, core ends it instead, as a
// done() without a batch does.
//
// The call done() ends the advanced action in these steps:
// 1. Where the advanced action hands it no batch, or an empty one, core runs
//    nothing.
// 2. Otherwise, if the caller gives `extend`, core plans the batch once, as
//    core.commands.plan() does, and hands its deltas to `extend`. Then it runs
//    the batch as one step of the user, with the commands that `extend`
//    returns at its end.
// 3. Where the store or the command registry refuses the batch, done()
//    rejects with the refusal, and the advanced action stays as it is, so that
//    it shows why close to its submit. The notifier of done() takes the
//    batch's notifications, or else the caller's notifier, or else core raises
//    them.
// 4. Otherwise core unmounts the advanced action, and calls the function that
//    the place returned. The place then closes.
// Where a board object that the target names leaves the board, core ends the
// advanced action as a done() without a batch does, so that no form edits
// what the board no longer holds. An input's target names its block.
// An advanced action ends once, and the promise of the opening resolves then,
// which is what trigger() waits for. A mount() after the end renders nothing.
//
// A plugin may render an advanced action in room of its own through
// mountAdvanced(). There done() runs the batch, without `extend`, and core
// renders the advanced action again, so that the plugin's picker is ready for
// the next block. Where the target leaves the board, core unmounts it and
// renders it no more.
// Core renders it first once the work in which the plugin called
// mountAdvanced() is done.
// Core unmounts it once the work in which the plugin called the cleanup is
// done, as for a place.
//
// Every mount ends as the next board opens, and so does core's dialog.
// Where an advanced action throws in render(), core logs that as a fault of
// the board action's package and raises a notification of the code
// `module_failed`, about the plugin whose class lists the board action, and
// leaves the element empty.

import { attempt, deferMount, onAbort } from "../mount/index.ts";
import type { Delta, Store } from "../store/index.ts";
import type { BoardActionId, PluginClassId } from "../types/board.ts";
import type { BoardObject, CoreApi, FrontendModule, Notification, Notifier } from "../types/core-api.ts";
import type { Rendered } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import { log } from "../log/index.ts";
import { asError, coreNotification, errorMessage, givenNotifier, holdsObject, idText, interned, sourceModule } from "../internal/index.ts";
import type { BoardAction, CommandCall, Target } from "./actions.ts";
import { isElement } from "./given.ts";
import { isBatch } from "./quick.ts";

/**
 * What the module of an advanced action exports as its default, beside the
 * major of core's JS API that it was built against, as `export const api = 1`:
 * a module that holds every option of its board action, as the block picker
 * holds a new block's class, id, name and input, and that core shows in a
 * place with enough room
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#the-advanced-action).
 * It meets the contract of a UI module, with CoreApi in place of a host
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract).
 * The guide to board actions shows where core shows an advanced action, and
 * what done() does
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html#advanced-actions).
 */
export interface AdvancedModule {
  /**
   * Draws the advanced action in `el`, and returns its cleanup, at once or
   * once it resolves.
   * Core calls it with the element, CoreApi, the target, a signal, which
   * aborts as core unmounts the module, and done().
   * Opened from the open icon of a quick action, it gets `picked` and
   * `filter` too.
   */
  render(args: {
    el: HTMLElement;
    core: CoreApi;
    target: Target;
    /**
     * What the open icon handed it: the level's `picked` or the item's
     * `advanced`, and the text in the level's filter.
     */
    picked?: Json;
    filter?: string;
    signal: AbortSignal;
    /**
     * Runs the batch as one step of the user and ends the advanced action, or
     * with no batch only ends it, and rejects where the batch is refused. It
     * needs no `this`, so that a module may take it out of its args.
     */
    done: (calls?: readonly CommandCall[], opts?: { notifier?(notifications: readonly Notification[]): void }) => Promise<void>;
  }): Rendered;
}

// A place with enough room for an advanced action, as the `advanced` member
// of a frontend's module gives one, and as the caller of menu() or trigger()
// may give one in its place.
export type Place = NonNullable<FrontendModule["advanced"]>;
// What core hands a place.
export type PlaceArgs = Parameters<Place>[0];

// Shows an advanced action in core's dialog, as a place does, until the
// function that it returns runs, or until the signal aborts. The keyboard's
// focus returns to `el` as the dialog closes. The dialog names the board action
// by `id` in what it logs.
export type ShowDialog = (
  args: PlaceArgs,
  at: { readonly el: HTMLElement; readonly id: BoardActionId; readonly signal?: AbortSignal },
) => () => void;

// How a batch of a done() runs: with the caller's `extend`, named by the call
// that gave it, and with the notifier that takes the batch's notifications.
export interface Batching {
  readonly call?: string;
  readonly extend?: ((deltas: readonly Delta[]) => unknown) | undefined;
  readonly notifier?: Notifier | undefined;
}

export interface AdvancedParts {
  // The store of the open board, whose changes end an advanced action whose
  // target leaves the board.
  readonly store: Pick<Store, "board" | "hasBoard" | "subscribe">;
  // CoreApi, which each advanced action gets.
  readonly core: () => CoreApi;
  // Whether a menu of the target offers the board action now.
  readonly applies: (action: BoardAction, target: Target) => boolean;
  // Runs a batch of the board action as one step of the user, as menu() runs
  // the batch of a row.
  readonly run: (batch: readonly CommandCall[], batching: Batching) => Promise<void>;
  // The place of the frontend that draws the board, where its module gives
  // `advanced`.
  readonly frontend: () => Place | undefined;
  readonly dialog: ShowDialog;
  // Raises one of core's notifications: here, that an advanced action failed
  // in render().
  readonly raise: (notification: Omit<Notification, "id">) => void;
  // The plugin class that lists the board action with the id given, or
  // undefined for one of core's own.
  readonly classOf: (action: BoardAction) => PluginClassId | undefined;
  // Aborts as the next board opens, which ends every advanced action.
  readonly signal?: AbortSignal;
}

// What opens an advanced action from a menu or a trigger: the element that the
// user triggered from, the caller's place, `extend` and notifier, and what the
// open icon hands the advanced action. The caller's place is the function that
// shows the advanced action, and what names the place, so that the place shows
// one advanced action at a time.
export interface Opening {
  readonly el: HTMLElement;
  readonly place?: { readonly show: Place; readonly key: unknown } | undefined;
  readonly extend?: ((deltas: readonly Delta[]) => unknown) | undefined;
  readonly call?: string;
  readonly notifier?: Notifier | undefined;
  readonly picked?: Json;
  readonly filter?: string;
}

export interface Advanced {
  // Shows the board action's advanced action on the target in its place, and
  // resolves once it ends: once done() ends it, its place closes, or another
  // board opens.
  open(action: BoardAction, target: Target, opening: Opening): Promise<void>;
  // Renders the board action's advanced action in a plugin's room, as
  // CoreApi's mountAdvanced() does, until the function that it returns runs.
  mount(el: HTMLElement, action: BoardAction, target: Target, picked: Json | undefined): () => void;
}

// What names the place of core's dialog, which shows what neither a caller
// nor the frontend shows, and the frontend's place.
const DIALOG = Symbol("core's dialog");
const FRONTEND = Symbol("the frontend's place");

// An advanced action that a place shows, from the call that opened it until
// it ends.
interface Shown {
  readonly action: BoardAction;
  readonly target: Target;
  readonly opening: Opening;
  // What shows it, core's dialog or a place, and what names its place.
  place: Place | typeof DIALOG;
  key: unknown;
  // What unmounts the module that the place mounted, while it is mounted.
  unmount: (() => void) | undefined;
  // What names the latest mount() of the place, which ends those before it.
  latest: object | undefined;
  // Whether it has ended: done() ended it, its target left the board, its
  // place closed or shows another, or another board opened.
  closed: boolean;
  // What the place returned, which core calls once done() ends the advanced
  // action or its target leaves the board.
  // Core renders the advanced action only once the place has returned, so
  // nothing ends it before.
  ended: () => void;
  // Resolves the promise of open().
  readonly settle: () => void;
}

// What runs a batch of a mounted advanced action's done(), and what follows.
type Finish = (calls: readonly CommandCall[] | undefined, notifier: Notifier | undefined) => Promise<void>;

export function createAdvanced(parts: AdvancedParts): Advanced {
  const { store } = parts;
  // The advanced action that each place shows, by what names the place.
  const places = new Map<unknown, Shown>();

  if (parts.signal !== undefined) {
    onAbort(parts.signal, () => {
      for (const shown of [...places.values()]) close(shown);
    });
  }

  // Renders the advanced action's module in the element, with the target and
  // what else it gets, until the function that it returns runs. The store's
  // changes call `left` where a board object that the target names leaves the
  // board while no done() runs, and so does a done() that the store refused
  // once the board no longer holds it.
  function render(
    el: HTMLElement,
    action: BoardAction,
    target: Target,
    given: { readonly picked?: Json; readonly filter?: string },
    finish: Finish,
    left: () => void,
  ): () => void {
    const module = action.advanced;
    const controller = new AbortController();
    const { signal } = controller;
    let cleanup: (() => void) | undefined;
    let pending = false;

    const gone = (): boolean => !signal.aborted && !pending && !held(target);
    const offStore = store.subscribe(() => {
      if (gone()) left();
    });
    const end = (): void => {
      if (signal.aborted) return;
      controller.abort();
      offStore();
      offBoard();
      if (cleanup !== undefined) attempt(cleanup);
      el.replaceChildren();
    };
    const offBoard = parts.signal === undefined ? () => undefined : onAbort(parts.signal, end);

    const done = (calls?: readonly CommandCall[], opts?: { notifier?(notifications: readonly Notification[]): void }): Promise<void> => {
      if (signal.aborted) {
        return Promise.reject(new Error(`The advanced action of the board action "${idText(action)}" has ended, so its done() runs nothing.`));
      }
      if (pending) {
        return Promise.reject(new Error(`The advanced action of the board action "${idText(action)}" runs a done() already.`));
      }
      let notifier: Notifier | undefined;
      try {
        notifier = givenNotifier(opts, "done()");
      } catch (error) {
        return Promise.reject(asError(error));
      }
      // A module in plain JS may give what is no batch, which the types refuse.
      const batch: unknown = calls;
      if (batch !== undefined && !isBatch(batch)) {
        return Promise.reject(
          new TypeError(
            `The done() of the advanced action of the board action "${idText(action)}" takes a batch of commands, as [{ id: core.id("blockr.core", "remove_block"), args: { id: "a" } }], or none.`,
          ),
        );
      }
      pending = true;
      return finish(batch, notifier).finally(() => {
        pending = false;
        if (gone()) left();
      });
    };

    // The cleanup that render() returns, at once or once it resolves, which
    // runs at once where core has unmounted the module by then.
    const took = (rendered: unknown): void => {
      if (typeof rendered !== "function") return;
      if (signal.aborted) attempt(rendered as () => void);
      else cleanup = rendered as () => void;
    };
    if (module !== undefined) {
      let rendered: Rendered;
      try {
        rendered = module.render({ el, core: parts.core(), target, ...given, signal, done });
      } catch (error) {
        failed(action, error);
        return end;
      }
      if (isThenable(rendered)) {
        Promise.resolve(rendered).then(took, (error: unknown) => {
          if (!signal.aborted) failed(action, error);
        });
      } else {
        took(rendered);
      }
    }
    return end;
  }

  // An advanced action that throws in render(), which is a fault of the
  // board action's package.
  function failed(action: BoardAction, error: unknown): void {
    const why = new Error(`The advanced action of the board action "${idText(action)}" failed in render(): ${errorMessage(error)}`, { cause: error });
    log.error(why);
    const plugin = parts.classOf(action);
    parts.raise(
      coreNotification("module_failed", "error", why.message, plugin === undefined ? {} : { module: sourceModule({ plugin }, plugin.package) }),
    );
  }

  // Whether the board holds every board object that the target names, the
  // board as a whole too, and the block of an input.
  function held(target: Target): boolean {
    if (!store.hasBoard()) return false;
    if ("board" in target) return true;
    const board = store.board();
    const plugins = parts.core().plugins.appPlugins();
    const objects: readonly BoardObject[] =
      "selection" in target ? target.selection : ["input" in target ? { block: target.block } : target];
    return objects.every((object) => holdsObject(board, object, plugins));
  }

  // The mount() that core hands a place: it renders the advanced action in
  // the element once the work in which the place called it is done.
  // The cleanup that it returns unmounts the advanced action once the work in
  // which the place called the cleanup is done.
  // The latest mount() ends those before it.
  // So if the place calls mount() twice in the same work, core renders the
  // advanced action only for the second call.
  // If an earlier mount() has rendered the advanced action, core unmounts it
  // as it comes to render the latest, even if the place has ended the latest
  // by then.
  // Core checks the target only for whether the board still holds it.
  // It does not check again whether a menu offers the board action, which
  // trigger() and the menu checked as they opened the advanced action.
  // If the batch no longer fits the board when the user applies it, the
  // command registry or the store refuses it, as for a board that changes
  // after the render.
  function mountIn(shown: Shown, el: unknown): () => void {
    if (!isElement(el)) {
      throw new TypeError("The `el` of mount() is the element in which core renders the advanced action.");
    }
    const mounting = {};
    shown.latest = mounting;
    let unmount: (() => void) | undefined;
    let stopped = false;
    queueMicrotask(() => {
      if (shown.closed || shown.latest !== mounting) return;
      const before = shown.unmount;
      shown.unmount = undefined;
      before?.();
      if (stopped) return;
      if (!held(shown.target)) {
        end(shown);
        return;
      }
      const { picked, filter } = shown.opening;
      const given = { ...(picked === undefined ? {} : { picked }), ...(filter === undefined ? {} : { filter }) };
      unmount = render(
        el,
        shown.action,
        shown.target,
        given,
        (calls, notifier) => finishShown(shown, calls, notifier),
        () => {
          end(shown);
        },
      );
      shown.unmount = unmount;
    });
    return () => {
      stopped = true;
      queueMicrotask(() => {
        if (unmount === undefined) return;
        if (shown.unmount === unmount) shown.unmount = undefined;
        unmount();
      });
    };
  }

  // A done() of an advanced action that a place shows: it runs the batch, if
  // any, with the caller's `extend` and notifier, and then ends the advanced
  // action.
  async function finishShown(shown: Shown, calls: readonly CommandCall[] | undefined, notifier: Notifier | undefined): Promise<void> {
    if (calls !== undefined && calls.length > 0) {
      const { opening } = shown;
      await parts.run(calls, {
        ...(opening.call === undefined ? {} : { call: opening.call }),
        extend: opening.extend,
        notifier: notifier ?? opening.notifier,
      });
    }
    end(shown);
  }

  // Ends the advanced action that the place shows, as done() does: core
  // closes it, and then tells the place.
  function end(shown: Shown): void {
    if (shown.closed) return;
    close(shown);
    attempt(shown.ended);
  }

  // Ends the advanced action that the place shows, without telling the place,
  // which closed, shows another or ended with the board.
  function close(shown: Shown): void {
    if (shown.closed) return;
    shown.closed = true;
    const { unmount } = shown;
    shown.unmount = undefined;
    unmount?.();
    shown.settle();
    if (places.get(shown.key) === shown) places.delete(shown.key);
  }

  // Hands the place what it shows the advanced action with, and returns what
  // the place returned. A place that throws is a fault of its package, which
  // core logs, and core's dialog shows the advanced action in its place.
  function showIn(shown: Shown, args: PlaceArgs): () => void {
    const { action, place } = shown;
    const at = { el: shown.opening.el, id: interned(action.package, action.id), ...(parts.signal === undefined ? {} : { signal: parts.signal }) };
    if (place === DIALOG) return parts.dialog(args, at);
    let returned: unknown;
    try {
      returned = place(args);
    } catch (error) {
      log.error(
        new Error(`The place that was to show the advanced action of the board action "${idText(action)}" failed, so core's dialog shows it: ${errorMessage(error)}`, {
          cause: error,
        }),
      );
      if (places.get(shown.key) === shown) places.delete(shown.key);
      shown.place = DIALOG;
      shown.key = DIALOG;
      replace(shown);
      return parts.dialog(args, at);
    }
    if (typeof returned === "function") return returned as () => void;
    log.error(`The place that shows the advanced action of the board action "${idText(action)}" returned no function, which core calls once done() ends it.`);
    return () => undefined;
  }

  // Makes the advanced action the one that its place shows, ending the one
  // that the place showed before. Core's dialog closes for the one before,
  // since core shows each in a dialog of its own.
  function replace(shown: Shown): void {
    const before = places.get(shown.key);
    if (before !== undefined) {
      if (before.place === DIALOG) attempt(before.ended);
      close(before);
    }
    places.set(shown.key, shown);
  }

  return {
    open(action, target, opening) {
      if (parts.signal?.aborted === true || action.advanced === undefined) return Promise.resolve();
      return new Promise<void>((resolve) => {
        const caller = opening.place;
        const frontend = caller === undefined ? parts.frontend() : undefined;
        const place: Place | typeof DIALOG = caller?.show ?? frontend ?? DIALOG;
        const key: unknown = caller !== undefined ? caller.key : frontend !== undefined ? FRONTEND : DIALOG;
        const shown: Shown = {
          action,
          target,
          opening,
          place,
          key,
          unmount: undefined,
          latest: undefined,
          closed: false,
          ended: () => undefined,
          settle: resolve,
        };
        replace(shown);
        const args: PlaceArgs = Object.freeze({
          title: action.label,
          target,
          mount: (el: HTMLElement) => mountIn(shown, el),
          // The call close() ends the advanced action at once.
          // Core unmounts the advanced action once the work in which the
          // place called close() is done.
          // Core queues the unmount before the promise of open() resolves, so
          // that what waits for the promise finds the advanced action
          // unmounted.
          close: () => {
            const { unmount } = shown;
            shown.unmount = undefined;
            if (unmount !== undefined) queueMicrotask(unmount);
            close(shown);
          },
        });
        shown.ended = showIn(shown, args);
      });
    },
    mount(el, action, target, picked) {
      // As trigger() does, core renders nothing unless the board holds every
      // board object that the target names, and a menu of the target offers
      // the board action.
      if (parts.signal?.aborted === true || !held(target) || !parts.applies(action, target)) return () => undefined;
      const given = picked === undefined ? {} : { picked };
      let stopped = false;
      let current: (() => void) | undefined;
      const stop = (): void => {
        stopped = true;
        current?.();
        current = undefined;
      };
      const again = (): void => {
        current?.();
        current = undefined;
        if (stopped || parts.signal?.aborted === true) return;
        if (!held(target)) {
          stop();
          return;
        }
        current = render(el, action, target, given, finish, stop);
      };
      const finish: Finish = async (calls, notifier) => {
        if (calls !== undefined && calls.length > 0) {
          await parts.run(calls, notifier === undefined ? {} : { notifier });
        }
        again();
      };
      // Core renders and unmounts the advanced action as it mounts and
      // unmounts a module for a frontend (deferMount(), ../mount/shared.ts).
      // Once the plugin has called the cleanup, a done() whose batch is still
      // running does not render the advanced action again, even before core
      // unmounts it.
      const ended = deferMount(() => {
        again();
        return stop;
      });
      return () => {
        stopped = true;
        ended();
      };
    },
  };
}

// Shows the advanced action in core's dialog, in an element of its own at the
// end of the page's body, until the function that it returns runs or the
// signal aborts. The dialog draws with blockr.ui's components, so core loads
// its code, and with it those components, as it first shows the dialog or
// another of core's forms (./dialog.tsx), rather than as the page starts.
// Where the code fails to load, core logs why and the dialog closes at once,
// as it closes when the user closes it.
// As it closes, it tells core through close(), and the keyboard's focus
// returns to the element that the user triggered from.
export const showDialog: ShowDialog = (args, at) => {
  const doc = at.el.ownerDocument;
  const host = doc.createElement("div");
  doc.body.append(host);
  let open = true;
  // What unmounts the dialog, once its code has loaded and drawn it.
  let unmount: (() => void) | undefined;
  const offAbort = at.signal === undefined ? () => undefined : onAbort(at.signal, hide);

  function hide(): void {
    if (!open) return;
    open = false;
    offAbort();
    if (unmount !== undefined) attempt(unmount);
    host.remove();
    args.close();
    // The focus goes back to the element that the user triggered from where
    // it is nowhere, and stays where code of the page moved it.
    const active = doc.activeElement;
    if ((active === null || active === doc.body) && at.el.isConnected) at.el.focus({ preventScroll: true });
  }

  import("./dialog.tsx").then(
    ({ drawDialog }) => {
      if (open) unmount = drawDialog(host, args, hide);
    },
    (error: unknown) => {
      log.error(new Error(`Core's dialog failed to load, so it does not show the advanced action of the board action "${idText(at.id)}": ${errorMessage(error)}`, { cause: error }));
      hide();
    },
  );
  return () => {
    hide();
  };
};

function isThenable(value: unknown): value is PromiseLike<unknown> {
  return (typeof value === "object" || typeof value === "function") && value !== null && typeof (value as { then?: unknown }).then === "function";
}
