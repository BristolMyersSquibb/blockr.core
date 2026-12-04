// The notifications of the open board, which CoreApi's `notifications` holds,
// as Notifications has it
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#notifications).
// Core makes one holder for each board that opens, with the board's store and
// before it imports the modules that R's reply names, so that a failure raised
// before the frontend draws still reaches it. It holds, in the order they came:
// - One notification for each condition of each block's status, which it
//   derives from the scheduler, ahead of any frontend, rather than copies. Its
//   id comes from the block, the severity, the source and the message, so that
//   the same condition in the block's next reply keeps its id, and two that
//   share all four are one. Its source is R.
// - One of core's for each block whose status holds `unsent`, why the
//   transport could not send the block's latest evaluation, with an id made
//   in the same way.
// - One for each condition of R's latest reply to each request that a module
//   or a plugin made, ok or error, in place of those of the request's reply
//   before, so that a request that fails again keeps its notifications, and
//   one that succeeds with no condition withdraws them. Its source names the
//   module that made the request.
// - Those that core raises, each with an id from what it holds, so that a
//   failure raised twice, as by two mounts of one module, is one notification,
//   which holds until each raise of it is withdrawn. Core raises each refusal
//   of what the user asked for anew instead, such as an edit that the store
//   refuses, and so each note of what the store's read() left out of a board:
//   it withdraws the notification that holds already, so that a frontend that
//   has shown it shows it again.
// - Those that the modules of packages raise, a plugin's through notify() and
//   one that core mounts through its host, each with an id of its own.
// A call whose caller passes a notifier gets the notifications of a reply to
// its request, of its refusal, or of what its read left out, in place of the
// holder, which then holds none of them and withdraws none that earlier calls
// raised
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#taking-a-calls-notifications).
// Each notification that a notifier gets is made as the holder would hold it,
// with the same id. The holder logs what a notifier throws at error, so that
// the call ends as it would have.
// It withdraws every notification that concerns a block, a link or a stack as
// that leaves the board, and those whose source names a module of the block
// as the block leaves, and every one as the board ends, as the next board
// opens, which it announces.
// It holds none that is raised about a block, a link or a stack that the board
// does not hold, since the work that raises one can outlive what it concerns,
// and logs each that it drops so at debug, naming who raised it and what it
// concerns. It logs at error one that a package's module raises about a board
// object that the board has never held, or that a plugin that the app does not
// run raises, since only a mistake in the module names such a board object or
// plugin.

import { announceTo, onAbort } from "../mount/index.ts";
import type { Condition } from "../protocol/index.ts";
import type { BlockStatus, Scheduler } from "../scheduler/index.ts";
import type { Store } from "../store/index.ts";
import type { BlockId, PluginClassId } from "../types/board.ts";
import type { BoardObject, CoreApi, EvaluatePhase, Notification, NotificationSource, Notifier, RRequest, SourceModule } from "../types/core-api.ts";
import { log } from "../log/index.ts";
import { addObject, asError, checkRaised, givenPluginClassId, hasObject, idText, internedRecord, jsonEqual, nestedValue, objectIds, sourceModule } from "../internal/index.ts";
import type { Notify, Raise, Replied } from "../internal/index.ts";

export interface Holder {
  // CoreApi's `notifications`.
  readonly api: CoreApi["notifications"];
  // Raises one of core's own notifications, and returns what withdraws it.
  readonly raise: Raise;
  // Raises one of core's own notifications of a refusal of what the user
  // asked for, such as an edit that the store refuses, or of what the store's
  // read() left out of a board. It holds until the board ends. Where the same
  // notification holds already, it withdraws that one first, so that a
  // frontend that has shown it shows it again. Otherwise the same refusal
  // would be one notification, which a frontend shows once.
  // Given the call's notifier, it hands the notifier the notification instead,
  // and leaves what holds as it is.
  readonly raiseAgain: (notification: Omit<Notification, "id">, notifier?: Notifier) => void;
  // Holds the notifications of the conditions of R's latest reply to a
  // request, in place of those of the request's reply before, or hands them
  // to the request's notifier.
  readonly replied: Replied;
  // Raises a notification that a package's module gives, from the board
  // object that the module belongs to, and returns what withdraws it.
  readonly notify: Notify;
  // Holds a notification for each condition of each block's status from now
  // on, as the scheduler announces each change of one.
  follow(scheduler: Pick<Scheduler, "status" | "subscribe">): void;
}

export interface HolderOptions {
  // Ends the holder as it aborts, as the next board opens.
  readonly signal?: AbortSignal;
  // The app's plugins, by the ids of their classes, as R's reply to `hello`
  // names them. A plugin that is none of them raises nothing.
  readonly plugins?: ReadonlyMap<PluginClassId, unknown>;
}

// The phases of a block's evaluation, which R's condition there names.
const EVALUATE_PHASES: Readonly<Record<EvaluatePhase, true>> = {
  expr: true,
  inputs: true,
  block_eval: true,
  result_summary: true,
};

const NONE: readonly Notification[] = Object.freeze([]);

const nothing = (): void => undefined;

export function createNotifications(
  store: Pick<Store, "board" | "hasBoard" | "options" | "subscribe">,
  options: HolderOptions = {},
): Holder {
  const { signal } = options;
  const plugins: ReadonlyMap<PluginClassId, unknown> = options.plugins ?? new Map();
  // Every notification that holds, by id, in the order they came.
  const held = new Map<string, Notification>();
  // The raises that hold each of core's notifications, by its id.
  const raised = new Map<string, Set<object>>();
  // What withdraws each notification that raiseAgain() raised, by its id.
  const again = new Map<string, () => void>();
  // The ids of the notifications of each block's status, by the block. The
  // block's next status replaces them.
  const statuses = new Map<BlockId, readonly string[]>();
  // The ids of the notifications of R's latest reply to each request, by the
  // request's key, with the board object that the request concerns. R's next
  // reply to the request replaces them.
  const requests = new Map<string, { readonly object: BoardObject; readonly ids: readonly string[] }>();
  // The blocks, links and stacks that have left the board. A notification
  // raised about one of them holds nothing, and so does one that a package's
  // module raises about a board object that the board has never held, which
  // core logs at error as well.
  const left = objectIds();
  const listeners = new Set<(all: readonly Notification[]) => void>();
  let all = NONE;
  let count = 0;
  let ended = false;
  const stops: (() => void)[] = [];

  function publish(): void {
    all = Object.freeze([...held.values()]);
    announceTo(listeners, all);
  }

  // Whether the board holds the block, the link or the stack. A board option
  // and a plugin stay for the opening, so every one counts.
  function present(object: BoardObject): boolean {
    if (!("block" in object || "link" in object || "stack" in object)) return true;
    if (!store.hasBoard()) return false;
    const board = store.board();
    if ("block" in object) return Object.hasOwn(board.blocks, object.block);
    if ("link" in object) return Object.hasOwn(board.links, object.link);
    return Object.hasOwn(board.stacks, object.stack);
  }

  // Whether the board object is one that a package's module may name: one
  // that the board holds, a board option that a loaded package defines or
  // that the board holds a value of, or one of the app's plugins.
  function known(object: BoardObject): boolean {
    if ("option" in object) {
      const option = internedRecord(object.option);
      return (
        store.options.registered().has(option) ||
        (store.hasBoard() && nestedValue(store.board().options, option) !== undefined)
      );
    }
    if ("plugin" in object) return plugins.has(internedRecord(object.plugin));
    return present(object);
  }

  const offStore = store.subscribe((change) => {
    if ("opened" in change) return;
    const { delta } = change;
    const removed: BoardObject[] = [
      ...(delta.blocks?.rm ?? []).map((block) => ({ block })),
      ...(delta.links?.rm ?? []).map((link) => ({ link })),
      ...(delta.stacks?.rm ?? []).map((stack) => ({ stack })),
    ];
    if (removed.length === 0) return;
    const gone = objectIds(removed);
    for (const object of removed) addObject(left, object);
    const goes = (object: BoardObject | undefined): boolean => object !== undefined && hasObject(gone, object);
    let moved = false;
    for (const [id, notification] of held) {
      if (!goes(notification.about) && !goes(notification.source.module?.object)) continue;
      held.delete(id);
      raised.delete(id);
      moved = true;
    }
    for (const block of gone.blocks) statuses.delete(block);
    for (const [what, holding] of requests) {
      if (goes(holding.object)) requests.delete(what);
    }
    if (moved) publish();
  });
  stops.push(offStore);

  function end(): void {
    if (ended) return;
    ended = true;
    for (const stop of stops) stop();
    const had = held.size > 0;
    held.clear();
    raised.clear();
    again.clear();
    statuses.clear();
    requests.clear();
    left.blocks.clear();
    left.links.clear();
    left.stacks.clear();
    if (had) publish();
    listeners.clear();
  }
  if (signal?.aborted === true) end();
  else if (signal !== undefined) onAbort(signal, end);

  // Holds `next` in place of the notifications whose ids `before` gives, and
  // says whether that changed what holds. Those that hold still keep their
  // place.
  function replace(before: readonly string[], next: ReadonlyMap<string, Notification>): boolean {
    let moved = false;
    for (const id of before) {
      if (!next.has(id) && held.delete(id)) moved = true;
    }
    for (const [id, notification] of next) {
      const had = held.get(id);
      if (had !== undefined && jsonEqual(had, notification)) continue;
      held.set(id, notification);
      moved = true;
    }
    return moved;
  }

  // Holds the notifications of the conditions of a block's status, and the
  // one of its `unsent`, in place of those it held, and says whether that
  // changed what holds.
  function fromStatus(block: BlockId, status: BlockStatus | undefined): boolean {
    const about = { block };
    const next = new Map<string, Notification>();
    const add = (given: Omit<Notification, "id" | "about">): void => {
      const id = JSON.stringify(["status", block, given.severity, given.source, given.message]);
      if (!next.has(id)) next.set(id, frozen(id, { ...given, about }));
    };
    if (status !== undefined && present(about)) {
      for (const condition of status.conditions) {
        add({ severity: condition.severity, message: condition.message, source: statusSource(condition) });
      }
      if (status.unsent !== null) {
        add({ severity: "error", message: status.unsent, source: { kind: "core", code: "evaluation_unsent" } });
      }
    }
    const moved = replace(statuses.get(block) ?? [], next);
    if (next.size === 0) statuses.delete(block);
    else statuses.set(block, [...next.keys()]);
    return moved;
  }

  const replied: Replied = (module, request, conditions, notifier) => {
    const about = module.object;
    const by = moduleCopy(module);
    // The notifications of the reply, one for two conditions that share the
    // severity, the source and the message.
    const next = new Map<string, Notification>();
    for (const condition of conditions) {
      const source: NotificationSource = { kind: "r", class: condition.class, request, module: by };
      const id = JSON.stringify(["request", condition.severity, source, condition.message]);
      if (!next.has(id)) next.set(id, frozen(id, { severity: condition.severity, message: condition.message, source, about }));
    }
    if (notifier !== undefined) {
      handTo(notifier, [...next.values()]);
      return;
    }
    if (ended) return;
    if (!present(about)) {
      if (next.size > 0) {
        log.debug(`Core drops the notifications of R's reply to ${requested(request, module)} about ${named(about)}, which the board does not hold.`);
      }
      next.clear();
    }
    const key = JSON.stringify([by, request]);
    const moved = replace(requests.get(key)?.ids ?? [], next);
    if (next.size === 0) requests.delete(key);
    else requests.set(key, { object: about, ids: [...next.keys()] });
    if (moved) publish();
  };

  const raise: Raise = (given) => {
    if (ended) return nothing;
    if (given.about !== undefined && !present(given.about)) {
      log.debug(`Core drops a notification that core raised about ${named(given.about)}, which the board does not hold.`);
      return nothing;
    }
    const id = raisedId(given);
    const token = {};
    const tokens = raised.get(id) ?? new Set<object>();
    tokens.add(token);
    raised.set(id, tokens);
    if (!held.has(id)) {
      held.set(id, frozen(id, given));
      publish();
    }
    return () => {
      const holding = raised.get(id);
      if (holding?.delete(token) !== true || holding.size > 0) return;
      raised.delete(id);
      if (held.delete(id)) publish();
    };
  };

  const raiseAgain = (given: Omit<Notification, "id">, notifier?: Notifier): void => {
    const id = raisedId(given);
    if (notifier !== undefined) {
      handTo(notifier, [frozen(id, given)]);
      return;
    }
    again.get(id)?.();
    const withdraw = raise(given);
    if (!ended) again.set(id, withdraw);
  };

  const notify: Notify = (module, notification) => {
    const given = checkRaised(notification);
    if (ended) return nothing;
    const about = given.about === undefined ? module.object : (given.about ?? undefined);
    if (about !== undefined && !known(about)) {
      if (hasObject(left, about)) {
        log.debug(`Core drops a notification that ${raiser(module.object)} raised about ${named(about)}, which has left the board.`);
      } else {
        log.error(`Core drops a notification that ${raiser(module.object)} raised about ${named(about)}, ${unknown(about)}.`);
      }
      return nothing;
    }
    const id = `module-${String(++count)}`;
    held.set(
      id,
      frozen(id, {
        severity: given.severity,
        message: given.message,
        source: { kind: "module", module, code: given.code },
        ...(about === undefined ? {} : { about }),
      }),
    );
    publish();
    let withdrawn = false;
    return () => {
      if (withdrawn) return;
      withdrawn = true;
      if (held.delete(id)) publish();
    };
  };

  return {
    api: {
      notify(named, notification) {
        const plugin = givenPluginClassId(named, "A plugin's notification");
        const given = checkRaised(notification);
        if (ended) return nothing;
        if (!plugins.has(plugin)) {
          log.error(`Core drops a notification that the plugin "${idText(plugin)}" raised, which the app does not run.`);
          return nothing;
        }
        return notify(sourceModule({ plugin }, plugin.package), given);
      },
      get: () => all,
      subscribe(fn) {
        const wrapped = (notifications: readonly Notification[]): void => {
          fn(notifications);
        };
        listeners.add(wrapped);
        return () => {
          listeners.delete(wrapped);
        };
      },
    },
    raise,
    raiseAgain,
    replied,
    notify,
    follow(scheduler) {
      if (ended) return;
      const heard = (blocks: readonly BlockId[]): void => {
        let moved = false;
        for (const block of blocks) {
          if (fromStatus(block, scheduler.status(block))) moved = true;
        }
        if (moved) publish();
      };
      stops.push(scheduler.subscribe(heard));
      if (store.hasBoard()) heard(Object.keys(store.board().blocks));
    },
  };
}

// Hands the notifier the notifications of a call, in place of holding them.
// What the notifier throws is logged at error, since it is a failure in the
// caller's code, and the call ends as it would have.
function handTo(notifier: Notifier, notifications: readonly Notification[]): void {
  try {
    notifier(Object.freeze(notifications));
  } catch (error) {
    log.error(asError(error));
  }
}

// The id of one of core's own notifications, from what it holds, so that the
// same failure raised twice is one notification.
function raisedId(given: Omit<Notification, "id">): string {
  return JSON.stringify([
    "raised",
    given.severity,
    given.message,
    sourceCopy(given.source),
    given.about === undefined ? null : objectCopy(given.about),
  ]);
}

// Who raised a condition of a block's status: R, in the phase of the block's
// evaluation that the condition names, if any.
function statusSource(condition: Condition): NotificationSource {
  const { phase } = condition;
  return {
    kind: "r",
    class: condition.class,
    request: { type: "evaluate", ...(isEvaluatePhase(phase) ? { phase } : {}) },
  };
}

function isEvaluatePhase(phase: string | undefined): phase is EvaluatePhase {
  return phase !== undefined && Object.hasOwn(EVALUATE_PHASES, phase);
}

// A board object, as a message names it.
function named(object: BoardObject): string {
  if ("block" in object) return `the block "${object.block}"`;
  if ("link" in object) return `the link "${object.link}"`;
  if ("stack" in object) return `the stack "${object.stack}"`;
  if ("option" in object) return `the board option "${idText(object.option)}"`;
  return `the plugin "${idText(object.plugin)}"`;
}

// What core asked of R, as a message names it, with the renderer, from the
// module that made the request, where the request is the renderer's own.
function requested(request: RRequest, module: SourceModule): string {
  if (request.type === "evaluate") return "an evaluation";
  if (request.type === "output") return "an output";
  const renderer = request.type === "renderer" ? module.renderer : undefined;
  return renderer === undefined ? `the request "${request.name}"` : `the request "${request.name}" of the renderer "${idText(renderer)}"`;
}

// Who raised a notification of a package's module, as a message names them.
function raiser(object: SourceModule["object"]): string {
  return "plugin" in object ? named(object) : `a module of ${named(object)}`;
}

// Why a board object is unknown, as a message gives it.
function unknown(object: BoardObject): string {
  if ("option" in object) return "which no loaded package defines";
  if ("plugin" in object) return "which the app does not run";
  return "which the board has never held";
}

// The notification with its id, made afresh of what it was given and frozen
// through and through, so that nothing that gave it changes it.
function frozen(id: string, given: Omit<Notification, "id">): Notification {
  return deepFrozen({
    id,
    severity: given.severity,
    message: given.message,
    source: sourceCopy(given.source),
    ...(given.about === undefined ? {} : { about: objectCopy(given.about) }),
  });
}

function sourceCopy(source: NotificationSource): NotificationSource {
  switch (source.kind) {
    case "r":
      return {
        kind: "r",
        class: [...source.class],
        request: { ...source.request },
        ...(source.module === undefined ? {} : { module: moduleCopy(source.module) }),
      };
    case "core":
      return { kind: "core", code: source.code, ...(source.module === undefined ? {} : { module: moduleCopy(source.module) }) };
    case "module":
      return { kind: "module", module: moduleCopy(source.module), code: source.code };
  }
}

// A copy of the module with its members in one order, so that a
// notification's id does not depend on the order in which the code that
// raised the notification wrote them.
function moduleCopy(module: SourceModule): SourceModule {
  return sourceModule(moduleObjectCopy(module.object), module.package, module.renderer);
}

function objectCopy(object: BoardObject): BoardObject {
  if ("link" in object) return { link: object.link };
  if ("stack" in object) return { stack: object.stack };
  return moduleObjectCopy(object);
}

// A board option's board object holds its id, and a plugin's the id of the
// plugin's class, as core's table holds it, whatever record the module gave,
// so that === compares it with core's ids.
function moduleObjectCopy(object: SourceModule["object"]): SourceModule["object"] {
  if ("block" in object) return { block: object.block };
  if ("option" in object) return { option: internedRecord(object.option) };
  return { plugin: internedRecord(object.plugin) };
}

function deepFrozen<T>(value: T): T {
  if (typeof value === "object" && value !== null) {
    for (const member of Object.values(value)) deepFrozen(member);
    Object.freeze(value);
  }
  return value;
}
