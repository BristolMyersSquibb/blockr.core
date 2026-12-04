// What raises the notifications of the open board, as Notifications has it
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#notifications),
// which the code that core runs for the board calls (../core/notifications.ts):
// core's own notifications, where it fails at something that the user asked
// for or that the board needs, the conditions of R's replies to requests, and
// what the modules of packages raise.

import type { Condition } from "../protocol/index.ts";
import type { BlockId, Board, LinkId, OptionId, PluginClassId, RendererId, StackId } from "../types/board.ts";
import type { BoardObject, CoreCode, Notification, Notifier, Raised, RRequest, SourceModule } from "../types/core-api.ts";
import { internedRecord, isIdRecord, nestedValue } from "./ids.ts";
import { isObject } from "../util/index.ts";

// Raises a notification of the open board, and returns what withdraws it.
export type Raise = (notification: Omit<Notification, "id">) => () => void;

// Holds a notification for each condition of R's latest reply to a request
// that a package's module made, in place of those of the module's reply
// before to a request of the same name, so that a request that fails again
// keeps its notifications and one that succeeds with no condition withdraws
// them. They concern the board object that the module belongs to, for which
// the request was made. Given the request's notifier, it hands the notifier
// those notifications instead, and leaves what holds as it is.
export type Replied = (
  module: SourceModule,
  request: Extract<RRequest, { readonly name: string }>,
  conditions: readonly Condition[],
  notifier?: Notifier,
) => void;

// Tells the user why the store or the command registry refused an edit,
// through a notification of the code `board_edit_failed` about the board
// object given, or about the board where none is given, which core raises
// anew for each refusal. Given the edit's notifier, it hands the notifier that
// notification instead.
export type Refused = (error: unknown, about: BoardObject | undefined, notifier: Notifier | undefined) => void;

// Raises a notification that a package's module gives, from the module, and
// returns what withdraws the notification.
export type Notify = (module: SourceModule, notification: Raised) => () => void;

// Raise nothing, for code that runs outside an opening, as in a test.
export const raiseNothing: Raise = () => () => undefined;
export const repliedNothing: Replied = () => undefined;
export const notifyNothing: Notify = () => () => undefined;
export const refusedNothing: Refused = () => undefined;

// The notifier in a call's options, bound to them, or undefined where they
// give none. It throws a TypeError for a notifier that is no function, as a
// caller in plain JS may give, naming the call, as "the request "save" of the
// plugin "file_storage_plugin of blockr.core"".
export function givenNotifier(
  opts: { notifier?(notifications: readonly Notification[]): void } | null | undefined,
  call: string,
): Notifier | undefined {
  if (opts?.notifier === undefined) return undefined;
  if (typeof opts.notifier !== "function") throw new TypeError(`The \`notifier\` of ${call} is a function.`);
  return opts.notifier.bind(opts);
}

// A package's module, as a notification's source names it, from the board
// object whose module it is, its package and, where the module is a renderer,
// the renderer's id. A package of null or undefined, as of a block class
// defined outside a package, leaves the module without one.
export function sourceModule(
  object: SourceModule["object"],
  pkg: string | null | undefined,
  renderer?: RendererId,
): SourceModule {
  return {
    object,
    ...(renderer === undefined ? {} : { renderer }),
    ...(pkg === undefined || pkg === null ? {} : { package: pkg }),
  };
}

// What one of core's notifications concerns, none for the board, and the
// module whose code failed, where a module's code failed. A notification with
// a module concerns the module's board object unless `about` names another.
export interface Concerns {
  readonly about?: BoardObject;
  readonly module?: SourceModule;
}

// One of core's notifications, of `code`.
export function coreNotification(
  code: CoreCode,
  severity: "warning" | "error",
  message: string,
  concerns: Concerns = {},
): Omit<Notification, "id"> {
  const { module } = concerns;
  const about = concerns.about ?? module?.object;
  return {
    severity,
    message,
    source: { kind: "core", code, ...(module === undefined ? {} : { module }) },
    ...(about === undefined ? {} : { about }),
  };
}

const SEVERITIES: readonly unknown[] = ["message", "warning", "error"];

// What a board object can be.
const KINDS = ["block", "link", "stack", "option", "plugin"] as const;

// Whether the value names one board object, by its id: a non-empty string, or
// for a board option, its package and its id within the package, as
// { option: { package: "blockr.core", id: "n_rows" } }, and for a plugin, the
// package and the id of its class, as
// { plugin: { package: "blockr.dag", id: "dag_plugin" } }.
// One that names a board option or a plugin may hold a record of the package
// and the id that core's table does not, so a caller interns it before it
// keeps it (internedObject(), below).
export function isBoardObject(value: unknown): value is BoardObject {
  if (!isObject(value)) return false;
  const keys = Object.keys(value);
  const [kind] = keys;
  if (keys.length !== 1 || kind === undefined || !(KINDS as readonly string[]).includes(kind)) return false;
  const id = value[kind];
  if (kind === "plugin" || kind === "option") return isIdRecord(id);
  return typeof id === "string" && id !== "";
}

// The board object with the id of a board option or of a plugin's class as
// core's table holds it, so that === compares it with the ids that core holds,
// or the board object itself where it names neither or names one by such an
// id already.
export function internedObject<T extends BoardObject>(object: T): T {
  if ("plugin" in object) {
    const id = internedRecord(object.plugin);
    return id === object.plugin ? object : { ...object, plugin: id };
  }
  if ("option" in object) {
    const id = internedRecord(object.option);
    return id === object.option ? object : { ...object, option: id };
  }
  return object;
}

// Whether two board objects are the same: of one kind, with ids that ===
// finds equal. Two board objects that name one board option or one plugin are
// the same only if both name it by the id that core's table holds, as
// internedObject() gives them.
export function sameObject(a: BoardObject, b: BoardObject): boolean {
  if ("block" in a) return "block" in b && a.block === b.block;
  if ("link" in a) return "link" in b && a.link === b.link;
  if ("stack" in a) return "stack" in b && a.stack === b.stack;
  if ("option" in a) return "option" in b && a.option === b.option;
  return "plugin" in b && a.plugin === b.plugin;
}

// Board objects, by their ids, in a set for each kind. A block, a link and a
// stack may have the same id. A Set finds an id by ===, so it finds a board
// option or a plugin only by the id that core's table holds, as
// internedObject() gives it.
export interface ObjectIds {
  readonly blocks: Set<BlockId>;
  readonly links: Set<LinkId>;
  readonly stacks: Set<StackId>;
  readonly options: Set<OptionId>;
  readonly plugins: Set<PluginClassId>;
}

// The ids of the board objects given, in a set for each kind.
export function objectIds(objects: Iterable<BoardObject> = []): ObjectIds {
  const ids: ObjectIds = { blocks: new Set(), links: new Set(), stacks: new Set(), options: new Set(), plugins: new Set() };
  for (const object of objects) addObject(ids, object);
  return ids;
}

// Adds the board object's id to the set of its kind.
export function addObject(ids: ObjectIds, object: BoardObject): void {
  if ("block" in object) ids.blocks.add(object.block);
  else if ("link" in object) ids.links.add(object.link);
  else if ("stack" in object) ids.stacks.add(object.stack);
  else if ("option" in object) ids.options.add(object.option);
  else ids.plugins.add(object.plugin);
}

// Whether the set of the board object's kind holds its id.
export function hasObject(ids: ObjectIds, object: BoardObject): boolean {
  if ("block" in object) return ids.blocks.has(object.block);
  if ("link" in object) return ids.links.has(object.link);
  if ("stack" in object) return ids.stacks.has(object.stack);
  if ("option" in object) return ids.options.has(object.option);
  return ids.plugins.has(object.plugin);
}

// Whether the board holds the board object: a block, a link or a stack that
// it holds, a board option whose value it holds, and a plugin that the app
// runs, as the plugins given name each by the id of its class.
export function holdsObject(board: Board, object: BoardObject, plugins: ReadonlyMap<PluginClassId, unknown>): boolean {
  if ("block" in object) return Object.hasOwn(board.blocks, object.block);
  if ("link" in object) return Object.hasOwn(board.links, object.link);
  if ("stack" in object) return Object.hasOwn(board.stacks, object.stack);
  if ("option" in object) return nestedValue(board.options, internedRecord(object.option)) !== undefined;
  return plugins.has(internedRecord(object.plugin));
}

// A notification that a package's module gives, checked, since a module in
// plain JS may give members of the wrong kind, which the types refuse.
export function checkRaised(notification: Raised): Raised {
  const given: unknown = notification;
  if (!isObject(given)) {
    throw new TypeError(`A notification is an object, not ${JSON.stringify(given)}.`);
  }
  if (!SEVERITIES.includes(given.severity)) {
    throw new TypeError(
      `The severity of a notification is "message", "warning" or "error", not ${JSON.stringify(given.severity)}.`,
    );
  }
  if (typeof given.message !== "string") {
    throw new TypeError(`The message of a notification is a string, not ${JSON.stringify(given.message)}.`);
  }
  if (typeof given.code !== "string" || given.code === "") {
    throw new TypeError(
      `The code of a notification is a non-empty string, as "render_failed", not ${JSON.stringify(given.code)}.`,
    );
  }
  const { about } = given;
  if (about !== undefined && about !== null && !isBoardObject(about)) {
    throw new TypeError(
      `A notification concerns one board object, as { block: "a" }: a block, a link, a stack, a board option or a plugin, or null for the board, not ${JSON.stringify(about)}.`,
    );
  }
  return notification;
}
