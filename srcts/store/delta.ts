// Deltas, the one shape in which every change to the board travels,
// whoever makes it: core's objects, the board options and the board's
// name in the `add`, `mod` and `rm` shape of today's board updates in R,
// and the state of the board's plugins by patches at nested paths.

import type {
  Block,
  BlockId,
  Link,
  LinkId,
  OptionId,
  PluginClassId,
  Stack,
  StackId,
} from "../types/board.ts";
import type { Json } from "../types/json.ts";
import { internedRecord, isIdRecord } from "../util/index.ts";

// Who made a change: "user" unless its maker names another. A plugin names its
// own steps by the id of its class, as the dock names the delta that it
// applies as it starts, so that what reads a step finds the plugin among
// the app's plugins. Any other maker names itself by a string, as a peer would
// once a package syncs boards between people.
// The store compares origins with ===, as it compares the ids of plugins'
// classes.
// The store keeps the steps of every origin in one undo history, so that the
// user's Undo takes back the assistant's edits too.
// An undo given an origin takes back that origin's last step (./store.ts).
export type Origin = string | PluginClassId;

// Whether a value is an origin: a string, or the id of a plugin's class, which
// is how a call that takes an origin or its options in one place tells them
// apart.
export function isOrigin(x: unknown): x is Origin {
  return typeof x === "string" || isIdRecord(x);
}

// The origin given, where it names a plugin's class by a record of the package
// and the id that is not the id that core gives, as a caller in plain JS may
// give it, as core's id for the pair, so that === finds the plugin's steps.
export function originOf<T extends Origin | undefined>(given: T): T {
  return (typeof given === "object" && isIdRecord(given) ? internedRecord(given) : given) as T;
}

// Within each collection, `rm` applies before `add`,
// since a delta may reuse an id it drops, and `mod` applies last.
// The links that `before` moves move between the two, after `rm` and before
// `add`, so that the inverse of a delta, which applies in the same order,
// puts every link back in its place.
// The patches apply in their order, after core's parts.
export interface Delta {
  readonly blocks?: {
    readonly add?: Readonly<Record<BlockId, Block>>;
    readonly mod?: Readonly<Record<BlockId, BlockMod>>;
    readonly rm?: readonly BlockId[];
  };
  readonly links?: {
    readonly add?: Readonly<Record<LinkId, Link>>;
    readonly mod?: Readonly<Record<LinkId, Partial<Link>>>;
    readonly rm?: readonly LinkId[];
    // Where a link goes among the links, as a variadic target takes its
    // inputs in link order: before the link named, or last for null.
    // An added link goes there as the delta adds it.
    // A link that the board holds moves there, keeping its id and its ends,
    // in the order that `before` names the links.
    // A link that the delta removes leaves its place to the one named to go
    // before it.
    readonly before?: Readonly<Record<LinkId, LinkId | null>>;
  };
  readonly stacks?: {
    readonly add?: Readonly<Record<StackId, Stack>>;
    readonly mod?: Readonly<Record<StackId, Partial<Stack>>>;
    readonly rm?: readonly StackId[];
  };
  readonly options?: Values;
  readonly name?: string;
  readonly patches?: readonly Patch[];
  // False where undo never takes back what the delta changes. The command
  // registry sets it on each delta of a command with `undo: false`. The store
  // keeps no inverse of such a delta, as it keeps no board option values
  // (./store.ts).
  readonly undo?: false;
}

// Whether a step is given as several deltas rather than one. The store's
// apply() and a command's run() take either.
export function isDeltas(delta: Delta | readonly Delta[]): delta is readonly Delta[] {
  return Array.isArray(delta);
}

// The board option values that a delta sets, each by the board option's id
// and its value, as [{ id: core.id("blockr.core", "n_rows"), value: 50 }],
// and the board options whose values it removes, each by its id.
// A caller in plain JS may give an id as a record of the package and the id.
// Undo and redo leave them as they are (./commit.ts).
export interface Values {
  readonly set?: readonly OptionValue[];
  readonly unset?: readonly OptionId[];
}

// A board option's value that a delta sets.
export interface OptionValue {
  readonly id: OptionId;
  readonly value: Json;
}

export interface BlockMod {
  // The block's edit id that the change was built on, which a command leaves
  // out and the command registry fills in.
  readonly edit?: number;
  readonly state?: Readonly<Record<string, Json>>;
  // State args to remove, since an arg without a default starts unset and a
  // null would reach `expr` as NULL.
  readonly unset?: readonly string[];
  readonly name?: string;
  // The block's lock: true, false or null, which follows the board lock.
  readonly locked?: boolean | null;
}

// A change to the state of the board's plugins, in the shape of a JSON Patch
// operation (RFC 6902): its path is a JSON Pointer from the board's root, under
// "/plugins", whose second and third segments name the plugin by the package
// and the id of its class.
// A patch at or below the plugin's own path changes the plugin's state, as
// "/plugins/blockr.dag/dag_plugin/positions/a" moves a block in the DAG, and
// none adds or removes what the board holds for a plugin, since the app sets
// the plugins that run.
// A patch names the edit id of the plugin that it was built on,
// which a command leaves out and the command registry fills in.
export interface Patch {
  readonly op: "add" | "remove" | "replace";
  readonly path: string;
  // What an `add` or a `replace` puts at the path.
  readonly value?: Json;
  readonly edit?: number;
}
