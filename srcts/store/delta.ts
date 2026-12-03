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
import { internedRecord, isIdRecord } from "../internal/index.ts";

/**
 * Who made a change: "user" unless its maker names another. A plugin names its
 * own steps by the id of its class, as the dock names the delta that it
 * applies as it starts, so that what reads a step finds the plugin among
 * the app's plugins. Any other maker names itself by a string, as a peer would
 * once a package syncs boards between people.
 * The store compares origins with ===, as it compares the ids of plugins'
 * classes.
 * The store keeps the steps of every origin in one undo history, so that the
 * user's Undo takes back the assistant's edits too.
 * An undo given an origin takes back that origin's last step, as
 * `Store.undo()` has it.
 */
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

/**
 * A change to the board, the one shape in which every change to the board
 * travels, whoever makes it: core's objects, the board options and the board's
 * name in the `add`, `mod` and `rm` shape of today's board updates in R, and
 * the state of the board's plugins by patches at nested paths.
 * Within each collection, `rm` applies before `add`,
 * since a delta may reuse an id it drops, and `mod` applies last.
 * The links that `before` moves move between the two, after `rm` and before
 * `add`, so that the inverse of a delta, which applies in the same order,
 * puts every link back in its place.
 * The patches apply in their order, after core's parts.
 * The guide to the store, deltas and steps explains the parts of a delta, and
 * how the store expands, commits and checks it
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#deltas).
 */
export interface Delta {
  /** What it changes of the board's blocks. */
  readonly blocks?: {
    /** The blocks that it adds, by their ids. */
    readonly add?: Readonly<Record<BlockId, Block>>;
    /** What it changes of blocks that the board holds, by their ids. */
    readonly mod?: Readonly<Record<BlockId, BlockMod>>;
    /** The blocks that it removes, by their ids. */
    readonly rm?: readonly BlockId[];
  };
  /** What it changes of the board's links. */
  readonly links?: {
    /** The links that it adds, by their ids. */
    readonly add?: Readonly<Record<LinkId, Link>>;
    /**
     * The properties that it sets of links that the board holds, by their ids.
     */
    readonly mod?: Readonly<Record<LinkId, Partial<Link>>>;
    /** The links that it removes, by their ids. */
    readonly rm?: readonly LinkId[];
    /**
     * Where a link goes among the links, as a variadic target takes its
     * inputs in link order: before the link named, or last for null.
     * An added link goes there as the delta adds it.
     * A link that the board holds moves there, keeping its id and its ends,
     * in the order that `before` names the links.
     * A link that the delta removes leaves its place to the one named to go
     * before it.
     */
    readonly before?: Readonly<Record<LinkId, LinkId | null>>;
  };
  /** What it changes of the board's stacks. */
  readonly stacks?: {
    /** The stacks that it adds, by their ids. */
    readonly add?: Readonly<Record<StackId, Stack>>;
    /**
     * The properties that it sets of stacks that the board holds, by their ids.
     */
    readonly mod?: Readonly<Record<StackId, Partial<Stack>>>;
    /** The stacks that it removes, by their ids. */
    readonly rm?: readonly StackId[];
  };
  /**
   * The values of board options that it sets and removes, by the board options'
   * ids.
   */
  readonly options?: Values;
  /** The board's new name. */
  readonly name?: string;
  /**
   * What it changes of the state of the board's plugins, in the order that they
   * apply.
   */
  readonly patches?: readonly Patch[];
  /**
   * False where undo never takes back what the delta changes. The command
   * registry sets it on each delta of a command with `undo: false`. The store
   * keeps no inverse of such a delta, as it keeps no board option values.
   */
  readonly undo?: false;
}

// Whether a step is given as several deltas rather than one. The store's
// apply() and a command's run() take either.
export function isDeltas(delta: Delta | readonly Delta[]): delta is readonly Delta[] {
  return Array.isArray(delta);
}

/**
 * The board option values that a delta sets, each by the board option's id
 * and its value, as `[{ id: core.id("blockr.core", "n_rows"), value: 50 }]`,
 * and the board options whose values it removes, each by its id.
 * A caller in plain JS may give an id as a record of the package and the id.
 * Undo and redo leave them as they are.
 */
export interface Values {
  /** The values that it sets, each with the board option's id. */
  readonly set?: readonly OptionValue[];
  /** The ids of the board options whose values it removes. */
  readonly unset?: readonly OptionId[];
}

/** A board option's value that a delta sets. */
export interface OptionValue {
  /** The board option's id. */
  readonly id: OptionId;
  /** The value. */
  readonly value: Json;
}

/** What a delta changes of a block that the board holds. */
export interface BlockMod {
  /**
   * The block's edit id that the change was built on, which a command leaves
   * out and the command registry fills in.
   */
  readonly edit?: number;
  /** The state args that it sets, by name, while the block keeps its others. */
  readonly state?: Readonly<Record<string, Json>>;
  /**
   * State args to remove, since an arg without a default starts unset and a
   * null would reach `expr` as NULL.
   */
  readonly unset?: readonly string[];
  /** The block's new name. */
  readonly name?: string;
  /** The block's lock: true, false or null, which follows the board lock. */
  readonly locked?: boolean | null;
}

/**
 * A change to the state of the board's plugins, in the shape of a JSON Patch
 * operation (RFC 6902): its path is a JSON Pointer from the board's root, under
 * "/plugins", whose second and third segments name the plugin by the package
 * and the id of its class.
 * A patch at or below the plugin's own path changes the plugin's state, as
 * "/plugins/blockr.dag/dag_plugin/positions/a" moves a block in the DAG, and
 * none adds or removes what the board holds for a plugin, since the app sets
 * the plugins that run.
 */
export interface Patch {
  /** Whether it adds, removes or replaces the value at the path. */
  readonly op: "add" | "remove" | "replace";
  /** The JSON Pointer of the value that it changes, from the board's root. */
  readonly path: string;
  /** What an `add` or a `replace` puts at the path. */
  readonly value?: Json;
  /**
   * The plugin's edit id that the patch was built on, which a command leaves
   * out and the command registry fills in.
   */
  readonly edit?: number;
}
