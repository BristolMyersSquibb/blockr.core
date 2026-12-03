// Applying a delta to a board: the new board, which shares with the old one
// whatever the delta did not change, and the inverse that undo applies, taken
// from the board the delta replaces, so that no package writes undo code.
// Setting what a value holds already changes nothing, so the inverse holds
// only what the delta changed.
// It holds no board option values, since undo leaves them as they are:
// a board option never changes what the board computes
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.13#which-board-options-a-board-holds).
// A delta that changes nothing has an empty inverse and sets or removes no
// board option value, and the store applies it as no step.

import type {
  Block,
  BlockId,
  Board,
  Link,
  LinkId,
  OptionId,
  PluginClassId,
  Stack,
  StackId,
} from "../types/board.ts";
import type { Json } from "../types/json.ts";
import { idText, interned, internedRecord, isIdRecord, isObject, isPackageName, jsonEqual, own, without } from "../internal/index.ts";
import type { BlockMod, Delta, Patch, Values } from "./delta.ts";
import { applyPatch, malformed, segmentsFromPath } from "./patch.ts";

// Where each entry that an inverse adds back goes, before the entry named or
// last, by collection: "blocks", "links" or "stacks".
// Under "patches", where each member of an object that an inverse's patch adds
// back goes, by the patch's path.
export type Places = Readonly<
  Record<string, Readonly<Record<string, string | null>>>
>;

export interface Inverse {
  readonly delta: Delta;
  readonly places: Places;
}

// What a delta changed, for the checks that look at that alone, and for the
// edit ids of what it touched.
export interface Changed {
  // Added or changed, by id.
  readonly blocks: ReadonlySet<BlockId>;
  readonly links: ReadonlySet<LinkId>;
  readonly stacks: ReadonlySet<StackId>;
  // Set or removed, by id, which the inverse leaves out.
  readonly options: ReadonlySet<OptionId>;
  // The plugins whose state a patch changed, by the ids of their classes.
  readonly plugins: ReadonlySet<PluginClassId>;
  // What has an edit id that the delta added, changed or removed, as target()
  // names it.
  readonly targets: ReadonlySet<TargetKey>;
}

export interface Committed {
  readonly board: Board;
  readonly inverse: Inverse;
  readonly changed: Changed;
}

// What has an edit id: a block, or a plugin by the id of its class.
export type Target = { readonly block: BlockId } | { readonly plugin: PluginClassId };

// What has an edit id as the store's edit ids key it: a block by its id, and a
// plugin by the id of its class, as core's table holds it, which is an object
// and so never equals a block's id.
export type TargetKey = BlockId | PluginClassId;

export function target(of: Target): TargetKey {
  return "block" in of ? of.block : interned(of.plugin.package, of.plugin.id);
}

export function commit(
  board: Board,
  delta: Delta,
  places: Places = {},
): Committed | { readonly failures: readonly string[] } {
  const failures: string[] = [];
  const targets = new Set<TargetKey>();

  const blocks = collection<Block, BlockMod>(
    (id) => `block "${id}"`,
    board.blocks,
    internedBlocks(delta.blocks),
    (old, mod, id) => modifyBlock(old, mod, id, failures),
    places.blocks,
    undefined,
    failures,
  );
  for (const id of blocks.touched) targets.add(target({ block: id }));

  const links = collection<Link, Partial<Link>>(
    (id) => `link "${id}"`,
    board.links,
    delta.links,
    modifyFields,
    places.links,
    delta.links?.before,
    failures,
  );

  const stacks = collection<Stack, Partial<Stack>>(
    (id) => `stack "${id}"`,
    board.stacks,
    delta.stacks,
    modifyFields,
    places.stacks,
    undefined,
    failures,
  );

  const options = optionValues(board.options, delta.options, failures);

  let next: Board = {
    ...board,
    name: delta.name ?? board.name,
    blocks: blocks.next,
    links: links.next,
    stacks: stacks.next,
    options: options.next,
  };

  const patched = patch(next, delta.patches ?? [], places.patches ?? {}, failures);
  for (const plugin of patched.plugins) targets.add(target({ plugin }));
  next = patched.board;

  if (failures.length > 0) return { failures };

  const inverse: Delta = {
    ...(empty(blocks.inverse) ? {} : { blocks: blocks.inverse }),
    ...(empty(links.inverse) ? {} : { links: links.inverse }),
    ...(empty(stacks.inverse) ? {} : { stacks: stacks.inverse }),
    ...(delta.name === undefined || delta.name === board.name ? {} : { name: board.name }),
    ...(patched.inverse.length === 0 ? {} : { patches: patched.inverse }),
  };

  return {
    board: next,
    inverse: {
      delta: inverse,
      places: {
        blocks: blocks.places,
        links: links.places,
        stacks: stacks.places,
        patches: patched.places,
      },
    },
    changed: {
      blocks: new Set(blocks.changed),
      links: new Set(links.changed),
      stacks: new Set(stacks.changed),
      options: options.changed,
      plugins: patched.plugins,
      targets,
    },
  };
}

// The board after the patches, applied in their order,
// with the patches that take them back, in the order that does,
// and the plugins they changed.
// An `add` of a member that `placed` gives a place for goes in that place, and
// each member that a patch removes leaves its place for the patch that adds
// it back.
// A patch changes the state of the board's plugins, never one of core's
// objects, and never adds or removes what the board holds for a plugin, since
// the app sets the plugins that run.
function patch(
  board: Board,
  patches: readonly Patch[],
  placed: Readonly<Record<string, string | null>>,
  failures: string[],
): {
  board: Board;
  inverse: Patch[];
  places: Readonly<Record<string, string | null>>;
  plugins: ReadonlySet<PluginClassId>;
} {
  let next: Readonly<Record<string, unknown>> = board as unknown as Readonly<Record<string, unknown>>;
  const inverse: Patch[] = [];
  const places: Record<string, string | null> = {};
  const plugins = new Set<PluginClassId>();

  for (const [i, given] of patches.entries()) {
    const name = `The patch ${String(i + 1)}`;
    const problems = malformed(given);
    if (problems.length > 0) {
      failures.push(`${name} ${problems.join(", ")}.`);
      continue;
    }
    const segments = segmentsFromPath(given.path) ?? [];
    const misplaced = outside(segments, given.op);
    if (misplaced !== undefined) {
      failures.push(`${name}, ${given.op} at "${given.path}", ${misplaced}.`);
      continue;
    }
    const place = given.op === "add" ? own(placed, given.path) : undefined;
    const applied = applyPatch(next, given, segments, place);
    if ("failure" in applied) {
      failures.push(`${name}, ${given.op} at "${given.path}", ${applied.failure}.`);
      continue;
    }
    next = applied.next;
    if (applied.inverse === undefined) continue;
    inverse.unshift(applied.inverse);
    if (applied.place !== undefined) places[applied.inverse.path] = applied.place;
    plugins.add(interned(segments[1] ?? "", segments[2] ?? ""));
  }

  return { board: next as unknown as Board, inverse, places, plugins };
}

// The blocks of a delta, each block that it adds with its registry id as core's
// table holds it, so that the board holds no other object for a registry id,
// whoever built the delta: a command, an undo, or a package in plain JS.
// A block whose registry id holds no package and id stays as it is, for the
// checks to name (./check.ts).
function internedBlocks(part: Delta["blocks"]): Delta["blocks"] {
  if (part?.add === undefined) return part;
  const given = Object.entries(part.add);
  const entries = given.map(([id, block]): [string, Block] => {
    const held: unknown = block;
    if (!isObject(held) || !isIdRecord(held.registry_id, true)) return [id, block];
    const registryId = internedRecord(held.registry_id);
    return registryId === block.registry_id ? [id, block] : [id, { ...block, registry_id: registryId }];
  });
  const same = entries.every(([, block], i) => block === given[i]?.[1]);
  return same ? part : { ...part, add: Object.fromEntries(entries) };
}

// Why a patch at the path `segments` changes what no patch may, in a clause,
// or undefined where it changes a plugin's state, at or below
// `/plugins/{package}/{id}`, the package and the id of the plugin's class.
// No patch adds or removes what the board holds for a plugin, as an `add` or a
// `remove` at `/plugins/{package}/{id}` would, since the app sets the plugins
// that run, while a `replace` there replaces the plugin's state as a whole.
function outside(segments: readonly string[], op: Patch["op"]): string | undefined {
  const [boardProperty, pkg, cls] = segments;
  if (boardProperty !== "plugins") return `changes "${boardProperty ?? ""}", where a patch changes the state of the board's plugins alone`;
  if (pkg === undefined) return "changes the board's plugins as a whole, where a patch changes the state of one plugin";
  if (!isPackageName(pkg)) return "names a package by an empty name";
  if (cls === undefined) return `changes the plugins of ${pkg} as a whole, where a patch changes the state of one plugin`;
  if (cls === "") return `names a plugin of ${pkg} by an empty id`;
  if (segments.length === 3 && op !== "replace") {
    return `${op === "add" ? "adds" : "removes"} what the board holds for the plugin "${idText(interned(pkg, cls))}", where a patch changes a plugin's state alone, since the app sets the plugins that run`;
  }
  return undefined;
}

interface Part<T, M> {
  readonly add?: Readonly<Record<string, T>>;
  readonly mod?: Readonly<Record<string, M>>;
  readonly rm?: readonly string[];
}

interface Collection<T, M> {
  readonly next: Readonly<Record<string, T>>;
  // The inverse of the part, with the moves that put back the entries that
  // `before` moved.
  readonly inverse: Part<T, M> & { readonly before?: Readonly<Record<string, string | null>> };
  readonly places: Readonly<Record<string, string | null>>;
  // Added or changed.
  readonly changed: readonly string[];
  // Added, changed or removed.
  readonly touched: readonly string[];
}

// A collection's part of a delta, applied with `rm` first, then the moves of
// the entries that `before` names and the collection holds, then `add`, and
// `mod` last.
// An entry that `places` or `before` names a successor for goes before it,
// and one that `before` names null for goes last, as does every other entry
// added. Where `before` names an entry that the delta removes, the entry takes
// its place.
// Each move keeps the entry that followed the moved entry, or null where it
// was last. The inverse moves each entry back before that one, the last move
// first. The inverse applies in the same order as a delta: its moves come
// after it removes what the delta added, and before it adds back what the
// delta removed. So every entry gets back its place.
// A move to where the entry is, and a `mod` that changes nothing, as its empty
// inverse says, leave the entry as it is.
function collection<T, M extends object>(
  name: (id: string) => string,
  current: Readonly<Record<string, T>>,
  part: Part<T, M> | undefined,
  modify: (old: T, mod: M, id: string) => { value: T; inverse: M },
  places: Readonly<Record<string, string | null>> | undefined,
  before: Readonly<Record<string, string | null>> | undefined,
  failures: string[],
): Collection<T, M> {
  if (part === undefined) {
    return { next: current, inverse: {}, places: {}, changed: [], touched: [] };
  }

  const order = Object.keys(current);
  const removed = new Set<string>();
  for (const id of part.rm ?? []) {
    if (Object.hasOwn(current, id)) removed.add(id);
    else failures.push(`The board holds no ${name(id)} to remove.`);
  }

  const readd: Record<string, T> = {};
  const readdPlaces: Record<string, string | null> = {};
  for (const id of removed) {
    readd[id] = current[id] as T;
    const after = order.slice(order.indexOf(id) + 1);
    readdPlaces[id] = after.find((other) => !removed.has(other)) ?? null;
  }

  const kept: [string, T][] = order
    .filter((id) => !removed.has(id))
    .map((id) => [id, current[id] as T]);

  // The entry that `before` puts an entry before: the one named, the one that
  // followed it where the delta removes it, or null for the last place.
  const keptSuccessor = (named: string | null): string | null =>
    named === null ? null : removed.has(named) ? (own(readdPlaces, named) ?? null) : named;

  const moves: [string, string | null][] = [];
  for (const [id, named] of Object.entries(before ?? {})) {
    if (Object.hasOwn(part.add ?? {}, id)) continue;
    const at = kept.findIndex(([other]) => other === id);
    const entry = kept[at];
    if (entry === undefined) {
      failures.push(`The board holds no ${name(id)} to move.`);
      continue;
    }
    const to = keptSuccessor(named);
    const was = kept[at + 1]?.[0] ?? null;
    if (to === was || to === id) continue;
    if (to !== null && !kept.some(([other]) => other === to)) {
      failures.push(`The board holds no ${name(to)} for ${name(id)} to go before.`);
      continue;
    }
    kept.splice(at, 1);
    if (to === null) kept.push(entry);
    else kept.splice(kept.findIndex(([other]) => other === to), 0, entry);
    moves.unshift([id, was]);
  }

  const added: string[] = [];
  for (const [id, value] of Object.entries(part.add ?? {})) {
    if (kept.some(([other]) => other === id)) {
      failures.push(`The board holds ${name(id)} already.`);
      continue;
    }
    const named = own(before ?? {}, id);
    const successor =
      named === undefined ? (own(places ?? {}, id) ?? null) : keptSuccessor(named);
    const at =
      successor === null ? -1 : kept.findIndex(([other]) => other === successor);
    if (at < 0 && successor !== null && named !== undefined) {
      failures.push(
        `The board holds no ${name(successor)} for ${name(id)} to go before.`,
      );
      continue;
    }
    if (at < 0) kept.push([id, value]);
    else kept.splice(at, 0, [id, value]);
    added.push(id);
  }

  const remod: Record<string, M> = {};
  const modded: string[] = [];
  for (const [id, mod] of Object.entries(part.mod ?? {})) {
    const at = kept.findIndex(([other]) => other === id);
    const entry = kept[at];
    if (entry === undefined) {
      failures.push(`The board holds no ${name(id)} to change.`);
      continue;
    }
    const { value, inverse } = modify(entry[1], mod, id);
    if (Object.keys(inverse).length === 0) continue;
    kept[at] = [id, value];
    if (!added.includes(id)) remod[id] = inverse;
    modded.push(id);
  }

  return {
    next: Object.fromEntries(kept),
    inverse: {
      ...(added.length === 0 ? {} : { rm: added }),
      ...(removed.size === 0 ? {} : { add: readd }),
      ...(Object.keys(remod).length === 0 ? {} : { mod: remod }),
      ...(moves.length === 0 ? {} : { before: Object.fromEntries(moves) }),
    },
    places: readdPlaces,
    changed: [...new Set([...added, ...modded])],
    touched: [...new Set([...removed, ...added, ...modded])],
  };
}

function empty(part: Part<unknown, unknown>): boolean {
  return Object.keys(part).length === 0;
}

// What setting and unsetting values by name changes in a record: the values
// that differ from those it holds, and the names it holds of those to unset,
// with what sets them back, the old values and the names that held none. The
// record stays the same object where nothing changes, and setting and unsetting
// one name fails.
interface Changes {
  readonly next: Readonly<Record<string, Json>>;
  readonly set: readonly string[];
  readonly unset: readonly string[];
  readonly restore: Readonly<Record<string, Json>>;
  readonly remove: readonly string[];
}

function changes(
  current: Readonly<Record<string, Json>>,
  set: Readonly<Record<string, Json>>,
  unset: readonly string[],
  both: (name: string) => string,
  failures: string[],
): Changes {
  const setting = Object.entries(set).filter(
    ([name, value]) => !jsonEqual(own(current, name), value),
  );
  const restore: Record<string, Json> = {};
  const remove: string[] = [];
  const removing: string[] = [];

  for (const name of unset) {
    if (Object.hasOwn(set, name)) failures.push(both(name));
    const was = own(current, name);
    if (was === undefined) continue;
    removing.push(name);
    restore[name] = was;
  }
  for (const [name] of setting) {
    const was = own(current, name);
    if (was === undefined) remove.push(name);
    else restore[name] = was;
  }

  return {
    next:
      setting.length === 0 && removing.length === 0
        ? current
        : { ...without(current, removing), ...Object.fromEntries(setting) },
    set: setting.map(([name]) => name),
    unset: removing,
    restore,
    remove,
  };
}

// A board option's id, and a value that a delta sets, as a failure shows them.
const ID_EXAMPLE = '{ package: "blockr.core", id: "n_rows" }';
const SET_EXAMPLE = `{ id: ${ID_EXAMPLE}, value: 50 }`;

// The entries of a list that a delta gives, or none where it gives something
// other than a list, which fails.
function listed(given: unknown, what: string, example: string, failures: string[]): readonly unknown[] {
  if (given === undefined) return [];
  if (Array.isArray(given)) return given as readonly unknown[];
  failures.push(`The change ${what} as ${JSON.stringify(given)}, where it gives a list of them, each as ${example}.`);
  return [];
}

// The board option values that a delta sets and removes, each by the board
// option's id, with the ids of the board options whose values it changes: each
// that it sets to another value, and each that it removes where the board
// holds one.
// The board keeps each package's values in a record of their own, which it
// drops once the last of them goes, and keeps the record of each package
// whose values the delta leaves as they are.
// A caller in plain JS may give an id as a record of the package and the id.
function optionValues(
  current: Board["options"],
  change: Values | undefined,
  failures: string[],
): {
  next: Board["options"];
  changed: ReadonlySet<OptionId>;
} {
  if (change === undefined) {
    return { next: current, changed: new Set() };
  }
  // The values that the delta sets and the ids of the board options whose
  // values it removes, by package and then by id, as the board holds them.
  const set = new Map<string, Map<string, Json>>();
  const removed = new Map<string, string[]>();
  for (const given of listed(change.set, "sets board option values", SET_EXAMPLE, failures)) {
    if (!isObject(given) || !isIdRecord(given.id) || given.value === undefined) {
      failures.push(
        `The change sets a board option value that it gives as ${JSON.stringify(given)}, where it gives the board option's id and the value, as ${SET_EXAMPLE}.`,
      );
      continue;
    }
    const values = set.get(given.id.package) ?? new Map<string, Json>();
    if (values.has(given.id.id)) {
      failures.push(`The change sets the board option "${idText(given.id)}" twice.`);
    }
    values.set(given.id.id, given.value as Json);
    set.set(given.id.package, values);
  }
  for (const given of listed(change.unset, "names the board options whose values it removes", ID_EXAMPLE, failures)) {
    if (!isIdRecord(given)) {
      failures.push(
        `The change removes the value of a board option that it names by ${JSON.stringify(given)}, where it names one by its id, as ${ID_EXAMPLE}.`,
      );
      continue;
    }
    const ids = removed.get(given.package) ?? [];
    ids.push(given.id);
    removed.set(given.package, ids);
  }
  if (failures.length > 0) return { next: current, changed: new Set() };

  const changed = new Set<OptionId>();
  // The values of each package that the delta changes, and the packages whose
  // values it all removes.
  const updated: Record<string, Readonly<Record<string, Json>>> = {};
  const emptied: string[] = [];
  for (const pkg of new Set([...set.keys(), ...removed.keys()])) {
    const result = changes(
      own(current, pkg) ?? {},
      Object.fromEntries(set.get(pkg) ?? []),
      removed.get(pkg) ?? [],
      (id) => `The change both sets and unsets the board option "${idText(interned(pkg, id))}".`,
      failures,
    );
    if (result.set.length === 0 && result.unset.length === 0) continue;
    for (const id of [...result.set, ...result.unset]) changed.add(interned(pkg, id));
    if (Object.keys(result.next).length === 0) emptied.push(pkg);
    else updated[pkg] = result.next;
  }

  if (changed.size === 0) return { next: current, changed };
  return { next: { ...without(current, emptied), ...updated }, changed };
}

function modifyBlock(
  old: Block,
  mod: BlockMod,
  id: BlockId,
  failures: string[],
): { value: Block; inverse: BlockMod } {
  const state = changes(
    old.state,
    mod.state ?? {},
    mod.unset ?? [],
    (arg) => `The change to block "${id}" both sets and unsets "${arg}".`,
    failures,
  );
  const name = mod.name === old.name ? undefined : mod.name;
  // A lock of null is a value, which follows the board lock.
  const locked = mod.locked === undefined || mod.locked === old.locked ? undefined : mod.locked;

  return {
    value: {
      ...old,
      state: state.next,
      name: name ?? old.name,
      locked: locked === undefined ? old.locked : locked,
    },
    inverse: {
      ...(Object.keys(state.restore).length === 0 ? {} : { state: state.restore }),
      ...(state.remove.length === 0 ? {} : { unset: state.remove }),
      ...(name === undefined ? {} : { name: old.name }),
      ...(locked === undefined ? {} : { locked: old.locked }),
    },
  };
}

// A link's or a stack's change, which sets the properties it names.
function modifyFields<T extends object>(
  old: T,
  mod: Partial<T>,
): { value: T; inverse: Partial<T> } {
  const inverse: Partial<T> = {};
  const changed: Partial<T> = {};
  for (const field of Object.keys(mod) as (keyof T)[]) {
    if (jsonEqual(old[field], mod[field])) continue;
    inverse[field] = old[field];
    changed[field] = mod[field];
  }
  return { value: { ...old, ...changed }, inverse };
}
