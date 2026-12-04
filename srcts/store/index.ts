// The store, which holds a board and through which every change to it passes,
// with what the command registry, saving, the scheduler and `CoreApi` build on.
// The guide to the store, deltas and steps explains how the store applies,
// checks and undoes a step, and how it opens and saves a board
// (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html).

export { createStore } from "./store.ts";
export type { Change, Store, StoreOptions } from "./store.ts";
export { isDeltas, isOrigin, originOf } from "./delta.ts";
export type { BlockMod, Delta, OptionValue, Origin, Patch, Values } from "./delta.ts";
export { pathFromSegments, pluginClassFromPath, segmentsFromPath } from "./patch.ts";
export { inRole } from "./plugins.ts";
export type {
  Migration,
  Option,
  Options,
  PluginClass,
  Plugins,
  Storage,
  StorageControl,
} from "./registrations.ts";
export { HEX_COLOR, stateFailures } from "./check.ts";
export { FORMAT, isVersion, migratedOption } from "./open.ts";
export type { Dropped } from "./open.ts";
export { asRandId, isId, isRandId, mintId, RAND_IDS } from "./ids.ts";
export type { RandId } from "./ids.ts";
export { StoreError } from "./error.ts";
