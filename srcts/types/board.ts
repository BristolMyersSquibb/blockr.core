// The board the client holds: plain data, which serializes as it is and names
// each block's class by registry id and each plugin's class by the class's id,
// so that no object in it carries an R class.
// Its types are read-only, so that nothing changes a board in place:
// the store makes a new board for every change, sharing what did not change,
// as copy-on-modify did in R.

import type { Json } from "./json.ts";

/** A block's id, unique among the blocks of the board, as "calm_heron". */
export type BlockId = string;
/** A link's id, unique among the links of the board. */
export type LinkId = string;
/** A stack's id, unique among the stacks of the board. */
export type StackId = string;

declare const interned: unique symbol;

/**
 * What a package defines, such as a block class, a plugin class, a renderer,
 * a module that it offers other packages, a command, a board action or a board
 * option, named by the package and by the id within that package, as
 * `{ package: "blockr.core", id: "head_block" }`.
 * The package is null only for what an app script defines: a block class, or
 * a renderer whose module the script serves.
 * Core makes one object for each pair, so two that name the same are the same
 * object, which ===, a Set and a Map compare as they compare strings.
 * A package gets that object from CoreApi's id().
 * The brand, which only core gives, keeps a record written by hand, which
 * would be another object, from passing for one.
 * Every function of core's takes an id as such an object, and gives one.
 * Only JSON holds an id as a plain record: a JSON board, as `JsonBlock` has
 * it, R's reply to `hello`, the args of a command and the state of a plugin.
 * What reads JSON makes an Id of each record, as the store does as a board
 * opens, and so does a package that reads a plugin's state.
 * Code that gets no `core` checks a record with isIdRecord(), and names an id
 * in a message with idText(), as core's messages do, both of
 * `@blockr/core/ids`.
 * The brand exists only for the type checker, so that one serializes as
 * `{ "package": "blockr.core", "id": "head_block" }`, and an Id is a Json,
 * which code may put where JSON goes, as in the args of a command.
 */
// Core makes the objects with interned() (../internal/ids.ts).
// An Id is a `type` rather than an `interface`, so that it is a Json as well.
// The tag `@hidden` of its brand keeps the brand out of the JSON Schema that a
// build makes from a type, so that no schema asks JSON for the brand, and out
// of the TypeScript reference.
export type Id<P extends string | null = string> = { // eslint-disable-line @typescript-eslint/consistent-type-definitions -- an interface would not be assignable to Json
  /** The package that defines it, or null for what an app script defines. */
  readonly package: P;
  /** Its id within the package, as "head_block". */
  readonly id: string;
  /** @hidden */
  readonly [interned]: true;
};

/**
 * A plugin class's id: the package that lists the class in R, with the module
 * whose default export the class is, and the class's id within the package,
 * as { package: "blockr.dag", id: "dag_plugin" }.
 * An app runs at most one plugin of each class, so the id of its class
 * identifies a plugin.
 */
export type PluginClassId = Id;

/**
 * A block class's id in the block registry: the package that defines the
 * class, or null for one that an app script defines, and the id that
 * `new_block_class()` takes, as { package: "blockr.core", id: "head_block" }.
 */
export type RegistryId = Id<string | null>;

/**
 * A renderer's id: the package of its module, or null for one whose module an
 * app script serves, and the name that `new_renderer()` takes, as
 * { package: "blockr.core", id: "table_output" }.
 */
export type RendererId = Id<string | null>;

/**
 * The id of a module that a package offers other packages' UIs, as core's
 * controls: the package and the module's id within it, as
 * { package: "blockr.core", id: "controls" }.
 */
export type ModuleId = Id;

/**
 * A command's id: the package that registered it and its id within the
 * package, as { package: "blockr.core", id: "remove_block" }.
 */
export type CommandId = Id;

/**
 * A board action's id: the package of the plugin class that lists it, or
 * blockr.core for core's own, and its id within the package, as
 * { package: "blockr.core", id: "rename_action" }.
 */
export type BoardActionId = Id;

/**
 * A board option's id: the package that lists the board option in R, with the
 * module that defines it, and the board option's id within the package, as
 * `{ package: "blockr.core", id: "n_rows" }`.
 * Two packages may each list a board option of one id, as two may each define
 * a block class of one id.
 */
export type OptionId = Id;

/**
 * A board has no class of its own. What a package adds to a board, such as the
 * dock's views, is the state of one of its plugins, under the package and the
 * id of the plugin's class in `plugins`, which core carries without reading
 * it.
 */
export interface Board {
  /**
   * The board's id, with which the name of a file that the client saves it to
   * starts.
   */
  readonly id: string;
  /** The board's name, as a frontend shows it. */
  readonly name: string;
  /** Its blocks, by their ids. */
  readonly blocks: Readonly<Record<BlockId, Block>>;
  /** Its links, by their ids. */
  readonly links: Readonly<Record<LinkId, Link>>;
  /** Its stacks, by their ids. */
  readonly stacks: Readonly<Record<StackId, Stack>>;
  /**
   * Each board option's value by the package that lists the board option and
   * then by the board option's id within it, as
   * `{ "blockr.core": { n_rows: 50 } }`.
   */
  readonly options: Readonly<Record<string, Readonly<Record<string, Json>>>>;
  /**
   * The state of each plugin whose class has `state`, by the package of the
   * plugin's class and then by the class's id within it, in the shape that the
   * class's schema gives, as { "blockr.dag": { dag_plugin: { positions: {} } } }.
   * The app says which plugins run, so the board holds nothing for a plugin
   * whose class keeps no state.
   */
  readonly plugins: Readonly<Record<string, Readonly<Record<string, Json>>>>;
}

/** A block, one instance of a block class, as the board holds it. */
export interface Block {
  /** Its class's registry id. */
  readonly registry_id: RegistryId;
  /**
   * Its block state: its values for the formals of its class's `expr`, as
   * `{ n: 6 }`.
   */
  readonly state: Readonly<Record<string, Json>>;
  /** Its name, as the user sees it, as "Head". */
  readonly name: string;
  /**
   * Its lock, which fixes its state where the board lock is on: true locks the
   * block, false leaves it open, and null follows the board lock, so that the
   * board lock locks the block. The store's locked() says which blocks a lock
   * fixes, so that no frontend reads null as open.
   */
  readonly locked: boolean | null;
}

/** A link, which feeds the result of one block into a data input of another. */
export interface Link {
  /** The block whose result it carries. */
  readonly from: BlockId;
  /** The block whose data input it feeds. */
  readonly to: BlockId;
  /**
   * The input of the target it feeds, empty for a positional link into a
   * variadic block.
   */
  readonly input: string;
}

/** A stack, which groups blocks of the board under a name. */
export interface Stack {
  /** Its name, as the user sees it. */
  readonly name: string;
  /** Its blocks, in its order. */
  readonly blocks: readonly BlockId[];
  /**
   * The colour that frontends draw the stack in, a hex colour of six digits
   * such as "#66c2a5", or null for none.
   * A frontend draws a stack without a colour in a default of its own.
   * @pattern ^#[0-9a-fA-F]{6}$
   */
  // The pattern is the store's HEX_COLOR, by which the store checks a stack,
  // and a test holds the two to each other.
  readonly color: string | null;
}

/**
 * A JSON board, the one format of a board outside the store: the board, the
 * version of the format, and the version of every package that the board's
 * block classes, plugin classes and board options come from, which names what
 * to install.
 * The client saves a board as one, and R writes the opening board that an app
 * script built as one, with every id.
 * The board records the version of each shape that a definition outside core
 * gives it, beside what it holds in that shape, and migrations key on those
 * versions, while the format versions core's own.
 */
export interface JsonBoard {
  /** The version of the format. */
  readonly format: number;
  /**
   * The version of each package that the board's block classes, plugin
   * classes and board options come from, by the package's name.
   */
  readonly packages: Readonly<Record<string, string>>;
  /**
   * The board, with each block, board option and plugin as a JSON board holds
   * it.
   */
  readonly board: Omit<Board, "blocks" | "options" | "plugins"> & {
    /** Its blocks, by their ids. */
    readonly blocks: Readonly<Record<BlockId, JsonBlock>>;
    /**
     * The value of each board option by the package that lists the board
     * option and then by the board option's id within it, as
     * `{ "blockr.core": { "n_rows": { value: 50, version: 1 } } }`.
     */
    readonly options: Readonly<Record<string, Readonly<Record<string, JsonOption>>>>;
    /**
     * The state of each plugin by the package of its class, then by the id of
     * its class within that package, as
     * `{ "blockr.dag": { "dag_plugin": { state: { positions: {} }, version: 1 } } }`.
     */
    readonly plugins: Readonly<Record<string, Readonly<Record<string, JsonPlugin>>>>;
  };
}

/**
 * A block as a JSON board holds it, with the version of its class's state,
 * which the class's entry in the block registry gives.
 */
export interface JsonBlock extends Omit<Block, "registry_id"> {
  /**
   * Its class's registry id, as a plain record, as
   * `{ package: "blockr.core", id: "head_block" }`.
   */
  readonly registry_id: {
    /**
     * The package of its class, or null for a class that an app script defines.
     */
    readonly package: string | null;
    /** The id of its class within the package. */
    readonly id: string;
  };
  /** The version of its class's state. */
  readonly version: number;
}

/**
 * A board option's value as a JSON board holds it, under the package and the
 * id of the board option, with the version of the value's shape, which the
 * board option's entry in its package's listing gives in R.
 */
export interface JsonOption {
  /** The board option's value. */
  readonly value: Json;
  /** The version of the value's shape. */
  readonly version: number;
}

/**
 * A plugin's state as a JSON board holds it, under the package and the id of
 * the plugin's class, with the version of the state's shape, which R's
 * `plugin_version()` gives for the class.
 */
export interface JsonPlugin {
  /** The plugin's state. */
  readonly state: Json;
  /** The version of the state's shape. */
  readonly version: number;
}
