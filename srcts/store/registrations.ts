// What core registers with the store before it opens a board: the plugin
// classes of the app's plugins and the board options of the packages that the
// app uses, each from the module that its package lists in R, whose default
// export core registers under the id that R names.
// A plugin class is registered under its id, its package and its id within
// the package, as R names the class, and so is a board option.
// A plugin class or a board option registered twice under one id fails.
// The migrations of block classes' states come from the classes' UI modules,
// which core imports as a board that needs them opens (../core/migrations.ts).

import { computed, signal } from "@preact/signals-core";
import type { BoardAction, Role } from "../actions/index.ts";
import type { Command } from "../commands/index.ts";
import type {
  Block,
  Board,
  OptionId,
  PluginClassId,
  RegistryId,
} from "../types/board.ts";
import type { CoreApi, FrontendModule, PluginModule, Raised } from "../types/core-api.ts";
import type { OptionModule } from "../types/hosts.ts";
import type { Json, JsonSchema } from "../types/json.ts";
import { compile, idText, interned, isIdRecord, isObject } from "../internal/index.ts";
import type { Validate } from "../internal/index.ts";
import type { Delta, Patch } from "./delta.ts";

/**
 * A plugin class, which the package that ships it defines in JS, in a module
 * whose default export is the class without its id, and which core registers
 * under the class's id, as R names the class, so that the definition and R's
 * class meet at the id.
 * A class sets any mix of its members, or none of `ui`, `frontend` and
 * `storage`, as a plugin without a place on the screen does.
 * The store reads `state`, and core tells a frontend and a storage plugin by
 * `frontend` and `storage`, of which an app runs one and one at most, and
 * reads the rest.
 * R tells them by the plugin's class in R instead, which extends
 * `frontend_plugin` or `storage_plugin`, and its reply to `hello` says which
 * plugin R runs as each. Core opens no board where a class has `frontend` or
 * `storage` and R does not run its plugin as such, or the other way around.
 * An app runs at most one plugin of each class, so a plugin is named by the id
 * of its class.
 * What sits inside a plugin's state is the class's own design, and the store
 * applies patches to it without knowing that design.
 * A class names no board options: the class's method of R's
 * `plugin_options()` names those that its plugin reads, which R's reply to
 * `hello` carries in the plugin's entry.
 * The guide Plugins and the basic frontend shows what core does with each
 * member, and how core runs the app's plugins on each board that opens
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html).
 */
export interface PluginClass {
  /** As { package: "blockr.dag", id: "dag_plugin" }. */
  readonly id: PluginClassId;
  /**
   * What its plugin keeps in the board: the schema and the default of the
   * state, and the functions that the store calls to keep the state current,
   * which only a plugin with state needs.
   * The board holds nothing for the plugin of a class without it.
   * The guide to the store, deltas and steps shows when the store calls
   * `update` and `afterStep`, and what it does with what they return
   * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#applying-a-step).
   */
  readonly state?: {
    /**
     * The schema of the state, with descriptions and examples for a model,
     * against which the store checks the state after every change.
     */
    readonly schema: JsonSchema;
    /**
     * The state that the plugin starts with on a board that opens without it.
     */
    readonly default: Json;
    /**
     * The patches to the state of the class's plugin, which `plugin` names by
     * the class's id, that follow from a change, such as removing a removed
     * block's position from the DAG's positions.
     * The store calls it where the board holds the plugin's state before the
     * change, with every change it applies, and applies what it returns in
     * the same step.
     * It gets the delta, as expanded so far, and the board before the delta,
     * so that it sees what the delta removes.
     * It reads nothing else: it calls no R and reads nothing on screen, so
     * that every peer that applies a change computes the same patches.
     * It mints an id only into the step it is part of.
     */
    update?(delta: Delta, board: Board, plugin: PluginClassId): readonly Patch[];
    /**
     * The patches to the state of the class's plugin that follow from a step
     * as a whole, once its last delta is in. The DAG's class places a block
     * that a batch adds and then links by that link, which `update` has not
     * seen yet as it is given the block's delta.
     * The store calls it where the board holds the plugin's state, after
     * every step that changes the board, undos and redos included. It gets
     * the board that the step leaves and the board that the step started
     * from.
     * The store applies what it returns as one more delta of the step, which
     * it expands and checks as any other, so that the patches are undone,
     * saved and announced with the step.
     * It reads only the two boards, so that every peer computes the same
     * patches. Every class gets the same two boards, so none sees what
     * another class's afterStep returns.
     */
    afterStep?(board: Board, before: Board, plugin: PluginClassId): readonly Patch[];
    /**
     * Converts the plugin's state, as a JSON board holds it, from the version
     * of the class that the board records to the one that R's
     * `plugin_version()` gives, and returns it as the board then holds it, so
     * that what it leaves out is gone.
     * The store calls it as it opens a board whose recorded version of the
     * class is below R's, with that version.
     */
    migrate?(state: Json, version: number): Json;
  };
  /**
   * What every frontend places for the class's plugin, through CoreApi's
   * mountPlugin(), which core calls with the element that the frontend gives.
   */
  readonly ui?: PluginModule;
  /**
   * A frontend's: what draws the page, which core calls with the page's
   * element and what the frontend reads of the arguments of `serve()`.
   */
  readonly frontend?: FrontendModule;
  /**
   * A storage plugin's: the storage controls that every frontend draws, which
   * save boards and open them, and what names a board to open as the page
   * starts and learns whether that board opened.
   */
  readonly storage?: Storage;
  /**
   * The commands that change the state of the class's plugin, which core
   * registers as it registers the class. Where the command registry refuses
   * one of them, core refuses the whole class, and then opens no board.
   * The guide to the command registry follows how the registry runs them
   * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html).
   */
  readonly commands?: readonly Command<Json, unknown>[];
  /**
   * What users trigger from menus, buttons and gestures, which core registers
   * as it registers the class, and which menus offer after core's own, in the
   * order given. Core refuses the whole class where
   * one of them breaks a rule of board actions, and then opens no board.
   * The guide to board actions follows how core offers them in menus and runs
   * them
   * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html).
   */
  readonly boardActions?: readonly Omit<BoardAction, "package">[];
  /**
   * The edits that callers rely on, each of which one board action plays in
   * each app, which core registers as it registers the class.
   * Core refuses the whole class where one of them
   * breaks a rule of roles, as where another package gives a role of its id,
   * and then opens no board.
   */
  readonly roles?: readonly Role[];
  /**
   * What runs while the plugin runs on the open board, until the signal
   * aborts, which it does as the next board opens. Core calls it once the
   * frontend has drawn the board, with the id of the class, which names the
   * plugin. It may return a cleanup, which core runs as the signal aborts.
   * The guide Starting the page shows the steps that core takes before and
   * after the call, as the page starts and as each later board opens, and what
   * core does where the call throws
   * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html).
   */
  start?(args: { readonly core: CoreApi; readonly plugin: PluginClassId; readonly signal: AbortSignal }): (() => void) | undefined;
}

/**
 * What a storage plugin gives every frontend, as Storage has it
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#storage):
 * its storage controls, which each frontend draws with its own components, so
 * that they look like the rest of that frontend, whichever package gives the
 * plugin.
 * The controls save and open boards themselves. A control hands the text that
 * core.store.save() writes to where the plugin keeps boards, and opens the
 * text of a board with core.store.open().
 * A control such as New opens the board that R sent with core.store.open()
 * given no text, which needs no text of that board.
 * The controls leave out what a lock fixes, such as opening another board
 * under the load lock, since controls() reads core.lock.
 * The guide Storage shows which plugin is the app's storage plugin, how core's
 * basic frontend draws and runs the controls, and what core does as a control
 * saves or opens a board
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.html).
 */
export interface Storage {
  /**
   * The storage controls, in the order in which a frontend draws them. A
   * frontend calls it with its CoreApi and the id of the storage plugin's
   * class as it draws, and again whenever subscribe() calls back. The plugin
   * raises the failures of its controls under that id, through
   * core.notifications.notify(), since it alone knows its backend and when a
   * failure is over.
   */
  controls(args: { readonly core: CoreApi; readonly plugin: PluginClassId }): readonly StorageControl[];
  /**
   * Calls the listener whenever controls() would give something else, such as
   * another save status, until the cleanup that it returns runs.
   */
  subscribe?(listener: () => void): () => void;
  /**
   * The text of a board to open in place of the one that R sent, such as the
   * board that the page's URL names for the storage plugin of blockr.storage,
   * or undefined for R's.
   * Core calls it once, as the page starts, with CoreApi, the id of the
   * plugin's class and a signal that aborts as the page stops, and not under
   * the load lock, which fixes the app to the board that R sent.
   * No board is open yet, but `CoreApi.request()` sends the plugin's requests
   * to R, as the storage plugin of blockr.storage asks R which backend to use.
   * It refuses a request that reads blocks until the board opens.
   * Once a board has opened, core tells the plugin through afterLoad()
   * whether that board is the one that load() named.
   * The guide Starting the page shows the steps that core takes before and
   * after the call, and what core does where the call fails
   * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html).
   */
  load?(args: { readonly core: CoreApi; readonly plugin: PluginClassId; readonly signal: AbortSignal }): Promise<string | undefined>;
  /**
   * Learns whether the board that load() named opened, so that the plugin
   * holds that board as open only if it did, as the storage plugin of
   * blockr.storage holds the record that the page's URL names.
   * Core calls it once, as the page starts, if it called load(), with
   * CoreApi, the id of the plugin's class and `opened`.
   * It calls it once the store has opened a board, before the frontend draws
   * the board and before core calls the start of each plugin.
   * The argument `opened` is true if the board that opened is the one that
   * load() named.
   * It is false if load() named no board, rejected, or named a board that did
   * not open, since core then opens the board that R sent.
   * The board may still lack board options that the frontend and the plugins
   * require.
   * Core adds those before the frontend draws the board, and before it calls
   * the start of each plugin.
   * The guide Starting the page shows the steps that core takes before and
   * after the call, and what core does if the call throws
   * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html).
   */
  afterLoad?(args: { readonly core: CoreApi; readonly plugin: PluginClassId; readonly opened: boolean }): void;
}

/**
 * A storage control: a button, a menu or a status, which a frontend draws each
 * in its own look.
 * Its id names it within its list, the controls() or the items of a menu, and
 * a frontend may place a control of the top list by its id apart from the
 * rest.
 * The guide Storage shows how core's basic frontend draws each kind, and binds
 * the shortcut of each button
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.html).
 */
export type StorageControl =
  | {
      /** That the control is a button. */
      readonly kind: "button";
      /** Its id within its list. */
      readonly id: string;
      /** What the button says. */
      readonly label: string;
      /** What shows as the pointer rests on the button. */
      readonly tooltip?: string;
      /**
       * Written as a command's shortcut is, such as "Mod+S", which a frontend
       * binds, for a button inside a menu too.
       */
      readonly shortcut?: string;
      /** Whether the button runs nothing for now, false unless given. */
      readonly disabled?: boolean;
      /**
       * What the button does. The plugin tells the user why it failed,
       * through a notification of its own. A frontend logs a run() that
       * rejects, as a fault of the plugin.
       */
      run(): Promise<void>;
    }
  | {
      /** That the control is a menu. */
      readonly kind: "menu";
      /** Its id within its list. */
      readonly id: string;
      /** What the menu's button says. */
      readonly label: string;
      /** What opens from it: buttons, statuses and further menus. */
      readonly items: readonly StorageControl[];
    }
  | {
      /** That the control is a status. */
      readonly kind: "status";
      /** Its id within its list. */
      readonly id: string;
      /** Text that runs nothing, such as "Saved". */
      readonly text: string;
      /** What shows as the pointer rests on the status. */
      readonly tooltip?: string;
    };

/**
 * The plugin classes that packages define, by id, in the order registered.
 * The guide Plugins and the basic frontend lists what register() refuses, and
 * what the page shows where core refuses a class
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html).
 */
export interface Plugins {
  /**
   * Registers a plugin class, until the function that it returns runs.
   * It throws for a class whose id is registered already, and for a class
   * whose members are of the wrong kind, as a module written without types
   * may give them.
   */
  register(def: PluginClass): () => void;
  /** The plugin classes registered now, by their ids. */
  registered(): ReadonlyMap<PluginClassId, PluginClass>;
}

/**
 * A board option, whose value the board holds under its package and its id,
 * while the package that ships it defines the rest. Where something needs the
 * board option and the board lacks its value, core adds it to the board with
 * its `default`: a value, or what the function that is its default resolves
 * with.
 * A board option whose `scope` is "user" keeps its value with the user
 * instead: no file saves it, and the browser keeps the user's pick.
 * The guide to the UI modules of block classes and board options shows how
 * core's board options n_rows and dark_mode define these members
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html).
 */
export interface Option {
  /**
   * Its id, as `{ package: "blockr.core", id: "n_rows" }`, under whose package
   * and id the board holds its value.
   */
  readonly id: OptionId;
  /** What its UI's label says, as "Preview rows". */
  readonly label: string;
  /** The category under which a frontend lists it, as "Table options". */
  readonly category: string;
  /** The JSON Schema of its value, which core checks a value against. */
  readonly schema: JsonSchema;
  /**
   * A value, or a function that core calls with CoreApi where something needs
   * the board option and the board lacks its value, such as one that reads a
   * blockr option.
   */
  readonly default: Json | ((core: CoreApi) => Promise<Json>);
  /** Its UI module, which core mounts with an OptionHost. */
  readonly ui: OptionModule;
  /**
   * Where its value lasts: with the board, which saves it, as "board" or
   * where it is left out, or with the user, as "user", as Board options that
   * stay with the user has it
   * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.13#board-options-that-stay-with-the-user).
   * The board holds the value of such a board option while the page runs, as
   * it holds any other, and every reader reads it there, but no file saves
   * it. Core keeps the user's pick in the browser's local storage instead, as
   * anything but core's own default sets the value, with the version of the
   * value's shape, and puts it on each board that opens in that browser, in
   * place of the default.
   */
  readonly scope?: "board" | "user";
  /**
   * What a new value does on the page, such as switching the theme. Core
   * calls it as each board opens, with the board's value, and again as a delta
   * sets the value. Where the board lacks the value, core adds the board
   * option with its default first, or with the user's pick, for a board
   * option that keeps its value with the user.
   * Its `notify` raises a notification of the board option's, which concerns
   * the board option unless it names another board object, and holds until
   * the function that it returns runs or the next call returns.
   */
  onChange?(value: Json, core: CoreApi, notify: (notification: Raised) => () => void): void;
  /**
   * Converts the value, as a JSON board holds it, from the version of its
   * shape that the board records to the one that the board option's entry in
   * its package's listing gives in R, and returns it as the board then holds
   * it.
   * The store calls it as it opens a board whose recorded version of the value
   * is below R's, with that version, and core calls it so for a user's pick of
   * a board option that keeps its value with the user.
   */
  migrate?(value: Json, version: number): Json;
}

/** The board options packages define, by id, in the order registered. */
export interface Options {
  /**
   * Registers a board option, until the function that it returns runs.
   * It throws for a board option whose id is registered already, for one
   * whose default does not fit its schema, and for one whose members are of
   * the wrong kind, as a module written without types may give them.
   */
  register(option: Option): () => void;
  /** The board options registered now, by their ids, in the order registered. */
  registered(): ReadonlyMap<OptionId, Option>;
}

/**
 * A block class's migration, which converts a block's state, as a JSON board
 * holds it, from the version of the class's state that the block records to
 * the one that the class's entry in the block registry gives, which R's
 * `new_block_class()` takes.
 * The class's UI module exports it as `migrate`, and the store calls it as it
 * opens a board, for each block of the class whose version is below the
 * class's, with that version.
 * A migration converts what older versions of its class wrote into today's
 * shape, so that a board saved and opened again comes back as it was.
 * What a board reads where nothing set a value comes from
 * what packages register instead, a plugin class's default state
 * and a board option's `default`.
 */
export type Migration = (state: Block["state"], version: number) => Block["state"];

// A registration with the validator of its schema, or with undefined where it
// has no schema, as a plugin class without state has none.
export interface Checked<T, V extends Validate | undefined = Validate> {
  readonly def: T;
  readonly validate: V;
}

export interface Registrations {
  readonly plugins: Plugins;
  readonly options: Options;
  // A plugin class with the validator of its state's schema, or with
  // undefined where the class keeps no state.
  plugin(id: PluginClassId): Checked<PluginClass, Validate | undefined> | undefined;
  option(id: OptionId): Checked<Option> | undefined;
  migration(registryId: RegistryId): Migration | undefined;
}

// The functions that a plugin class gives in its state, each with the article
// that its name takes.
const STATE_FUNCTIONS = [["update", "an"], ["afterStep", "an"], ["migrate", "a"]] as const;

// The migrations of block classes' states, by registry id, which the store
// reads as it opens a board, and which core gives it from the classes' UI
// modules. There are none unless given.
export function createRegistrations(
  migration: (registryId: RegistryId) => Migration | undefined = () => undefined,
): Registrations {
  const classes = signal<ReadonlyMap<PluginClassId, Checked<PluginClass, Validate | undefined>>>(new Map());
  const options = signal<readonly Checked<Option>[]>([]);

  const optionIndex = computed(
    (): ReadonlyMap<OptionId, Checked<Option>> => new Map(options.value.map((option) => [option.def.id, option])),
  );
  const classDefs = computed(
    (): ReadonlyMap<PluginClassId, PluginClass> => new Map([...classes.value].map(([id, cls]) => [id, cls.def])),
  );
  const optionDefs = computed(
    (): ReadonlyMap<OptionId, Option> => new Map(options.value.map((option) => [option.def.id, option.def])),
  );

  function checkInitial(
    what: string,
    validate: Validate,
    initial: Json | undefined,
    field: string,
  ): void {
    if (initial === undefined) return;
    const failures = validate(initial);
    if (failures.length > 0) {
      throw new Error(`The ${field} of ${what} ${failures.join(" ")}`);
    }
  }

  function registerPlugin(def: PluginClass): () => void {
    const given = def as unknown as Readonly<Record<string, unknown>>;
    if (!isPluginClassId(given.id)) {
      throw new Error(
        `The plugin class id ${JSON.stringify(given.id)} is not named as R names a plugin class, as { package: "blockr.dag", id: "dag_plugin" }.`,
      );
    }
    // The id as core's table holds it, which a record of the same package and
    // id written by hand is not, so that the class is found under it.
    const id = interned(given.id.package, given.id.id);
    const named = `The plugin class "${idText(id)}"`;
    if (classes.value.has(id)) {
      throw new Error(`${named} is registered already.`);
    }
    // A package that writes its JS without types may give members of the
    // wrong kind, or give outside the state what the store calls only inside
    // it.
    for (const [member, article] of STATE_FUNCTIONS) {
      if (given[member] !== undefined) {
        throw new Error(`${named} gives ${article} ${member} outside its state.`);
      }
    }
    if (given.start !== undefined && typeof given.start !== "function") {
      throw new Error(`${named} has a start that is no function.`);
    }
    for (const member of ["ui", "frontend"]) {
      const drawn = given[member];
      if (drawn !== undefined && (!isObject(drawn) || typeof drawn.render !== "function")) {
        throw new Error(`${named} has a ${member} without a render() function.`);
      }
    }
    const frontend = given.frontend;
    if (isObject(frontend) && frontend.advanced !== undefined && typeof frontend.advanced !== "function") {
      throw new Error(`${named} has a frontend whose advanced is no function.`);
    }
    const storage = given.storage;
    if (storage !== undefined) {
      if (!isObject(storage) || typeof storage.controls !== "function") {
        throw new Error(`${named} has a storage without a controls() function.`);
      }
      if (storage.subscribe !== undefined && typeof storage.subscribe !== "function") {
        throw new Error(`${named} has a storage whose subscribe is no function.`);
      }
      if (storage.load !== undefined && typeof storage.load !== "function") {
        throw new Error(`${named} has a storage whose load is no function.`);
      }
      if (storage.afterLoad !== undefined && typeof storage.afterLoad !== "function") {
        throw new Error(`${named} has a storage whose afterLoad is no function.`);
      }
    }
    if (given.commands !== undefined && !Array.isArray(given.commands)) {
      throw new Error(`${named} gives commands that are no array.`);
    }
    const what = `the state of the plugin class "${idText(id)}"`;
    let validate: Validate | undefined;
    const state = given.state;
    if (state !== undefined) {
      if (!isObject(state) || !isObject(state.schema) || !Object.hasOwn(state, "default")) {
        throw new Error(`${named} gives a state without a schema and a default.`);
      }
      for (const [member] of STATE_FUNCTIONS) {
        if (state[member] !== undefined && typeof state[member] !== "function") {
          throw new Error(`${named} has a state whose ${member} is no function.`);
        }
      }
      validate = compile(what, state.schema as JsonSchema);
      checkInitial(what, validate, state.default as Json, "default");
    }

    const item: Checked<PluginClass, Validate | undefined> = { def: def.id === id ? def : { ...def, id }, validate };
    classes.value = new Map([...classes.value, [id, item]]);
    return () => {
      if (classes.value.get(id) !== item) return;
      const rest = new Map(classes.value);
      rest.delete(id);
      classes.value = rest;
    };
  }

  return {
    plugins: {
      register: registerPlugin,
      registered: () => classDefs.value,
    },
    options: {
      register(def) {
        const given: unknown = def.id;
        if (!isIdRecord(given)) {
          throw new Error(
            `The board option id ${JSON.stringify(given)} is not named as R names a board option, as { package: "blockr.core", id: "n_rows" }.`,
          );
        }
        // The id as core's table holds it, which a record of the same package
        // and id written by hand is not, so that the board option is found
        // under it.
        const id = interned(given.package, given.id);
        const named = `The board option "${idText(id)}"`;
        const what = `the board option "${idText(id)}"`;
        if (optionIndex.value.has(id)) {
          throw new Error(`${named} is registered already.`);
        }
        // A package that writes its JS without types may give no UI module,
        // or an onChange or a migrate that is no function.
        const ui: unknown = def.ui;
        if (!isObject(ui) || typeof ui.render !== "function") {
          throw new Error(`${named} has no UI module with a render() function.`);
        }
        const { onChange } = def as { readonly onChange?: unknown };
        if (onChange !== undefined && typeof onChange !== "function") {
          throw new Error(`The onChange of ${what} is no function.`);
        }
        if (def.migrate !== undefined && typeof def.migrate !== "function") {
          throw new Error(`${named} has a migrate that is no function.`);
        }
        const { scope } = def as { readonly scope?: unknown };
        if (scope !== undefined && scope !== "board" && scope !== "user") {
          throw new Error(`${named} has the scope ${JSON.stringify(scope)}, where a scope is "board" or "user".`);
        }
        const validate = compile(what, def.schema);
        if (typeof def.default !== "function") {
          checkInitial(what, validate, def.default, "default");
        }
        const item = { def: def.id === id ? def : { ...def, id }, validate };
        options.value = [...options.value, item];
        return () => {
          options.value = options.value.filter((x) => x !== item);
        };
      },
      registered: () => optionDefs.value,
    },
    plugin: (id) => classes.value.get(id),
    option: (id) => optionIndex.value.get(id),
    migration,
  };
}

// Whether `id` holds a package and an id as R names a plugin class: a
// package's name and an id that ends in `_plugin`.
export function isPluginClassId(id: unknown): id is { readonly package: string; readonly id: string } {
  return isIdRecord(id) && /^.+_plugin$/.test(id.id);
}
