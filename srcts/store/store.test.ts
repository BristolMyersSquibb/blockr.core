// @vitest-environment node

// The store, with R's replies taken from the fixtures of the wire protocol.

import { describe, expect, test, vi } from "vitest";
import { blockRegistry } from "../protocol/index.ts";
import type { HelloReply } from "../protocol/index.ts";
import { logged } from "../testing/logged.ts";
import { coreOptions, hello, noUi, pluginUrl, reply, withOptions, withoutPlugins, withPlugins } from "../testing/store.ts";
import type { GivenPlugin } from "../testing/store.ts";
import type { Block, Board, JsonBlock, JsonBoard, OptionId, PluginClassId, RegistryId } from "../types/board.ts";
import type { PluginModule } from "../types/core-api.ts";
import type { Json, JsonSchema } from "../types/json.ts";
import { interned } from "../internal/index.ts";
import { ROUNDS } from "./expand.ts";
import { createStore, StoreError } from "./index.ts";
import { createRegistrations } from "./registrations.ts";
import type {
  Change,
  Delta,
  Migration,
  Option,
  Origin,
  Patch,
  PluginClass,
  Store,
} from "./index.ts";

// The state of the dock's plugin, which lists the panels of each view, and
// that of the DAG's, which keeps the position of each block by its id, as
// their packages type them.
interface DockState {
  readonly views: Readonly<Record<string, { readonly panels: readonly string[] }>>;
}

interface DagState {
  readonly positions: Readonly<Record<string, Position>>;
}

interface NotesState {
  readonly notes: Readonly<Record<string, string>>;
}

interface Position {
  readonly x: number;
  readonly y: number;
}

const position: JsonSchema = {
  type: "object",
  properties: { x: { type: "number" }, y: { type: "number" } },
  required: ["x", "y"],
  additionalProperties: false,
};

// The state that the board holds for the plugin of the class with the id
// `plugin`, which a caller reads as its class types it.
function pluginState(board: Board, plugin: PluginClassId): unknown {
  return board.plugins[plugin.package]?.[plugin.id];
}

// The path of the state of the plugin of the class with the id `plugin`, which
// names the class's package and then the class's id.
function statePath(plugin: PluginClassId): string {
  return `/plugins/${plugin.package}/${plugin.id}`;
}

// The ids of the classes of the plugins whose state the board holds, in the
// board's order.
function heldPlugins(board: Board): PluginClassId[] {
  return Object.entries(board.plugins).flatMap(([pkg, byId]) => Object.keys(byId).map((id) => interned(pkg, id)));
}

// The registry ids of core's block classes that the boards here hold.
const HEAD_BLOCK = interned("blockr.core", "head_block");
const DATASET_BLOCK = interned("blockr.core", "dataset_block");

// The ids of core's board options, and of a board option of blockr.test's that
// tests here register.
const N_ROWS = interned("blockr.core", "n_rows");
const DARK_MODE = interned("blockr.core", "dark_mode");
const SEED = interned("blockr.test", "seed");

// What draws a plugin of a class whose UI no test here draws.
const drawn: PluginModule = { render: () => undefined };

// The types of the update and the afterStep that a plugin class gives in its
// state.
type Update = NonNullable<NonNullable<PluginClass["state"]>["update"]>;
type AfterStep = NonNullable<NonNullable<PluginClass["state"]>["afterStep"]>;

// The plugin classes below are checked with `satisfies`, so that TypeScript
// knows that each has a state, which a test spreads into a class of its own.

// The dock's plugin class, a frontend.
// The update of its state drops a removed block's panels from the views of its
// plugin, the last first, so that each index still names the panel it names
// on the board.
const dock = {
  id: interned("blockr.dock", "dock_plugin"),
  frontend: drawn,
  state: {
    schema: {
      type: "object",
      properties: {
        views: {
          type: "object",
          additionalProperties: {
            type: "object",
            properties: { panels: { type: "array", items: { type: "string" } } },
            required: ["panels"],
            additionalProperties: false,
          },
        },
      },
      required: ["views"],
      additionalProperties: false,
    },
    default: { views: {} },
    update(delta, board, plugin) {
      const gone = new Set(delta.blocks?.rm ?? []);
      const patches: Patch[] = [];
      for (const [view, { panels }] of Object.entries((pluginState(board, plugin) as DockState).views)) {
        for (let i = panels.length - 1; i >= 0; i--) {
          if (gone.has(panels[i] ?? "")) {
            patches.push({ op: "remove", path: `${statePath(plugin)}/views/${view}/panels/${String(i)}` });
          }
        }
      }
      return patches;
    },
  },
} satisfies PluginClass;

// The DAG's plugin class. The update of its state drops a removed block's
// position.
const dag = {
  id: interned("blockr.dag", "dag_plugin"),
  ui: drawn,
  state: {
    schema: {
      type: "object",
      properties: { positions: { type: "object", additionalProperties: position } },
      required: ["positions"],
    },
    default: { positions: {} },
    update(delta, board, plugin) {
      const gone = new Set(delta.blocks?.rm ?? []);
      return Object.keys((pluginState(board, plugin) as DagState).positions)
        .filter((id) => gone.has(id))
        .map((id) => ({ op: "remove", path: `${statePath(plugin)}/positions/${id}` }));
    },
  },
} satisfies PluginClass;

// The afterStep of the DAG's class: it places each block that the step adds
// and that has no position yet. A block goes one rank after the first block
// that it reads from, by the links of the board that the step leaves, and to
// the origin where it reads from none.
function placeAdded(board: Board, before: Board, plugin: PluginClassId): Patch[] {
  const { positions } = pluginState(board, plugin) as DagState;
  return Object.keys(board.blocks)
    .filter((id) => !Object.hasOwn(before.blocks, id) && !Object.hasOwn(positions, id))
    .map((id) => {
      const from = Object.values(board.links).find((link) => link.to === id)?.from;
      const at = from === undefined ? undefined : positions[from];
      return {
        op: "add",
        path: `${statePath(plugin)}/positions/${id}`,
        value: at === undefined ? { x: 0, y: 0 } : { x: at.x + 100, y: at.y },
      };
    });
}

// A class of notes on blocks, by block id, a removed block's note going with
// it.
const noted = {
  id: interned("blockr.notes", "notes_plugin"),
  ui: drawn,
  state: {
    schema: {
      type: "object",
      properties: { notes: { type: "object", additionalProperties: { type: "string" } } },
    },
    default: { notes: {} },
    update(delta, board, plugin) {
      const { notes } = pluginState(board, plugin) as NotesState;
      return (delta.blocks?.rm ?? [])
        .filter((id) => Object.hasOwn(notes, id))
        .map((id) => ({ op: "remove", path: `${statePath(plugin)}/notes/${id}` }));
    },
  },
} satisfies PluginClass;

// A storage plugin's class, whose controls save boards to a store of its own.
function storage(id: PluginClassId): PluginClass {
  return {
    id,
    storage: { controls: () => [] },
  };
}

// One of the app's plugins, of the class given, with the name of its class and
// the state that the opening board holds for it, if any, under the package and
// then the id of its class, as withPlugins() takes it.
function plugin(def: PluginClass, name: string, state?: Json): Readonly<Record<string, Readonly<Record<string, GivenPlugin>>>> {
  return { [def.id.package]: { [def.id.id]: state === undefined ? { name } : { name, state } } };
}

function dockViews(board: Board): DockState["views"] {
  return (pluginState(board, dock.id) as DockState).views;
}

function dagPositions(board: Board): DagState["positions"] {
  return (pluginState(board, dag.id) as DagState).positions;
}

function pluginNotes(board: Board): NotesState["notes"] {
  return (pluginState(board, noted.id) as NotesState).notes;
}

// A store without R's reply to `hello`, which opens no board.
function createStoreWithCoreOptions(): Store {
  const store = createStore();
  for (const option of coreOptions) store.options.register(option);
  return store;
}

// A store that has opened the opening board of R's reply to `hello`, once
// what `setup` registers is registered.
async function opened(
  setup?: (store: Store) => void,
  replied: HelloReply = hello,
): Promise<Store> {
  const store = unopened(setup, replied);
  await store.open();
  return store;
}

// A store that has R's reply to `hello`, with which it opens the reply's
// opening board or a JSON board's text, once what `setup` registers is
// registered, and the migrations of block classes given, by registry id, as
// core takes them from the classes' UI modules. It holds no board yet, since a
// store opens one board.
function unopened(
  setup?: (store: Store) => void,
  replied: HelloReply = hello,
  migrations: ReadonlyMap<RegistryId, Migration> = new Map(),
): Store {
  const store = createStore({ hello: replied, migration: (id) => migrations.get(id) });
  for (const option of coreOptions) store.options.register(option);
  setup?.(store);
  return store;
}

// The reply to `hello` of a dock app, which loaded blockr.dock and blockr.dag,
// and which runs the dock and the DAG beside core's plugins, and whose opening
// board holds the state of the dock, with a view of the panels of a and b, and
// of the DAG, with their positions.
const docking: HelloReply = withPlugins(
  {
    ...plugin(dock, "Dock", { views: { main: { panels: ["a", "b"] } } }),
    ...plugin(dag, "DAG", { positions: { a: { x: 0, y: 0 }, b: { x: 1, y: 1 } } }),
  },
  {
    ...withoutPlugins(hello, { package: "blockr.core", id: "basic_frontend_plugin" }),
    packages: { ...hello.packages, "blockr.dag": "0.2.0", "blockr.dock": "0.2.1" },
  },
);

// The plugin classes of the dock app, with the DAG's class given.
function dockClasses(store: Store, dagClass: PluginClass = dag): void {
  store.plugins.register(dock);
  store.plugins.register(dagClass);
}

// A store that holds the board of a dock app, once the classes of the dock
// app, with the DAG's class given, and what `setup` registers are registered,
// opened with the reply given.
function docked(
  setup?: (store: Store) => void,
  dagClass: PluginClass = dag,
  replied: HelloReply = docking,
): Promise<Store> {
  return opened(
    (store) => {
      dockClasses(store, dagClass);
      setup?.(store);
    },
    replied,
  );
}

// A store that holds the board of a dock app whose DAG places what each step
// adds, through the afterStep given, as docked() opens it.
function placing(
  afterStep: AfterStep = placeAdded,
  setup?: (store: Store) => void,
  replied: HelloReply = docking,
): Promise<Store> {
  return docked(setup, { ...dag, state: { ...dag.state, afterStep } }, replied);
}

// The deltas of a batch that adds block g and then links block b to it, as
// Append block does.
const appended: readonly Delta[] = [
  { blocks: { add: { g: head(3) } } },
  { links: { add: { bg: { from: "b", to: "g", input: "data" } } } },
];

function changes(store: Store): Change[] {
  const seen: Change[] = [];
  store.subscribe((change) => {
    seen.push(change);
  });
  return seen;
}

function head(n = 6, name = "Head"): Block {
  return {
    registry_id: HEAD_BLOCK,
    state: { n, direction: "head" },
    name,
    locked: null,
  };
}

// A source of numbers from 0 up to 1 that the seed fixes, mulberry32, so that
// a test that draws its steps at random draws the same steps again for the
// seed that a failure names.
function seeded(seed: number): () => number {
  let state = seed;
  return () => {
    state = (state + 0x6d2b79f5) | 0;
    let t = Math.imul(state ^ (state >>> 15), 1 | state);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

// One of the items, which the source draws.
function pick<T>(draw: () => number, items: readonly [T, ...T[]]): T {
  return items[Math.floor(draw() * items.length)] ?? items[0];
}

// The version that a JSON board records of each plugin's state, by the
// package and then by the id of the plugin's class.
function recordedVersions(json: JsonBoard): Readonly<Record<string, Readonly<Record<string, number>>>> {
  return Object.fromEntries(
    Object.entries(json.board.plugins).map(([pkg, byId]) => [
      pkg,
      Object.fromEntries(Object.entries(byId).map(([cls, plugin]) => [cls, plugin.version])),
    ]),
  );
}

// The text of a JSON board of a core app, with what `board` gives in place of
// its parts, its plugins among them, each by its state, under the package and
// then the id of its class.
// Each block records version 1 of its class's state unless it gives another,
// each board option version 1 of its value unless `optionVersions` gives
// another, by the package and then the id of the board option, and each plugin
// version 1 of its class's state unless `pluginVersions` gives another, by the
// package and then the id of the plugin's class.
function file(
  board: Partial<Board> & Readonly<Record<string, unknown>>,
  packages: Readonly<Record<string, string>> = { "blockr.core": "0.2.0" },
  optionVersions: Readonly<Record<string, Readonly<Record<string, number>>>> = {},
  pluginVersions: Readonly<Record<string, Readonly<Record<string, number>>>> = {},
): string {
  const given = {
    id: "amber_tapir",
    name: "Cars",
    blocks: {
      a: {
        registry_id: DATASET_BLOCK,
        state: { dataset: "mtcars", package: "datasets" },
        name: "Cars",
        locked: null,
      },
      b: head(),
    } as Readonly<Record<string, Block & { version?: number }>>,
    links: { ab: { from: "a", to: "b", input: "data" } },
    stacks: { s1: { name: "Input", blocks: ["a", "b"], color: null } },
    options: { "blockr.core": { n_rows: 50 } },
    plugins: {},
    ...board,
  };
  const entries: readonly [string, Block & { version?: number }][] = Object.entries(given.blocks);
  const blocks = Object.fromEntries(entries.map(([id, block]) => [id, { version: 1, ...block }]));
  const options = Object.fromEntries(
    Object.entries(given.options).map(([pkg, byId]) => [
      pkg,
      Object.fromEntries(
        Object.entries(byId).map(([id, value]) => [id, { value, version: optionVersions[pkg]?.[id] ?? 1 }]),
      ),
    ]),
  );
  const plugins = Object.fromEntries(
    Object.entries(given.plugins).map(([pkg, byId]) => [
      pkg,
      Object.fromEntries(
        Object.entries(byId).map(([cls, state]) => [cls, { state, version: pluginVersions[pkg]?.[cls] ?? 1 }]),
      ),
    ]),
  );
  return JSON.stringify({ format: 1, packages, board: { ...given, blocks, options, plugins } });
}

describe("opening a board", () => {
  test("opens the JSON board R sent where it is given no text, with every id that R drew for it", async () => {
    const store = unopened();
    const seen = changes(store);
    const dropped = await store.open();
    const board = store.board();

    expect(dropped).toEqual([]);
    expect(board.id).toBe("brisk_otter");
    expect(board.name).toBe("Iris review");
    expect(Object.keys(board.blocks)).toEqual(["a", "b", "c", "d", "e", "f"]);
    expect(board.blocks.a).toEqual({
      registry_id: DATASET_BLOCK,
      state: { dataset: "iris", package: "datasets" },
      name: "Iris",
      locked: null,
    });

    expect(Object.keys(board.links)).toEqual(["ab", "ac", "bc", "ad", "be", "de", "keen_finch"]);
    expect(board.links.keen_finch).toEqual({ from: "a", to: "f", input: "data" });
    expect(board.stacks).toEqual({ s1: { name: "Input", blocks: ["a", "b"], color: null } });
    expect(board.plugins).toEqual({});

    expect(store.blockRegistry()).toBe(blockRegistry(hello));
    expect(store.packages()).toEqual({ "blockr.core": "0.2.0" });
    expect(seen).toEqual([{ opened: board, dropped: [] }]);
    expect(store.canUndo()).toBe(false);
  });

  test("writes in no default of a board option, which core adds for what requires the board option", async () => {
    const store = unopened(undefined, reply("hello-block") as HelloReply);
    await store.open();
    const board = store.board();

    expect(board.name).toBe("Quick wren");
    expect(Object.keys(board.blocks)).toEqual(["tidy_crab"]);
    expect(board.options).toEqual({ "blockr.core": { n_rows: 50 } });
  });

  test("opens the JSON board that serve() was given, which R passed on as it is", async () => {
    const store = unopened(undefined, reply("hello-file") as HelloReply);
    await store.open();

    expect(store.board().id).toBe("amber_tapir");
    expect(Object.keys(store.board().links)).toEqual(["ab"]);
  });

  test("opens a JSON board with the block registry of the reply to hello, dropping each block whose class it lacks", async () => {
    const store = unopened();
    const seen = changes(store);

    const dropped = await store.open(
      file(
        {
          blocks: {
            a: {
              registry_id: DATASET_BLOCK,
              state: { dataset: "mtcars", package: "datasets" },
              name: "Cars",
              locked: null,
            },
            x: { registry_id: interned("blockr.dplyr", "filter_block"), state: {}, name: "Filter", locked: null },
            b: head(),
          },
          links: {
            ax: { from: "a", to: "x", input: "data" },
            xb: { from: "x", to: "b", input: "data" },
          },
          stacks: { s1: { name: "Input", blocks: ["a", "x", "b"], color: null } },
        },
        { "blockr.core": "0.2.0", "blockr.dplyr": "0.3.0" },
      ),
    );

    expect(store.blockRegistry()).toBe(blockRegistry(hello));
    expect(store.packages()).toBe(hello.packages);
    expect(dropped).toEqual([
      { about: { package: "blockr.dplyr", version: "0.3.0" }, package: "blockr.dplyr" },
      { about: { block: "x", name: "Filter", registry_id: { package: "blockr.dplyr", id: "filter_block" } }, package: "blockr.dplyr" },
    ]);

    const board = store.board();
    expect(board.id).toBe("amber_tapir");
    expect(Object.keys(board.blocks)).toEqual(["a", "b"]);
    expect(board.links).toEqual({});
    expect(board.stacks).toEqual({ s1: { name: "Input", blocks: ["a", "b"], color: null } });
    expect(seen).toEqual([{ opened: board, dropped }]);
  });

  test("names no package that R did not load where nothing on the board comes from it, as a copied board can list one", async () => {
    const store = unopened();

    const dropped = await store.open(file({ blocks: { b: head() }, links: {}, stacks: {} }, { "blockr.core": "0.2.0", "blockr.dock": "0.3.0" }));

    expect(dropped).toEqual([]);
    expect(Object.keys(store.board().blocks)).toEqual(["b"]);
  });

  test("refuses a file above the format it knows, naming both, and a file of today's stack", async () => {
    const store = unopened();

    await expect(store.open(JSON.stringify({ format: 2, packages: {}, board: {} }))).rejects.toThrow(
      /format is 2, while this client reads format 1 at most/,
    );
    await expect(store.open(JSON.stringify({ object: "board", payload: {} }))).rejects.toThrow(
      /no format, as a file of today's stack has none/,
    );
    await expect(store.open("{")).rejects.toThrow(StoreError);
    expect(store.hasBoard()).toBe(false);
  });

  test("refuses to open a board with an id made of digits alone, naming it", async () => {
    const store = unopened();
    await expect(store.open(file({ blocks: { 12: head() }, links: {}, stacks: {} }))).rejects.toThrow(
      /block id "12" is empty or made of digits alone/,
    );
  });

  test("refuses to open a board that fails a check, changing nothing", async () => {
    const store = unopened();
    const seen = changes(store);

    await expect(store.open(file({ links: { ab: { from: "a", to: "b", input: "x" } } }))).rejects.toThrow(
      /feeds the input "x" of block "b", whose class has no such input/,
    );
    await expect(
      store.open(file({ stacks: { s1: { name: "Input", blocks: ["a", "b"], color: "#66c2a5ff" } } })),
    ).rejects.toThrow(/stack "s1" has the colour "#66c2a5ff", which is no hex colour/);
    await expect(
      store.open(file({ stacks: { s1: { name: "Input", blocks: ["a", "b"] } } as unknown as Board["stacks"] })),
    ).rejects.toThrow(/stack "s1" has no string or null as its color/);
    expect(store.hasBoard()).toBe(false);
    expect(seen).toEqual([]);
  });

  test("opens a board whose stacks have hex colours, in either case, or none", async () => {
    const store = unopened();
    const stacks = {
      s1: { name: "Input", blocks: ["a"], color: "#66c2a5" },
      s2: { name: "Head", blocks: ["b"], color: "#FC8D62" },
      s3: { name: "Empty", blocks: [], color: null },
    };

    await store.open(file({ stacks }));

    expect(store.board().stacks).toStrictEqual(stacks);
  });

  test("refuses a block whose lock is neither a boolean nor null", async () => {
    const json = JSON.parse(file({})) as { board: { blocks: Record<string, Record<string, unknown>> } };
    delete json.board.blocks.a?.locked;
    if (json.board.blocks.b !== undefined) json.board.blocks.b.locked = "yes";

    const refused = unopened().open(JSON.stringify(json));
    await expect(refused).rejects.toThrow('The block "a" has no boolean or null as its locked.');
    await expect(unopened().open(JSON.stringify(json))).rejects.toThrow(
      'The block "b" has no boolean or null as its locked.',
    );
  });

  test("refuses a JSON board's text under the load lock, but not the opening board, and refuses both before R has answered hello", async () => {
    const store = unopened(undefined, reply("hello-locked") as HelloReply);

    const refused = /The load lock fixes the app to its opening board, so the store opens no other board/;
    await expect(store.open(file({}))).rejects.toThrow(refused);
    await expect(store.check(file({}))).rejects.toThrow(refused);
    expect(store.hasBoard()).toBe(false);

    // It checks and opens the opening board of R's reply to hello all the
    // same, which it is given no text for.
    await expect(store.check()).resolves.toEqual([]);
    await store.open();
    expect(store.board().id).toBe("steady_lynx");

    const none = /The store opens a board only once R has answered `hello`/;
    await expect(createStoreWithCoreOptions().open(file({}))).rejects.toThrow(none);
    await expect(createStoreWithCoreOptions().open()).rejects.toThrow(none);
    await expect(createStoreWithCoreOptions().check()).rejects.toThrow(none);
  });

  test("drops and names the state of each plugin that the app does not run, with the package of its class", async () => {
    const store = unopened(
      dockClasses,
      withPlugins({
        ...plugin(dock, "Dock", { views: {} }),
        "blockr.md": { md_plugin: { name: "Document", state: { content: "" } } },
      }),
    );
    const dropped = await store.open(
      file(
        {
          plugins: {
            "blockr.dock": { dock_plugin: { views: { main: { panels: ["a"] } } } },
            "blockr.md": { md_plugin: { content: "# Notes" } },
            "blockr.dag": { dag_plugin: { positions: {} } },
          },
        },
        { "blockr.core": "0.2.0", "blockr.md": "0.2.0" },
        undefined,
        { "blockr.md": { md_plugin: 9 }, "blockr.dag": { dag_plugin: 9 } },
      ),
    );

    // It keeps the dock's, which the app runs, and drops the state of a plugin
    // whose class no package registers and of one that the app does not run,
    // whose versions then refuse nothing.
    expect(dropped).toEqual([
      { about: { package: "blockr.md", version: "0.2.0" }, package: "blockr.md" },
      { about: { plugin: { package: "blockr.md", id: "md_plugin" } }, package: "blockr.md" },
      { about: { plugin: dag.id }, package: "blockr.dag" },
    ]);
    expect(heldPlugins(store.board())).toEqual([dock.id]);
    expect(dockViews(store.board())).toEqual({ main: { panels: ["a"] } });
  });

  test("opens a board of a dock app in a core app without its plugins, naming the packages, and dropping and naming what no package registered", async () => {
    const store = unopened();
    const dropped = await store.open(
      JSON.stringify({
        ...docking.board,
        packages: { ...docking.board.packages, "blockr.dag": "0.2.0", "blockr.dock": "0.2.1" },
        board: {
          ...docking.board.board,
          options: {
            "blockr.core": { n_rows: { value: 20, version: 1 } },
            "blockr.dock": { view_tabs: { value: true, version: 1 } },
          },
        },
      }),
    );

    expect(dropped).toEqual([
      { about: { package: "blockr.dag", version: "0.2.0" }, package: "blockr.dag" },
      { about: { package: "blockr.dock", version: "0.2.1" }, package: "blockr.dock" },
      { about: { plugin: dock.id }, package: "blockr.dock" },
      { about: { plugin: dag.id }, package: "blockr.dag" },
      { about: { option: interned("blockr.dock", "view_tabs") }, package: "blockr.dock" },
    ]);

    const board = store.board();
    expect(Object.keys(board)).toEqual(["id", "name", "blocks", "links", "stacks", "options", "plugins"]);
    expect(board.plugins).toEqual({});
    expect(board.options).toEqual({ "blockr.core": { n_rows: 20 } });
  });

  test("drops what core's board does not hold, without naming it", async () => {
    const store = unopened();
    const dropped = await store.open(file({ class: ["dock_board", "board"], zoom: 2 }));

    expect(dropped).toEqual([]);
    expect(Object.hasOwn(store.board(), "zoom")).toBe(false);
    expect(Object.hasOwn(store.board(), "class")).toBe(false);
  });

  test("holds no state for a plugin of the app whose class keeps none, which it drops without naming it", async () => {
    const session = storage(interned("blockr.session", "session_plugin"));
    const store = unopened(
      (store) => {
        dockClasses(store);
        store.plugins.register(session);
      },
      withPlugins(plugin(session, "Session"), docking),
    );

    const dropped = await store.open(file({ plugins: { "blockr.session": { session_plugin: { record: "abc" } } } }));

    expect(dropped).toEqual([]);
    expect(heldPlugins(store.board())).toEqual([dock.id, dag.id]);
  });

  test("refuses a board whose plugin's state fails the schema of its class", async () => {
    const store = unopened((store) => store.plugins.register(dock), withPlugins(plugin(dock, "Dock", { views: {} })));
    await expect(store.open(file({ plugins: { "blockr.dock": { dock_plugin: { views: { main: { panels: "a" } } } } } }))).rejects.toThrow(
      /The state of the plugin "dock_plugin of blockr\.dock" fails its schema at \/views\/main\/panels: Instance type "string" is invalid\. Expected "array"\./,
    );
  });

  test("gives each of the app's plugins whose state the board lacks its class's default state", async () => {
    const store = unopened(dockClasses, docking);
    await store.open(file({}));

    expect(store.board().plugins).toEqual({ "blockr.dock": { dock_plugin: { views: {} } }, "blockr.dag": { dag_plugin: { positions: {} } } });
  });

  test("keeps the state that the board holds for each of the app's plugins, in the order of the app's plugins", async () => {
    const store = unopened(dockClasses, docking);
    const dropped = await store.open(
      file({
        plugins: {
          "blockr.dag": { dag_plugin: { positions: { a: { x: 3, y: 3 } } } },
          "blockr.dock": { dock_plugin: { views: { main: { panels: ["b"] } } } },
        },
      }),
    );

    expect(heldPlugins(store.board())).toEqual([dock.id, dag.id]);
    expect(dockViews(store.board())).toEqual({ main: { panels: ["b"] } });
    expect(dagPositions(store.board())).toEqual({ a: { x: 3, y: 3 } });
    expect(dropped).toEqual([]);
  });

  test("runs the app's frontend and storage plugin, whichever plugins' state the board holds", async () => {
    const grid: PluginClass = {
      id: interned("blockr.grid", "grid_plugin"),
      frontend: drawn,
      state: { schema: { type: "object" }, default: { columns: 1 } },
    };
    const session = storage(interned("blockr.session", "session_plugin"));
    const drive = storage(interned("blockr.drive", "drive_plugin"));
    const store = unopened(
      (store) => {
        for (const def of [dock, grid, session, drive]) store.plugins.register(def);
      },
      withPlugins({ ...plugin(dock, "Dock", { views: { main: { panels: ["a"] } } }), ...plugin(session, "Session") }),
    );

    const dropped = await store.open(
      file({ plugins: { "blockr.grid": { grid_plugin: { columns: 3 } }, "blockr.drive": { drive_plugin: {} } } }),
    );

    expect(store.board().plugins).toEqual({ "blockr.dock": { dock_plugin: { views: {} } } });
    expect(dropped).toEqual([
      { about: { plugin: grid.id }, package: "blockr.grid" },
      { about: { plugin: drive.id }, package: "blockr.drive" },
    ]);
  });

  test("holds no state of a plugin whose class no package registers, and opens R's opening board with the states that R wrote", async () => {
    const store = unopened((store) => store.plugins.register(dag), docking);
    await store.open(file({}));
    expect(store.board().plugins).toEqual({ "blockr.dag": { dag_plugin: { positions: {} } } });

    // The opening board itself keeps the states of its plugins.
    const again = unopened(dockClasses, docking);
    await again.open();
    expect(again.board().plugins).toEqual({
      "blockr.dock": { dock_plugin: { views: { main: { panels: ["a", "b"] } } } },
      "blockr.dag": { dag_plugin: { positions: { a: { x: 0, y: 0 }, b: { x: 1, y: 1 } } } },
    });
  });

  test("opens every board with the reply's plugins, whatever plugins' state the reply's opening board holds", async () => {
    // The opening board of R's reply holds the DAG's state, which the app
    // does not run, as no app script's board would, so that the board that
    // opens holds the dock's alone.
    const replied = withoutPlugins(docking, dag.id);
    const store = unopened(dockClasses, replied);
    const dropped = await store.open();

    expect(heldPlugins(store.board())).toEqual([dock.id]);
    expect(dropped).toEqual([{ about: { plugin: dag.id }, package: "blockr.dag" }]);
  });

  test("gives no board option its default, those that a plugin's class requires included", async () => {
    const read = vi.fn(() => Promise.resolve(25));
    const pageRows = interned("blockr.dock", "page_rows");
    const store = unopened((store) => {
      store.options.register({
        id: pageRows,
        label: "Rows a page shows",
        category: "Table options",
        schema: { type: "integer" },
        default: read,
        ui: noUi,
      });
      store.plugins.register(dock);
    }, withPlugins({ "blockr.dock": { dock_plugin: { name: "Dock", state: { views: {} }, options: [pageRows] } } }));

    await store.open(
      file({ options: { "blockr.core": { n_rows: 20 } }, plugins: { "blockr.dock": { dock_plugin: { views: {} } } } }),
    );

    // The board options that a plugin's class requires are core's to add as
    // the board opens, rather than the store's.
    expect(store.board().options).toEqual({ "blockr.core": { n_rows: 20 } });
    expect(read).not.toHaveBeenCalled();
    expect(store.canUndo()).toBe(false);
  });

  test("opens one board, and refuses another once it holds one or while it opens one", async () => {
    const store = await opened();
    store.apply({ name: "Renamed" });
    const refusal =
      "The store refused to open the board\n- The store holds a board or opens one already: a store opens one board, and core opens the next in a new store as it starts again.";

    await expect(store.open()).rejects.toThrow(refusal);
    await expect(store.open(file({}))).rejects.toThrow(refusal);
    expect(store.board().name).toBe("Renamed");
    expect(store.canUndo()).toBe(true);

    const other = unopened();
    const first = other.open();
    await expect(other.open()).rejects.toThrow(refusal);
    await first;
    expect(other.board().name).toBe("Iris review");
  });

  test("opens a board once it has refused one, which it does not hold", async () => {
    const store = unopened();
    await expect(store.open(file({ blocks: { 12: head() } }))).rejects.toThrow(StoreError);

    await store.open(file({}));
    expect(store.board().name).toBe("Cars");
  });

  test("ends at the same board whichever way the board comes in, and saves the JSON board R sent as it is", async () => {
    // Without the load lock, so that the store opens a JSON board's text on it.
    const replied: HelloReply = { ...(reply("hello-locked") as HelloReply), lock: { board: false, load: false } };

    // As R sent it.
    const viaR = unopened(undefined, replied);
    await viaR.open();
    const board = viaR.board();
    expect(viaR.jsonBoard()).toEqual(replied.board);

    // As the client saves it, which the user opens.
    const viaClient = unopened(undefined, replied);
    await viaClient.open(viaR.save());

    // As a user builds it on an empty board.
    const built = unopened(undefined, {
      ...replied,
      board: {
        ...replied.board,
        board: {
          ...board,
          blocks: {},
          links: {},
          stacks: {},
          options: replied.board.board.options,
          plugins: replied.board.board.plugins,
        },
      },
    });
    await built.open();
    for (const [id, block] of Object.entries(board.blocks)) {
      built.apply({ blocks: { add: { [id]: block } } });
    }
    built.apply({ links: { add: board.links } });

    expect(viaClient.board()).toEqual(board);
    expect(built.board()).toEqual(board);
  });

  test("drops a block whose class the block registry lacks as a delta removes it, with what its plugins keep about it", async () => {
    const store = unopened(dockClasses, docking);
    const dropped = await store.open(
      file({
        plugins: {
          "blockr.dock": { dock_plugin: { views: { main: { panels: ["a", "x", "b"] } } } },
          "blockr.dag": { dag_plugin: { positions: { a: { x: 0, y: 0 }, x: { x: 1, y: 1 }, b: { x: 2, y: 2 } } } },
        },
        blocks: {
          a: {
            registry_id: DATASET_BLOCK,
            state: { dataset: "mtcars", package: "datasets" },
            name: "Cars",
            locked: null,
          },
          x: { registry_id: interned("blockr.dplyr", "filter_block"), state: {}, name: "Filter", locked: null },
          b: head(),
        },
        links: {
          ax: { from: "a", to: "x", input: "data" },
          xb: { from: "x", to: "b", input: "data" },
        },
        stacks: { s1: { name: "Input", blocks: ["a", "x", "b"], color: null } },
      }),
    );

    expect(dropped).toEqual([
      { about: { block: "x", name: "Filter", registry_id: { package: "blockr.dplyr", id: "filter_block" } }, package: "blockr.dplyr" },
    ]);
    const board = store.board();
    expect(dockViews(board)).toEqual({ main: { panels: ["a", "b"] } });
    expect(dagPositions(board)).toEqual({ a: { x: 0, y: 0 }, b: { x: 2, y: 2 } });
    expect(board.links).toEqual({});
    expect(board.stacks).toEqual({ s1: { name: "Input", blocks: ["a", "b"], color: null } });
  });

  test("refuses a board that holds a value its schema refuses, a block's state, a plugin's state or a board option's value, naming every such value", async () => {
    const store = unopened((store) => store.plugins.register(dock), withPlugins(plugin(dock, "Dock", { views: {} })));
    const seen = changes(store);

    await expect(
      store.open(
        file({
          blocks: {
            a: { registry_id: DATASET_BLOCK, state: { dataset: "mtcars" }, name: "Cars", locked: null },
            b: head(-1),
          },
          options: { "blockr.core": { n_rows: "fifty", dark_mode: "light" } },
          plugins: { "blockr.dock": { dock_plugin: { views: [] } } },
        }),
      ),
    ).rejects.toThrow(
      [
        "The store refused to open the board",
        'The state of the block "a" fails its schema: Instance does not have required property "package".',
        'The state of the block "b" fails its schema at /n: -1 is less than 0.',
        'The value of the board option "n_rows of blockr.core" fails its schema: Instance type "string" is invalid. Expected "integer".',
        'The state of the plugin "dock_plugin of blockr.dock" fails its schema at /views: Instance type "array" is invalid. Expected "object".',
      ].join("\n- "),
    );
    expect(store.hasBoard()).toBe(false);
    expect(seen).toEqual([]);
  });

  test("refuses an opening board that holds a value its schema refuses, as an app script gives one", async () => {
    const options = { ...hello.board.board.options, "blockr.core": { n_rows: { value: 0, version: 1 } } };
    const given: HelloReply = { ...hello, board: { ...hello.board, board: { ...hello.board.board, options } } };
    const store = unopened(undefined, given);

    await expect(store.open()).rejects.toThrow(
      'The value of the board option "n_rows of blockr.core" fails its schema: 0 is less than 1.',
    );
    expect(store.hasBoard()).toBe(false);
  });

  test("drops the value of each board option that no package registers, naming the board option, and saves the board without it", async () => {
    const store = unopened();
    const dropped = await store.open(
      file(
        {
          options: {
            "blockr.test": { grid_gap: 4, n_rows: 5 },
            "blockr.core": { n_rows: 20 },
            "blockr.dock": { view_tabs: true },
          },
        },
        undefined,
        { "blockr.test": { grid_gap: 3 } },
      ),
    );

    // The version that the board records of a value that the store drops
    // refuses nothing. The board option n_rows of blockr.test is another board
    // option than core's of the same id, so the store drops its value, while it
    // keeps core's, which core registers.
    expect(dropped).toEqual([
      { about: { option: interned("blockr.test", "grid_gap") }, package: "blockr.test" },
      { about: { option: interned("blockr.test", "n_rows") }, package: "blockr.test" },
      { about: { option: interned("blockr.dock", "view_tabs") }, package: "blockr.dock" },
    ]);
    expect(store.board().options).toEqual({ "blockr.core": { n_rows: 20 } });
    expect(store.jsonBoard().board.options).toEqual({ "blockr.core": { n_rows: { value: 20, version: 1 } } });
  });

  test("drops the value of a board option that keeps its value with the user, naming the board option, and saves the board without it", async () => {
    const store = unopened();
    const dropped = await store.open(file({ options: { "blockr.core": { dark_mode: "dark", n_rows: 20 } } }));

    expect(dropped).toEqual([{ about: { option: DARK_MODE, scope: "user" }, package: "blockr.core" }]);
    expect(store.board().options).toEqual({ "blockr.core": { n_rows: 20 } });
  });

  test("holds the value of a board option that keeps its value with the user, and saves no value of it", async () => {
    const store = await opened();
    store.apply({ options: { set: [{ id: DARK_MODE, value: "dark" }] } });

    expect(store.board().options).toEqual({ "blockr.core": { n_rows: 50, dark_mode: "dark" } });
    expect(store.jsonBoard().board.options).toEqual({ "blockr.core": { n_rows: { value: 50, version: 1 } } });
    expect(JSON.parse(store.save())).toEqual(store.jsonBoard());
  });

  test("checks a JSON board's text as it would open it, holding nothing", async () => {
    const store = unopened(dockClasses, docking);
    await store.open();
    const board = store.board();
    const seen = changes(store);

    const dropped = await store.check(
      file(
        {
          plugins: { "blockr.dock": { dock_plugin: { views: { main: { panels: ["a", "x"] } } } } },
          blocks: { a: head(), x: { registry_id: interned("blockr.dplyr", "filter_block"), state: {}, name: "Filter", locked: null } },
          links: {},
          stacks: {},
        },
        { "blockr.core": "0.2.0", "blockr.dplyr": "0.3.0" },
      ),
    );

    expect(dropped).toEqual([
      { about: { package: "blockr.dplyr", version: "0.3.0" }, package: "blockr.dplyr" },
      { about: { block: "x", name: "Filter", registry_id: { package: "blockr.dplyr", id: "filter_block" } }, package: "blockr.dplyr" },
    ]);
    expect(store.board()).toBe(board);
    expect(seen).toEqual([]);
  });

  test("checks a JSON board's text with what is registered, rejecting with what would refuse it", async () => {
    const store = await docked();
    const board = store.board();

    await expect(store.check("{")).rejects.toThrow(StoreError);
    await expect(store.check(file({ plugins: { "blockr.dock": { dock_plugin: { views: [] } } } }))).rejects.toThrow(
      'The state of the plugin "dock_plugin of blockr.dock" fails its schema',
    );
    await expect(
      store.check(
        file({
          blocks: {
            b: { registry_id: HEAD_BLOCK, state: { n: -1, direction: "head" }, name: "Head", locked: null },
          },
          links: {},
          stacks: {},
          options: { "blockr.core": { n_rows: 0 } },
        }),
      ),
    ).rejects.toThrow(
      [
        'The state of the block "b" fails its schema at /n: -1 is less than 0.',
        'The value of the board option "n_rows of blockr.core" fails its schema: 0 is less than 1.',
      ].join("\n- "),
    );
    expect(store.board()).toBe(board);

    // The head block's class at version 2 of its state, which migrates the
    // state that the file records at version 1.
    const head = hello.block_registry.find((entry) => entry.package === "blockr.core" && entry.id === "head_block");
    if (head === undefined) throw new Error("The fixture has no head block.");
    const migrating = unopened(
      undefined,
      { ...hello, block_registry: hello.block_registry.map((entry) => (entry === head ? { ...head, version: 2 } : entry)) },
      new Map([
        [
          HEAD_BLOCK,
          () => {
            throw new Error("The n is unreadable.");
          },
        ],
      ]),
    );
    const failure = 'The migration of the block class "head_block of blockr.core" failed: The n is unreadable.';
    const reported = logged();
    await expect(migrating.check(file({}))).rejects.toThrow(failure);
    reported.restore();
    expect(migrating.hasBoard()).toBe(false);
    expect(reported.errors().map((line) => line.message)).toEqual([failure]);
  });

  test("reads the board that opening a JSON board's text would give, and what it would drop, holding nothing", async () => {
    const store = await docked();
    const board = store.board();
    const seen = changes(store);

    const read = await store.read(
      file(
        {
          plugins: { "blockr.dock": { dock_plugin: { views: { main: { panels: ["b", "x"] } } } } },
          blocks: { b: head(), x: { registry_id: interned("blockr.dplyr", "filter_block"), state: {}, name: "Filter", locked: null } },
          links: { bx: { from: "b", to: "x", input: "data" } },
          stacks: { s1: { name: "Input", blocks: ["b", "x"], color: null } },
        },
        { "blockr.core": "0.2.0", "blockr.dplyr": "0.3.0" },
      ),
    );

    // Opening the text would drop the filter block, with its link, its place
    // in the stack and its panel.
    // The text holds no state of the DAG, so the DAG holds its class's default
    // state.
    expect(read.dropped).toEqual([
      { about: { package: "blockr.dplyr", version: "0.3.0" }, package: "blockr.dplyr" },
      { about: { block: "x", name: "Filter", registry_id: { package: "blockr.dplyr", id: "filter_block" } }, package: "blockr.dplyr" },
    ]);
    expect(read.board.blocks).toEqual({ b: head() });
    expect(read.board.links).toEqual({});
    expect(read.board.stacks).toEqual({ s1: { name: "Input", blocks: ["b"], color: null } });
    expect(dockViews(read.board)).toEqual({ main: { panels: ["b"] } });
    expect(dagPositions(read.board)).toEqual({});
    expect(store.board()).toBe(board);
    expect(seen).toEqual([]);

    await expect(store.read("{")).rejects.toThrow(StoreError);
    await expect(store.read(file({ plugins: { "blockr.dock": { dock_plugin: { views: [] } } } }))).rejects.toThrow(
      'The state of the plugin "dock_plugin of blockr.dock" fails its schema',
    );
    expect(store.board()).toBe(board);
  });

  test("reads a JSON board's text under the load lock, which fixes only which board the app shows, but not before R has answered hello", async () => {
    const store = unopened(undefined, reply("hello-locked") as HelloReply);

    const { board, dropped } = await store.read(file({}));
    expect(board.name).toBe("Cars");
    expect(Object.keys(board.blocks)).toEqual(["a", "b"]);
    expect(dropped).toEqual([]);
    expect(store.hasBoard()).toBe(false);

    await expect(createStoreWithCoreOptions().read(file({}))).rejects.toThrow(
      /The store opens a board only once R has answered `hello`/,
    );
  });

  test("holds no board until it opens one", async () => {
    const store = unopened();
    expect(store.hasBoard()).toBe(false);
    expect(() => store.board()).toThrow("The store holds no board until it opens one.");
    expect(() => {
      store.apply({ name: "Built" });
    }).toThrow("The store rejected the delta\n- The store holds no board until it opens one.");
    expect(() => store.save()).toThrow("The store holds no board until it opens one.");
    expect(store.canUndo()).toBe(false);

    await store.open();
    expect(store.hasBoard()).toBe(true);
  });
});

describe("a store that ends", () => {
  // Why an ended store refuses a change.
  const ended = "Another board opened in a new store, so this store changes its board no more.";

  test("drops its subscribers and refuses every change once its signal aborts", async () => {
    const controller = new AbortController();
    const store = createStore({ hello, signal: controller.signal });
    for (const option of coreOptions) store.options.register(option);
    await store.open();
    store.apply({ name: "Renamed" });
    const seen = changes(store);

    controller.abort();
    const late = changes(store);

    expect(() => {
      store.apply({ name: "Again" });
    }).toThrow(`The store rejected the delta\n- ${ended}`);
    expect(() => {
      store.undo();
    }).toThrow(`The store refused to undo the step\n- ${ended}`);
    await expect(store.open(file({}))).rejects.toThrow(ended);
    await expect(store.check(file({}))).rejects.toThrow(ended);
    await expect(store.read(file({}))).rejects.toThrow(ended);
    expect(store.board().name).toBe("Renamed");
    expect(seen).toEqual([]);
    expect(late).toEqual([]);
  });
});

describe("saving a board", () => {
  test("writes each block's lock beside its name, null among its values", async () => {
    const store = await opened();
    store.apply({ blocks: { mod: { b: { locked: false } } } });

    const { blocks } = store.jsonBoard().board;
    expect(Object.keys(blocks.a ?? {})).toEqual(["registry_id", "version", "state", "name", "locked"]);
    expect([blocks.a?.locked, blocks.b?.locked]).toEqual([null, false]);
  });

  test("writes the board it holds as the text of its JSON board, which another store opens to the same board", async () => {
    const store = await docked();
    store.apply([
      { name: "Renamed" },
      { blocks: { mod: { b: { state: { n: 3 } } } } },
      { patches: [{ op: "replace", path: "/plugins/blockr.dock/dock_plugin/views/main/panels", value: ["b", "a"] }] },
    ]);

    const text = store.save();
    expect(text).toBe(`${JSON.stringify(store.jsonBoard(), null, 2)}\n`);

    const other = unopened(dockClasses, docking);
    await other.open(text);
    expect(other.board()).toEqual(store.board());
    expect(other.board().name).toBe("Renamed");
    expect(other.board().blocks.b?.state).toEqual({ n: 3, direction: "head" });
    expect(dockViews(other.board())).toEqual({ main: { panels: ["b", "a"] } });
  });

  test("records the package of the class of each plugin whose state it holds and of each block's class, and the version that the app's plugin of the class carries", async () => {
    const replied = withPlugins(plugin(dock, "Dock", { views: {} }), docking, { "blockr.dock": { dock_plugin: 3 } });
    const store = await opened(dockClasses, replied);
    const saved = store.jsonBoard();

    expect(saved.packages).toEqual({ "blockr.core": "0.2.0", "blockr.dag": "0.2.0", "blockr.dock": "0.2.1" });
    // Each plugin's state is recorded with its version, and a plugin of the
    // reply at version 1 records that version.
    expect(recordedVersions(saved)).toEqual({ "blockr.dock": { dock_plugin: 3 }, "blockr.dag": { dag_plugin: 1 } });
    expect(saved.board.plugins["blockr.dock"]?.dock_plugin).toEqual({ state: { views: {} }, version: 3 });
    expect(Object.keys(saved.board)).toEqual(["id", "name", "blocks", "links", "stacks", "options", "plugins"]);

    // A package that R did not load is recorded with no version, and a plugin
    // that keeps no state, as core's own, is not recorded at all.
    const store2 = await opened(
      (store) => store.plugins.register(noted),
      withPlugins(plugin(noted, "Notes", { notes: {} })),
    );
    expect(store2.jsonBoard().packages).toEqual({ "blockr.core": "0.2.0" });
    expect(store2.jsonBoard().board.plugins).toEqual({ "blockr.notes": { notes_plugin: { state: { notes: {} }, version: 1 } } });
  });

  test("records the package of each board option whose value it holds, which an app without the package then names", async () => {
    // A core app that loaded blockr.dock, which lists the board option
    // view_tabs.
    const viewTabs = interned("blockr.dock", "view_tabs");
    const tabs: Option = { id: viewTabs, label: "Tabs", category: "Dock options", schema: { type: "boolean" }, default: false, ui: noUi };
    const replied = withOptions([viewTabs], { ...hello, packages: { ...hello.packages, "blockr.dock": "0.2.1" } });
    const store = unopened((store) => store.options.register(tabs), replied);
    await store.open(file({ options: { "blockr.core": { n_rows: 50 }, "blockr.dock": { view_tabs: true } } }));

    const text = store.save();
    const saved = store.jsonBoard();
    expect(saved.packages).toEqual({ "blockr.core": "0.2.0", "blockr.dock": "0.2.1" });
    expect(saved.board.options).toEqual({
      "blockr.core": { n_rows: { value: 50, version: 1 } },
      "blockr.dock": { view_tabs: { value: true, version: 1 } },
    });

    // An app without blockr.dock drops the value, and names the package in a
    // record of its own and in the board option's record.
    const dropped = await unopened().open(text);
    expect(dropped).toEqual([
      { about: { package: "blockr.dock", version: "0.2.1" }, package: "blockr.dock" },
      { about: { option: viewTabs }, package: "blockr.dock" },
    ]);
  });
});

describe("migrations", () => {
  // Whether the package and the id given name the dock's plugin class, or the
  // head block's class, as R's reply and a JSON board name a class.
  const isDock = (cls: { readonly package: string; readonly id: string }): boolean =>
    cls.package === dock.id.package && cls.id === dock.id.id;
  const isHead = (cls: { readonly package: string | null; readonly id: string }): boolean =>
    cls.package === HEAD_BLOCK.package && cls.id === HEAD_BLOCK.id;

  // A dock app whose dock plugin class is at version 3 of its state and whose
  // head block class is at version 2 of its state, and whose opening board R
  // wrote at those versions.
  const replied: HelloReply = {
    ...docking,
    plugins: docking.plugins.map((entry) =>
      isDock(entry) ? { package: entry.package, id: entry.id, name: "Dock", version: 3, module: pluginUrl(dock.id) } : entry,
    ),
    block_registry: docking.block_registry.map((entry) => (isHead(entry) ? { ...entry, version: 2 } : entry)),
    board: {
      ...docking.board,
      board: {
        ...docking.board.board,
        plugins: Object.fromEntries(
          Object.entries(docking.board.board.plugins).map(([pkg, byId]) => [
            pkg,
            Object.fromEntries(
              Object.entries(byId).map(([cls, plugin]) => [
                cls,
                isDock({ package: pkg, id: cls }) ? { ...plugin, version: 3 } : plugin,
              ]),
            ),
          ]),
        ),
        blocks: Object.fromEntries(
          Object.entries(docking.board.board.blocks).map(([id, block]) => [
            id,
            isHead(block.registry_id) ? { ...block, version: 2 } : block,
          ]),
        ),
      },
    },
  };

  // The dock's plugin class, whose versions before 3 kept the panels of a view
  // under `layout`.
  const migrating: PluginClass = {
    ...dock,
    state: {
      ...dock.state,
      migrate(state, version) {
        const { views } = state as { readonly views: Readonly<Record<string, { layout?: string[] }>> };
        if (version >= 3) return state;
        return {
          views: Object.fromEntries(
            Object.entries(views).map(([id, view]) => [id, { panels: view.layout ?? [] }]),
          ),
        };
      },
    },
  };

  // A board of the dock app that the dock's version 2 and the head block's
  // version 1 saved, when the head block kept its n as a string.
  const old = file(
    {
      plugins: { "blockr.dock": { dock_plugin: { views: { main: { layout: ["a", "b"] } } } } },
      blocks: {
        a: {
          registry_id: DATASET_BLOCK,
          state: { dataset: "mtcars", package: "datasets" },
          name: "Cars",
          locked: null,
        },
        b: { ...head(), state: { n: "6", direction: "head" } },
      },
    },
    undefined,
    undefined,
    { "blockr.dock": { dock_plugin: 2 } },
  );

  function store(head?: Migration, def: PluginClass = migrating): Store {
    return unopened(
      (store) => {
        store.plugins.register(def);
        store.plugins.register(dag);
        store.plugins.register(noted);
      },
      replied,
      head === undefined ? new Map() : new Map([[HEAD_BLOCK, head]]),
    );
  }

  test("migrates what a JSON board holds of an older version, by the version it records", async () => {
    const head = vi.fn<Migration>((state) => ({ ...state, n: Number(state.n) }));
    const opening = store(head);
    const dropped = await opening.open(old);

    expect(head).toHaveBeenCalledOnce();
    expect(head.mock.calls[0]?.[1]).toBe(1);
    expect(Object.isFrozen(head.mock.calls[0]?.[0])).toBe(true);

    const board = opening.board();
    expect(dockViews(board)).toEqual({ main: { panels: ["a", "b"] } });
    expect(board.blocks.b?.state).toEqual({ n: 6, direction: "head" });
    expect(dropped).toEqual([]);

    // The board saves at today's versions, with the DAG of the opening board.
    const saved = opening.jsonBoard();
    expect(recordedVersions(saved)).toEqual({ "blockr.dock": { dock_plugin: 3 }, "blockr.dag": { dag_plugin: 1 } });
    expect(saved.board.blocks.b?.version).toBe(2);
    expect(saved.board.blocks.a?.version).toBe(1);
  });

  test("reads a JSON board of an older version migrated, as it would open it, holding nothing", async () => {
    const head = vi.fn<Migration>((state) => ({ ...state, n: Number(state.n) }));
    const reading = store(head);
    const { board, dropped } = await reading.read(old);

    expect(head).toHaveBeenCalledOnce();
    expect(dockViews(board)).toEqual({ main: { panels: ["a", "b"] } });
    expect(board.blocks.b?.state).toEqual({ n: 6, direction: "head" });
    expect(dropped).toEqual([]);
    expect(reading.hasBoard()).toBe(false);

    const failing = store(() => {
      throw new Error("The n is unreadable.");
    });
    const failure = 'The migration of the block class "head_block of blockr.core" failed: The n is unreadable.';
    const reported = logged();
    await expect(failing.read(old)).rejects.toThrow(failure);
    reported.restore();
    expect(reported.errors().map((line) => line.message)).toEqual([failure]);
  });

  test("migrates a plugin's state, given frozen, by the version that the app's plugin of its class carries, and keeps the state of a class without a migration", async () => {
    const migrate = vi.fn((state: Json, version: number): Json => {
      const { notes } = state as unknown as NotesState;
      if (version >= 2) return state;
      return { notes: Object.fromEntries(Object.entries(notes).map(([id, note]) => [id, note.toUpperCase()])) };
    });
    const opening = unopened(
      (store) => {
        store.plugins.register({ ...noted, state: { ...noted.state, migrate } });
        dockClasses(store);
      },
      withPlugins(plugin(noted, "Notes", { notes: {} }), replied, { "blockr.notes": { notes_plugin: 2 } }),
    );
    await opening.open(
      file(
        {
          plugins: {
            "blockr.notes": { notes_plugin: { notes: { a: "check", b: "done" } } },
            "blockr.dock": { dock_plugin: { views: { main: { panels: [] } } } },
          },
        },
        undefined,
        undefined,
        { "blockr.notes": { notes_plugin: 1 }, "blockr.dock": { dock_plugin: 1 } },
      ),
    );

    expect(migrate).toHaveBeenCalledOnce();
    expect(migrate.mock.calls[0]?.[1]).toBe(1);
    expect(Object.isFrozen(migrate.mock.calls[0]?.[0])).toBe(true);
    expect(pluginNotes(opening.board())).toEqual({ a: "CHECK", b: "DONE" });
    // The dock's class has no migration, so the dock keeps the state that the
    // board records at version 1, below the version 3 that R gives.
    expect(dockViews(opening.board())).toEqual({ main: { panels: [] } });
  });

  test("runs no migration of what a JSON board holds at today's version", async () => {
    const head = vi.fn<Migration>((state) => state);
    const viaR = store();
    await viaR.open();
    await store(head).open(viaR.save());
    expect(head).not.toHaveBeenCalled();
  });

  test("refuses to open a board that a migration fails on, logging what the migration threw at error and naming its class, or that holds a version above today's", async () => {
    const unreadable = new Error("The n is unreadable.");
    const opening = store(() => {
      throw unreadable;
    });
    const blockFailure = 'The migration of the block class "head_block of blockr.core" failed: The n is unreadable.';
    const reported = logged();
    await expect(opening.open(old)).rejects.toThrow(blockFailure);

    const layout = new Error("The layout is unreadable.");
    const failing = store(undefined, {
      ...dock,
      state: {
        ...dock.state,
        migrate: () => {
          throw layout;
        },
      },
    });
    const pluginFailure = 'The migration of the plugin class "dock_plugin of blockr.dock" failed: The layout is unreadable.';
    await expect(failing.open(old)).rejects.toThrow(pluginFailure);
    reported.restore();
    expect(reported.lines().map((line) => [line.level, line.message, line.error?.cause, line.attributes])).toEqual([
      ["error", blockFailure, unreadable, { "blockr.block.registry_id": "head_block", "blockr.block.package": "blockr.core" }],
      ["error", pluginFailure, layout, { "blockr.plugin.class_id": "dock_plugin", "blockr.plugin.package": "blockr.dock" }],
    ]);

    const newer = file(
      { plugins: { "blockr.dock": { dock_plugin: { views: { main: { panels: ["a", "b"] } } } } } },
      undefined,
      undefined,
      { "blockr.dock": { dock_plugin: 4 } },
    );
    await expect(store().open(newer)).rejects.toThrow(
      'The board records version 4 of the plugin class "dock_plugin of blockr.dock", while R gives version 3.',
    );
  });

  test("refuses a board whose block's state fails the schema of its class once migrated, or that no migration converts", async () => {
    const failure = 'The state of the block "b" fails its schema at /n: Instance type "string" is invalid. Expected "integer".';
    await expect(store().open(old)).rejects.toThrow(failure);
    await expect(store((state) => ({ ...state, direction: "tail" })).open(old)).rejects.toThrow(failure);
  });

  test("refuses a JSON board without the versions it records", async () => {
    const opening = store();
    const json = JSON.parse(old) as { board: Record<string, unknown> };
    // A plugin's state without its version, one at a version below 1, one of a
    // plugin that the app does not run, which the board refuses before the
    // store drops it, and a class's state and version held by the class alone,
    // whose entries read as the plugins of a package by that name.
    await expect(
      opening.open(
        JSON.stringify({
          ...json,
          board: {
            ...json.board,
            plugins: {
              "blockr.dock": { dock_plugin: { views: { main: { panels: ["a", "b"] } } } },
              "blockr.dag": { dag_plugin: { state: { positions: {} }, version: 0 } },
              "blockr.md": { md_plugin: { state: { content: "" } } },
              mine_plugin: { state: {}, version: 1 },
            },
          },
        }),
      ),
    ).rejects.toThrow(
      [
        'The plugin "dock_plugin" of blockr.dock is recorded as no state with the version of its class\'s state.',
        'The plugin "dag_plugin" of blockr.dag is recorded as no state with the version of its class\'s state.',
        'The plugin "md_plugin" of blockr.md is recorded as no state with the version of its class\'s state.',
        'The plugin "state" of mine_plugin is recorded as no state with the version of its class\'s state.',
        'The plugin "version" of mine_plugin is recorded as no state with the version of its class\'s state.',
      ].join("\n- "),
    );
    await expect(
      opening.open(file({ blocks: { a: { ...head(), version: "1" } as unknown as Block } })),
    ).rejects.toThrow('The block "a" records no version of its class\'s state.');
    // A block names its class by the class's package and id, not by one string.
    await expect(
      opening.open(file({ blocks: { a: { ...head(), registry_id: "blockr.core-head_block" } as unknown as Block } })),
    ).rejects.toThrow(
      'The block "a" names its class by "blockr.core-head_block", where it names a package, or null, and an id, as { "package": "blockr.core", "id": "head_block" }.',
    );
    // A board option's value is recorded under the package that lists the
    // board option and then under its id, with the version of its shape, but
    // not left out. A value recorded under its id alone, as before a board
    // option was named by its package too, reads as the board options of a
    // package by that name, and one that is no object as no such board
    // options.
    await expect(
      opening.open(
        JSON.stringify({
          ...json,
          board: {
            ...json.board,
            options: {
              "blockr.core": { n_rows: 50, zoom: { value: 1 } },
              "blockr.test": { seed: { value: 1, version: 1 } },
              tabs: { value: true, version: 1 },
              gap: 4,
            },
          },
        }),
      ),
    ).rejects.toThrow(
      [
        'The board option "n_rows" of blockr.core is recorded as no value with the version of its shape.',
        'The board option "zoom" of blockr.core is recorded as no value with the version of its shape.',
        'The board option "value" of tabs is recorded as no value with the version of its shape.',
        'The board option "version" of tabs is recorded as no value with the version of its shape.',
        'The board holds board options under "gap", where it holds the board options of a package by their ids.',
      ].join("\n- "),
    );
    await expect(
      opening.open(JSON.stringify({ ...json, board: { ...json.board, links: [], plugins: null } })),
    ).rejects.toThrow("The board holds its links and plugins in no object by id.");
  });
});

describe("migrating board option values", () => {
  // A board option whose versions before 2 held its value as a string.
  const fromString = (value: Json, version: number): Json => (version < 2 ? Number(value) : value);
  const seed: Option = {
    id: SEED,
    label: "Seed",
    category: "Board options",
    schema: { type: "integer" },
    default: 0,
    ui: noUi,
    migrate: fromString,
  };

  // A core app whose package gives the seed version 2 of its value.
  const replied: HelloReply = withOptions([SEED], hello, { "blockr.test": { seed: 2 } });

  // The versions that a board records of the seed's value.
  const recorded = (version: number) => ({ "blockr.test": { seed: version } });

  function store(option: Option = seed): Store {
    return unopened((store) => store.options.register(option), replied);
  }

  test("migrates a value of an older version by the board option's migrate, and saves it at today's", async () => {
    const migrate = vi.fn(fromString);
    const opening = store({ ...seed, migrate });
    await opening.open(
      file({ options: { "blockr.test": { seed: "42" }, "blockr.core": { n_rows: 50 } } }, undefined, recorded(1)),
    );

    expect(migrate).toHaveBeenCalledOnce();
    expect(migrate.mock.calls[0]).toEqual(["42", 1]);
    expect(opening.board().options).toEqual({ "blockr.test": { seed: 42 }, "blockr.core": { n_rows: 50 } });

    const saved = opening.jsonBoard();
    expect(saved.board.options).toEqual({
      "blockr.test": { seed: { value: 42, version: 2 } },
      "blockr.core": { n_rows: { value: 50, version: 1 } },
    });
  });

  test("drops a value of a board option that keeps its value with the user before it migrates the board, so that no migration runs for it", async () => {
    const migrate = vi.fn(fromString);
    const opening = store({ ...seed, scope: "user", migrate });
    const dropped = await opening.open(
      file({ options: { "blockr.test": { seed: "42" }, "blockr.core": { n_rows: 50 } } }, undefined, recorded(1)),
    );

    expect(migrate).not.toHaveBeenCalled();
    expect(dropped).toEqual([{ about: { option: SEED, scope: "user" }, package: "blockr.test" }]);
    expect(opening.board().options).toEqual({ "blockr.core": { n_rows: 50 } });
  });

  test("keeps a value without a migration, and refuses a board whose value then fails its schema, as one that a migration returns", async () => {
    const opening = store({ ...seed, migrate: undefined });
    await opening.open(file({ options: { "blockr.test": { seed: 7 } } }, undefined, recorded(1)));
    expect(opening.board().options).toEqual({ "blockr.test": { seed: 7 } });

    const unfit = store({ ...seed, migrate: undefined });
    await expect(unfit.open(file({ options: { "blockr.test": { seed: "seven" } } }, undefined, recorded(1)))).rejects.toThrow(
      'The value of the board option "seed of blockr.test" fails its schema: Instance type "string" is invalid. Expected "integer".',
    );
    expect(unfit.hasBoard()).toBe(false);

    const halved = store({ ...seed, migrate: (value) => Number(value) / 2 });
    await expect(halved.open(file({ options: { "blockr.test": { seed: "7" } } }, undefined, recorded(1)))).rejects.toThrow(
      'The value of the board option "seed of blockr.test" fails its schema: Instance type "number" is invalid. Expected "integer".',
    );
  });

  test("refuses a board that holds a value above today's version, or that a migration fails on, logging what the migration threw at error and naming the board option", async () => {
    const opening = store();
    await expect(
      opening.open(file({ options: { "blockr.test": { seed: 1 } } }, undefined, recorded(3))),
    ).rejects.toThrow('The board records version 3 of the value of the board option "seed of blockr.test", while R gives version 2.');

    const unreadable = new Error("The seed is unreadable.");
    const failing = store({
      ...seed,
      migrate: () => {
        throw unreadable;
      },
    });
    const failure = 'The migration of the board option "seed of blockr.test" failed: The seed is unreadable.';
    const reported = logged();
    await expect(
      failing.open(file({ options: { "blockr.test": { seed: "x" } } }, undefined, recorded(1))),
    ).rejects.toThrow(failure);
    reported.restore();
    expect(reported.lines().map((line) => [line.level, line.message, line.error?.cause, line.attributes])).toEqual([
      ["error", failure, unreadable, { "blockr.option.id": "seed", "blockr.option.package": "blockr.test" }],
    ]);

    const empty = store({ ...seed, migrate: () => undefined as unknown as Json });
    await expect(
      empty.open(file({ options: { "blockr.test": { seed: "x" } } }, undefined, recorded(1))),
    ).rejects.toThrow('The migration of the board option "seed of blockr.test" returned nothing.');
  });

  test("takes a board option that R gives no version as at version 1", async () => {
    const opening = unopened((store) => store.options.register(seed));
    await expect(
      opening.open(file({ options: { "blockr.test": { seed: 1 } } }, undefined, recorded(2))),
    ).rejects.toThrow('The board records version 2 of the value of the board option "seed of blockr.test", while R gives version 1.');
  });
});

describe("applying a delta", () => {
  test("commits a delta, sharing with the old board what it did not change, and announces it", async () => {
    const store = await opened();
    const before = store.board();
    const seen = changes(store);
    let during: Board | undefined;
    store.subscribe(() => {
      during = store.board();
    });

    const delta: Delta = {
      blocks: { add: { g: head(3) } },
      links: { add: { dg: { from: "d", to: "g", input: "data" } } },
    };
    store.apply(delta);
    const after = store.board();

    expect(after).not.toBe(before);
    expect(after.blocks.a).toBe(before.blocks.a);
    expect(after.stacks).toBe(before.stacks);
    expect(after.options).toBe(before.options);
    expect(after.plugins).toBe(before.plugins);
    expect(Object.keys(after.blocks).at(-1)).toBe("g");
    expect(after.links.dg).toEqual({ from: "d", to: "g", input: "data" });
    expect(seen).toEqual([{ delta, origin: "user" }]);
    expect(during).toBe(after);
    expect(store.board()).toBe(store.board());
  });

  test("names the origin that it is given", async () => {
    const store = await opened();
    const seen = changes(store);
    store.apply({ name: "Renamed" }, "assistant");
    expect(seen).toEqual([{ delta: { name: "Renamed" }, origin: "assistant" }]);
  });

  test("removes a removed block's links and its place in its stack in the same delta", async () => {
    const store = await opened();
    const seen = changes(store);
    store.apply({ blocks: { rm: ["b"] } });

    expect(seen).toEqual([
      {
        delta: {
          blocks: { rm: ["b"] },
          links: { rm: ["ab", "bc", "be"] },
          stacks: { mod: { s1: { blocks: ["a"] } } },
        },
        origin: "user",
      },
    ]);
    const board = store.board();
    expect(Object.keys(board.blocks)).toEqual(["a", "c", "d", "e", "f"]);
    expect(Object.values(board.links).some((link) => link.from === "b" || link.to === "b")).toBe(false);
    expect(board.stacks.s1?.blocks).toEqual(["a"]);
  });

  test("expands a delta through the update of each plugin's class, and one undo takes all of it back", async () => {
    const store = await docked();
    const before = store.board();
    const seen = changes(store);

    store.apply({ blocks: { rm: ["b"] } });
    expect(seen[0]).toMatchObject({
      delta: {
        patches: [
          { op: "remove", path: "/plugins/blockr.dock/dock_plugin/views/main/panels/1" },
          { op: "remove", path: "/plugins/blockr.dag/dag_plugin/positions/b" },
        ],
      },
    });
    expect(dockViews(store.board())).toEqual({ main: { panels: ["a"] } });
    expect(dagPositions(store.board())).toEqual({ a: { x: 0, y: 0 } });

    store.undo();
    expect(store.board()).toEqual(before);
    expect(Object.keys(store.board().links)).toEqual(Object.keys(before.links));
  });

  test("runs the update of the class of each plugin whose state the board holds, with the id of the class", async () => {
    const update = vi.fn<Update>((delta, board, id) => noted.state.update(delta, board, id));
    const untouched = vi.fn<Update>(() => []);
    const store = await opened(
      (store) => {
        store.plugins.register(dock);
        store.plugins.register({ ...noted, state: { ...noted.state, update } });
        store.plugins.register({ ...dag, state: { ...dag.state, update: untouched } });
      },
      withPlugins({
        ...plugin(dock, "Dock", { views: { main: { panels: ["a", "b"] } } }),
        ...plugin(noted, "Notes", { notes: { a: "Raw", b: "First rows" } }),
      }),
    );

    store.apply({ blocks: { rm: ["b"] } });
    expect(dockViews(store.board())).toEqual({ main: { panels: ["a"] } });
    expect(pluginNotes(store.board())).toEqual({ a: "Raw" });
    // Each round calls it with the id of its class, which names its plugin,
    // and the board holds no state for the DAG, which the app does not run.
    expect(new Set(update.mock.calls.map(([, , id]) => id))).toEqual(new Set([noted.id]));
    expect(untouched).not.toHaveBeenCalled();
  });

  test("leaves out what an update returns at a path that the delta's own patches change", async () => {
    // A class that notes every block added, in place of a note the delta gives.
    const store = await opened(
      (store) => {
        store.plugins.register({
          ...noted,
          state: {
            ...noted.state,
            update: (delta, _board, id) =>
              Object.keys(delta.blocks?.add ?? {}).map((block) => ({
                op: "add",
                path: `${statePath(id)}/notes/${block}`,
                value: "New",
              })),
          },
        });
      },
      withPlugins(plugin(noted, "Notes", { notes: {} })),
    );

    store.apply({
      blocks: { add: { g: head(3), h: head(4) } },
      patches: [{ op: "add", path: "/plugins/blockr.notes/notes_plugin/notes/g", value: "Pasted" }],
    });
    expect(pluginNotes(store.board())).toEqual({ g: "Pasted", h: "New" });
  });

  // The dock's class, with an update that puts a panel for each block that a
  // delta adds into the main view, at the place given.
  // It skips a block whose panel the delta's own patches add already.
  function placing(at: string): (store: Store) => void {
    return (store) => {
      store.plugins.register({
        ...dock,
        state: {
          ...dock.state,
          update(delta, _board, id) {
            const placed = new Set((delta.patches ?? []).map(({ value }) => value));
            return Object.keys(delta.blocks?.add ?? {})
              .filter((block) => !placed.has(block))
              .map((block) => ({ op: "add", path: `${statePath(id)}/views/main/panels/${at}`, value: block }));
          },
        },
      });
    };
  }

  // The reply to `hello` of an app that runs the dock beside core's plugins,
  // and whose opening board holds the dock's state alone, with a view of the
  // panels of a and b.
  const dockOnly = withPlugins(plugin(dock, "Dock", { views: { main: { panels: ["a", "b"] } } }));

  test.each([
    ["at its end", "-", ["a", "b", "g", "h"]],
    ["at an index", "0", ["h", "g", "a", "b"]],
  ])("keeps what an update adds to an array %s, which names no element, where the delta's own patches add there too", async (_, at, expected) => {
    const store = await opened(placing(at), dockOnly);

    store.apply({
      blocks: { add: { g: head(3), h: head(4) } },
      patches: [{ op: "add", path: `/plugins/blockr.dock/dock_plugin/views/main/panels/${at}`, value: "g" }],
    });
    expect(dockViews(store.board())).toEqual({ main: { panels: expected } });

    store.undo();
    expect(dockViews(store.board())).toEqual({ main: { panels: ["a", "b"] } });
  });

  test("leaves out what an update adds to an array that the delta's own patches set as a whole", async () => {
    const store = await opened(placing("-"), dockOnly);

    store.apply({
      blocks: { add: { g: head(3), h: head(4) } },
      patches: [{ op: "replace", path: "/plugins/blockr.dock/dock_plugin/views/main/panels", value: ["g"] }],
    });
    expect(dockViews(store.board())).toEqual({ main: { panels: ["g"] } });
  });

  test("rejects a delta that keeps expanding, naming the plugins whose updates kept adding", async () => {
    const counting: PluginClass = {
      id: interned("test.pkg", "count_plugin"),
      state: {
        schema: { type: "object", properties: { count: { type: "integer" } } },
        default: { count: 0 },
        update(delta, _board, id) {
          const path = `${statePath(id)}/count`;
          const last = delta.patches?.filter((patch) => patch.path === path).at(-1);
          return [{ op: "replace", path, value: Number(last?.value ?? 0) + 1 }];
        },
      },
    };
    const store = await opened(
      (store) => store.plugins.register(counting),
      withPlugins(plugin(counting, "Count", { count: 0 })),
    );

    expect(() => {
      store.apply({ name: "Renamed" });
    }).toThrow(new RegExp(`kept expanding after ${String(ROUNDS)} rounds, through the update of the plugin "count_plugin of test\\.pkg"`));
  });

  test("rejects a delta whose update throws, and logs what it threw at error, naming its class", async () => {
    const thrown = new Error("The notes are unreadable.");
    const store = await opened(
      (store) => {
        store.plugins.register({
          ...noted,
          state: {
            ...noted.state,
            update: () => {
              throw thrown;
            },
          },
        });
      },
      withPlugins(plugin(noted, "Notes", { notes: {} })),
    );
    const board = store.board();
    const failure = 'The plugin class "notes_plugin of blockr.notes" failed to update the delta for its plugin: The notes are unreadable.';
    const reported = logged();

    expect(() => {
      store.apply({ name: "Renamed" });
    }).toThrow(failure);
    reported.restore();
    expect(store.board()).toBe(board);
    expect(reported.lines().map((line) => [line.level, line.message, line.error?.cause, line.attributes])).toEqual([
      ["error", failure, thrown, { "blockr.plugin.class_id": "notes_plugin", "blockr.plugin.package": "blockr.notes" }],
    ]);
  });

  test("rejects a delta that an update follows with a patch outside the state of the plugin it was called for", async () => {
    const outside = (path: string) =>
      opened(
        (store) => {
          store.plugins.register(dock);
          store.plugins.register({ ...noted, state: { ...noted.state, update: () => [{ op: "replace", path, value: {} }] } });
        },
        withPlugins({ ...plugin(dock, "Dock", { views: {} }), ...plugin(noted, "Notes", { notes: {} }) }),
      );

    // A path at the package of the plugin's class alone is outside its state
    // too.
    for (const path of ["/plugins/blockr.dock/dock_plugin/views", "/plugins/blockr.notes", "/plugins", "/name"]) {
      const store = await outside(path);
      expect(() => {
        store.apply({ name: "Renamed" });
      }).toThrow(
        `The plugin class "notes_plugin of blockr.notes" updated the delta for its plugin with a patch at "${path}", outside that plugin's state.`,
      );
    }
  });

  const refusals: [string, Delta, RegExp][] = [
    ["a link from a block the board lacks", { links: { add: { zb: { from: "z", to: "e", input: "" } } } }, /comes from block "z", which the board lacks/],
    ["a link into an input the class lacks", { links: { add: { ab2: { from: "a", to: "b", input: "x" } } } }, /feeds the input "x" of block "b", whose class has no such input/],
    ["a second link into a fixed input", { links: { add: { db: { from: "d", to: "b", input: "data" } } } }, /input "data" of block "b" takes the links "ab" and "db", where it takes one/],
    ["a cycle", { links: { rm: ["ad"], add: { ed: { from: "e", to: "d", input: "data" } } } }, /links form a cycle through the blocks/],
    ["a stack holding a block the board lacks", { stacks: { add: { s2: { name: "More", blocks: ["z"], color: null } } } }, /stack "s2" holds block "z", which the board lacks/],
    ["a block in two stacks", { stacks: { add: { s2: { name: "More", blocks: ["a"], color: null } } } }, /block "a" sits in the stacks "s1" and "s2", where it sits in one/],
    ["a board option value its schema refuses", { options: { set: [{ id: N_ROWS, value: -1 }] } }, /value of the board option "n_rows of blockr\.core" fails its schema: -1 is less than 1\./],
    ["a block's state that its class's schema refuses", { blocks: { mod: { b: { state: { n: -1 } } } } }, /state of the block "b" fails its schema at \/n: -1 is less than 0\./],
    ["unsetting a state arg that its class's schema requires", { blocks: { mod: { b: { unset: ["direction"] } } } }, /state of the block "b" fails its schema: Instance does not have required property "direction"\./],
    ["a block whose state its class's schema refuses", { blocks: { add: { g: { ...head(), state: { n: 1, size: 2 } } } } }, /state of the block "g" fails its schema/],
    ["a value of a board option no package registered", { options: { set: [{ id: interned("blockr.core", "nope"), value: 1 }] } }, /board option "nope of blockr\.core", which no package registered/],
    ["a value of a board option of a package that registers none of that id, where another package does", { options: { set: [{ id: interned("blockr.test", "n_rows"), value: 5 }] } }, /board option "n_rows of blockr\.test", which no package registered/],
    ["board option values by package and then by id", { options: { set: { "blockr.core": { n_rows: 5 } } } } as unknown as Delta, /sets board option values as \{"blockr\.core":\{"n_rows":5\}\}, where it gives a list of them, each as \{ id: \{ package: "blockr\.core", id: "n_rows" \}, value: 50 \}\./],
    ["a board option value by its id alone", { options: { set: [{ id: "n_rows", value: 5 }] } } as unknown as Delta, /sets a board option value that it gives as \{"id":"n_rows","value":5\}, where it gives the board option's id and the value/],
    ["a board option value without its value", { options: { set: [{ id: N_ROWS }] } } as unknown as Delta, /sets a board option value that it gives as \{"id":\{"package":"blockr\.core","id":"n_rows"\}\}, where it gives the board option's id and the value/],
    ["setting one board option twice", { options: { set: [{ id: N_ROWS, value: 5 }, { id: N_ROWS, value: 6 }] } }, /sets the board option "n_rows of blockr\.core" twice/],
    ["the board options to remove, given as no list", { options: { unset: N_ROWS } } as unknown as Delta, /names the board options whose values it removes as \{"package":"blockr\.core","id":"n_rows"\}, where it gives a list of them, each as \{ package: "blockr\.core", id: "n_rows" \}\./],
    ["removing a board option that it names by its id alone", { options: { unset: ["n_rows"] } } as unknown as Delta, /removes the value of a board option that it names by "n_rows", where it names one by its id/],
    ["a block of a class the block registry lacks", { blocks: { add: { g: { ...head(), registry_id: interned("blockr.foo", "bar") } } } }, /class "bar of blockr\.foo", which the block registry lacks/],
    ["a block whose registry id holds no package and id", { blocks: { add: { g: { ...head(), registry_id: "blockr.core-head_block" } } } } as unknown as Delta, /block "g" has no registry id as its registry_id/],
    ["an id made of digits alone", { blocks: { add: { 7: head() } } }, /block id "7" is empty or made of digits alone/],
    ["removing a block the board lacks", { blocks: { rm: ["z"] } }, /board holds no block "z" to remove/],
    ["adding a block the board holds", { blocks: { add: { a: head() } } }, /board holds block "a" already/],
    ["changing a block the board lacks", { blocks: { mod: { z: { name: "Z" } } } }, /board holds no block "z" to change/],
    ["setting and unsetting one state arg", { blocks: { mod: { b: { state: { n: 1 }, unset: ["n"] } } } }, /both sets and unsets "n"/],
    ["setting and unsetting one board option", { options: { set: [{ id: N_ROWS, value: 5 }], unset: [N_ROWS] } }, /both sets and unsets the board option "n_rows of blockr\.core"/],
    ["a patch of a plugin's state that the board lacks", { patches: [{ op: "add", path: "/plugins/blockr.dag/dag_plugin/positions/a", value: {} }] }, /The patch 1, add at "\/plugins\/blockr\.dag\/dag_plugin\/positions\/a", finds no "blockr\.dag" in "\/plugins"\./],
    ["a patch of core's properties", { patches: [{ op: "replace", path: "/name", value: "Renamed" }] }, /The patch 1, replace at "\/name", changes "name", where a patch changes the state of the board's plugins alone\./],
    ["a patch of the board's plugins as a whole", { patches: [{ op: "replace", path: "/plugins", value: {} }] }, /changes the board's plugins as a whole, where a patch changes the state of one plugin/],
    ["a patch of the plugins of a package as a whole", { patches: [{ op: "replace", path: "/plugins/blockr.dag", value: {} }] }, /The patch 1, replace at "\/plugins\/blockr\.dag", changes the plugins of blockr\.dag as a whole, where a patch changes the state of one plugin\./],
    ["a patch below an id that joins a package and a class's id", { patches: [{ op: "add", path: "/plugins/blockr.dag-dag_plugin/positions/a", value: {} }] }, /The patch 1, add at "\/plugins\/blockr\.dag-dag_plugin\/positions\/a", finds no "blockr\.dag-dag_plugin" in "\/plugins"\./],
    ["a patch that names a package by an empty name", { patches: [{ op: "add", path: "/plugins//dag_plugin/positions/a", value: {} }] }, /The patch 1, add at "\/plugins\/\/dag_plugin\/positions\/a", names a package by an empty name\./],
    ["a patch that names a plugin by an empty id", { patches: [{ op: "replace", path: "/plugins/blockr.dag/", value: {} }] }, /The patch 1, replace at "\/plugins\/blockr\.dag\/", names a plugin of blockr\.dag by an empty id\./],
    ["adding what the board holds for a plugin", { patches: [{ op: "add", path: "/plugins/blockr.dag/dag_plugin", value: { positions: {} } }] }, /The patch 1, add at "\/plugins\/blockr\.dag\/dag_plugin", adds what the board holds for the plugin "dag_plugin of blockr\.dag", where a patch changes a plugin's state alone, since the app sets the plugins that run\./],
    ["removing what the board holds for a plugin", { patches: [{ op: "remove", path: "/plugins/blockr.dag/dag_plugin" }] }, /The patch 1, remove at "\/plugins\/blockr\.dag\/dag_plugin", removes what the board holds for the plugin "dag_plugin of blockr\.dag"/],
    ["a patch that is no patch", { patches: [{ op: "move", path: "views" }] } as unknown as Delta, /The patch 1 has the op "move", where it takes "add", "remove" or "replace", has the path "views", which is no JSON Pointer below the board's root\./],
    ["a block that is no block", { blocks: { add: { g: { ...head(), name: 3 } } } } as unknown as Delta, /block "g" has no string as its name/],
    ["a link holding more than core keeps", { links: { add: { dg: { from: "d", to: "f", input: "data", color: "red" } } } } as unknown as Delta, /link "dg" holds "color", which core does not keep/],
    ["a stack whose colour is no hex colour", { stacks: { add: { s2: { name: "More", blocks: [], color: "red" } } } }, /stack "s2" has the colour "red", which is no hex colour of six digits, such as "#66c2a5"\./],
    ["a stack whose colour is a hex colour in short", { stacks: { add: { s2: { name: "More", blocks: [], color: "#fc8" } } } }, /stack "s2" has the colour "#fc8", which is no hex colour of six digits/],
    ["a stack whose colour is no string", { stacks: { mod: { s1: { color: 1 } } } } as unknown as Delta, /stack "s1" has no string or null as its color/],
    ["a stack without a colour", { stacks: { add: { s2: { name: "More", blocks: [] } } } } as unknown as Delta, /stack "s2" has no string or null as its color/],
  ];

  test.each(refusals)("rejects %s, changing nothing", async (_, delta, failure) => {
    const store = await opened();
    const board = store.board();
    const seen = changes(store);

    expect(() => {
      store.apply(delta);
    }).toThrow(failure);
    expect(store.board()).toBe(board);
    expect(seen).toEqual([]);
    expect(store.canUndo()).toBe(false);
  });

  test("names each input that takes more than one link once, with its links in their order, for several inputs of one block and inputs of several blocks", async () => {
    const store = await opened();
    let refusal: unknown;
    try {
      store.apply({
        links: {
          add: {
            dcx: { from: "d", to: "c", input: "x" },
            db: { from: "d", to: "b", input: "data" },
            dcy: { from: "d", to: "c", input: "y" },
            ecy: { from: "e", to: "c", input: "y" },
          },
        },
      });
    } catch (error) {
      refusal = error;
    }
    expect(refusal).toBeInstanceOf(StoreError);
    expect((refusal as StoreError).failures).toEqual([
      'The input "data" of block "b" takes the links "ab" and "db", where it takes one.',
      'The input "x" of block "c" takes the links "ac" and "dcx", where it takes one.',
      'The input "y" of block "c" takes the links "bc", "dcy" and "ecy", where it takes one.',
    ]);
  });

  test("checks the state of a plugin that a patch changes against its class's schema, and applies no patch that does not find its path", async () => {
    const store = await docked();
    const board = store.board();

    expect(() => {
      store.apply({ patches: [{ op: "add", path: "/plugins/blockr.dag/dag_plugin/positions/c", value: { x: "left", y: 0 } }] });
    }).toThrow(/The state of the plugin "dag_plugin of blockr\.dag" fails its schema at \/positions\/c\/x: Instance type "string" is invalid\. Expected "number"\./);
    expect(() => {
      store.apply({ patches: [{ op: "replace", path: "/plugins/blockr.dock/dock_plugin/views/side/panels", value: [] }] });
    }).toThrow(
      'The patch 1, replace at "/plugins/blockr.dock/dock_plugin/views/side/panels", finds no "side" in "/plugins/blockr.dock/dock_plugin/views".',
    );
    expect(() => {
      store.apply({ patches: [{ op: "replace", path: "/plugins/blockr.dock/dock_plugin", value: { views: [] } }] });
    }).toThrow(/The state of the plugin "dock_plugin of blockr\.dock" fails its schema at \/views/);
    expect(store.board()).toBe(board);
  });

  test("applies patches in their order, after core's parts", async () => {
    const store = await docked();

    store.apply({
      blocks: { add: { g: head(3) } },
      patches: [
        { op: "add", path: "/plugins/blockr.dock/dock_plugin/views/side", value: { panels: [] } },
        { op: "add", path: "/plugins/blockr.dock/dock_plugin/views/side/panels/-", value: "g" },
        { op: "add", path: "/plugins/blockr.dock/dock_plugin/views/side/panels/0", value: "a" },
        { op: "replace", path: "/plugins/blockr.dock/dock_plugin/views/main/panels/1", value: "g" },
      ],
    });
    expect(dockViews(store.board())).toEqual({
      main: { panels: ["a", "g"] },
      side: { panels: ["a", "g"] },
    });
  });

  test("refuses a patch that adds or removes what the board holds for a plugin, and replaces a plugin's state as a whole, which undo takes back", async () => {
    const store = await docked((store) => store.plugins.register(noted));
    const board = store.board();

    // Each patch, with how the store names the plugin at its path.
    const patches: [Patch, string][] = [
      [{ op: "add", path: "/plugins/blockr.notes/notes_plugin", value: { notes: {} } }, "notes_plugin of blockr.notes"],
      [{ op: "remove", path: "/plugins/blockr.dock/dock_plugin" }, "dock_plugin of blockr.dock"],
    ];
    for (const [patch, plugin] of patches) {
      expect(() => {
        store.apply({ patches: [patch] });
      }).toThrow(
        `The patch 1, ${patch.op} at "${patch.path}", ${patch.op === "add" ? "adds" : "removes"} what the board holds for the plugin "${plugin}", where a patch changes a plugin's state alone, since the app sets the plugins that run.`,
      );
    }
    expect(store.board()).toBe(board);

    store.apply({ patches: [{ op: "replace", path: "/plugins/blockr.dag/dag_plugin", value: { positions: {} } }] });
    expect(dagPositions(store.board())).toEqual({});
    store.undo();
    expect(store.board()).toEqual(board);
  });

  test("under the board lock takes a patch of a plugin's state, which the plugin locks itself", async () => {
    const locked: HelloReply = { ...docking, lock: { board: true, load: false } };
    const store = await opened(dockClasses, locked);

    store.apply({ patches: [{ op: "replace", path: "/plugins/blockr.dag/dag_plugin/positions/a", value: { x: 9, y: 9 } }] });
    expect(dagPositions(store.board()).a).toEqual({ x: 9, y: 9 });
    store.apply({ patches: [{ op: "replace", path: "/plugins/blockr.dag/dag_plugin", value: { positions: {} } }] });
    expect(dagPositions(store.board())).toEqual({});
    store.undo();
    expect(dagPositions(store.board()).a).toEqual({ x: 9, y: 9 });
  });

  test("applies several deltas in order as one step, or none of them", async () => {
    const store = await opened();
    const before = store.board();
    const seen = changes(store);

    store.apply([
      { blocks: { add: { g: head(3) } } },
      { links: { add: { dg: { from: "d", to: "g", input: "data" } } } },
    ]);
    expect(seen).toHaveLength(2);
    expect(store.board().links.dg).toBeDefined();

    const after = store.board();
    expect(() => {
      store.apply([
        { blocks: { add: { h: head(3) } } },
        { links: { add: { zh: { from: "z", to: "h", input: "data" } } } },
      ]);
    }).toThrow(/Delta 2: The link "zh" comes from block "z"/);
    expect(store.board()).toBe(after);

    store.undo();
    expect(store.board()).toEqual(before);
    expect(store.canUndo()).toBe(false);
  });

  test("removes before it adds, so a delta may reuse an id it drops, and changes last", async () => {
    const store = await opened();
    store.apply({
      blocks: {
        rm: ["f"],
        add: { f: head(2), g: head(3) },
        mod: { g: { name: "Tail" } },
      },
    });
    expect(store.board().blocks.f).toEqual(head(2));
    expect(store.board().blocks.g?.name).toBe("Tail");
  });

  test("places an added link before the one that `before` names", async () => {
    const store = await opened();
    store.apply({
      blocks: { add: { g: head(3) } },
      links: { add: { ge: { from: "g", to: "e", input: "" } }, before: { ge: "de" } },
    });
    const links = Object.keys(store.board().links);
    expect(links.indexOf("ge")).toBe(links.indexOf("de") - 1);
  });

  test("places an added link where the link that `before` names was, where the same delta removes that link", async () => {
    const store = await opened();
    const order = Object.keys(store.board().links);

    store.apply({
      blocks: { add: { g: head(3) } },
      links: { rm: ["be"], add: { ge: { from: "g", to: "e", input: "" } }, before: { ge: "be" } },
    });
    expect(Object.keys(store.board().links)).toEqual(order.map((id) => (id === "be" ? "ge" : id)));

    store.undo();
    expect(Object.keys(store.board().links)).toEqual(order);

    const last = order.at(-1) ?? "";
    store.apply({
      links: { rm: [last], add: { af: { from: "a", to: "f", input: "data" } }, before: { af: last } },
    });
    expect(Object.keys(store.board().links).at(-1)).toBe("af");
  });

  test("refuses a link to go before one that the board lacks", async () => {
    const store = await opened();
    expect(() => {
      store.apply({ links: { add: { ce: { from: "c", to: "e", input: "" } }, before: { ce: "zz" } } });
    }).toThrow('The board holds no link "zz" for link "ce" to go before.');
  });

  test("moves a link that the board holds before the one that `before` names, keeping its id and its ends, and undo puts it back", async () => {
    const store = await opened();
    const board = store.board();
    const order = Object.keys(board.links);
    const seen = changes(store);

    store.apply({ links: { before: { de: "be" } } });
    expect(Object.keys(store.board().links)).toEqual(["ab", "ac", "bc", "ad", "de", "be", "keen_finch"]);
    expect(store.board().links.de).toBe(board.links.de);
    expect(seen).toEqual([{ delta: { links: { before: { de: "be" } } }, origin: "user" }]);

    store.undo();
    expect(store.board()).toEqual(board);
    expect(Object.keys(store.board().links)).toEqual(order);

    store.redo();
    expect(Object.keys(store.board().links)).toEqual(["ab", "ac", "bc", "ad", "de", "be", "keen_finch"]);
  });

  test("moves a link last for null, and makes no step of a move to where the link is", async () => {
    const store = await opened();
    const order = Object.keys(store.board().links);

    store.apply({ links: { before: { ab: null } } });
    expect(Object.keys(store.board().links)).toEqual([...order.slice(1), "ab"]);
    store.undo();
    expect(Object.keys(store.board().links)).toEqual(order);
    expect(store.canUndo()).toBe(false);

    const board = store.board();
    store.apply({ links: { before: { be: "de", keen_finch: null } } });
    expect(store.board()).toBe(board);
    expect(store.canUndo()).toBe(false);
  });

  test("moves links in the order that `before` names them, and one undo puts each back", async () => {
    const store = await opened();
    const order = Object.keys(store.board().links);

    store.apply({ links: { before: { keen_finch: "ab", ab: null, de: "keen_finch" } } });
    expect(Object.keys(store.board().links)).toEqual(["de", "keen_finch", "ac", "bc", "ad", "be", "ab"]);

    store.undo();
    expect(Object.keys(store.board().links)).toEqual(order);
  });

  test("moves links after the delta's removals and before its additions, so that undo puts every link back in its place", async () => {
    const store = await opened();
    const board = store.board();

    store.apply({
      links: {
        rm: ["bc"],
        before: { ad: null, keen_finch: "be" },
        add: { ce: { from: "c", to: "e", input: "" } },
      },
    });
    expect(Object.keys(store.board().links)).toEqual(["ab", "ac", "keen_finch", "be", "de", "ad", "ce"]);

    store.undo();
    expect(store.board()).toEqual(board);
    expect(Object.keys(store.board().links)).toEqual(Object.keys(board.links));
  });

  test("moves a link into the place of the link that `before` names, where the same delta removes that link", async () => {
    const store = await opened();
    const order = Object.keys(store.board().links);

    store.apply({ links: { rm: ["be"], before: { keen_finch: "be" } } });
    expect(Object.keys(store.board().links)).toEqual(["ab", "ac", "bc", "ad", "keen_finch", "de"]);

    store.undo();
    expect(Object.keys(store.board().links)).toEqual(order);
  });

  test("refuses to move a link that the board lacks, or before one that it lacks", async () => {
    const store = await opened();
    const board = store.board();

    expect(() => {
      store.apply({ links: { before: { zz: "ab" } } });
    }).toThrow('The board holds no link "zz" to move.');
    expect(() => {
      store.apply({ links: { rm: ["ab"], before: { ab: "ac" } } });
    }).toThrow('The board holds no link "ab" to move.');
    expect(() => {
      store.apply({ links: { before: { ab: "zz" } } });
    }).toThrow('The board holds no link "zz" for link "ab" to go before.');
    expect(store.board()).toBe(board);
  });

  test("throws when a subscriber applies a delta", async () => {
    const store = await opened();
    let caught: unknown;
    store.subscribe((change) => {
      if (!("delta" in change)) return;
      try {
        store.apply({ name: "Again" });
      } catch (error) {
        caught = error;
      }
    });
    store.apply({ name: "Renamed" });
    expect(String(caught)).toMatch(/applying or announcing a change/);
    expect(store.board().name).toBe("Renamed");
  });

  test("tells every subscriber of a change though one throws, and logs what it threw", async () => {
    const store = await opened();
    const reported = logged();
    const told: string[] = [];
    const failing = store.subscribe(() => {
      throw new Error("A subscriber failed.");
    });
    const telling = store.subscribe(() => told.push("second"));

    store.apply({ name: "Renamed" });
    reported.restore();
    expect(told).toEqual(["second"]);
    expect(reported.errors().map((line) => [line.package, line.message])).toEqual([["blockr.core", "A subscriber failed."]]);
    expect(reported.errors()[0]?.error).toBeInstanceOf(Error);

    failing();
    telling();
    store.apply({ name: "Again" }, "assistant");
    expect(told).toEqual(["second"]);
  });

  test("applies nothing and keeps no step for no deltas", async () => {
    const store = await opened();
    const board = store.board();
    store.apply([]);
    expect(store.board()).toBe(board);
    expect(store.canUndo()).toBe(false);
  });

  test("makes no step for a delta that changes nothing, and tells no one", async () => {
    const store = await docked();
    const board = store.board();
    const edits = [store.editId({ block: "b" }), store.editId({ plugin: dock.id })];
    const seen = changes(store);

    store.apply(
      [
        { name: "Iris review" },
        { blocks: { mod: { b: { state: { n: 6 }, unset: ["nothing"], name: "Head" } } } },
        { links: { mod: { ab: { input: "data" } } }, stacks: { mod: { s1: { blocks: ["a", "b"] } } } },
        { options: { set: [{ id: N_ROWS, value: 50 }], unset: [interned("blockr.core", "zoom")] } },
        {
          patches: [
            { op: "replace", path: "/plugins/blockr.dock/dock_plugin/views/main/panels/0", value: "a" },
            { op: "add", path: "/plugins/blockr.dock/dock_plugin/views/main", value: { panels: ["a", "b"] } },
          ],
        },
      ],
      "assistant",
    );

    expect(store.board()).toBe(board);
    expect(seen).toEqual([]);
    expect(store.canUndo("assistant")).toBe(false);
    expect([store.editId({ block: "b" }), store.editId({ plugin: dock.id })]).toEqual(edits);
  });

  test("keeps in a step only what it changes, so that its undo sets back nothing else", async () => {
    const store = await opened();

    store.apply({ blocks: { mod: { b: { state: { n: 6, direction: "tail" } } } } });
    store.apply({ blocks: { mod: { b: { state: { n: 10 } } } } }, "assistant");
    store.undo("user");

    expect(store.board().blocks.b?.state).toEqual({ n: 10, direction: "head" });
  });

  test("returns whether the step took an undo step: false for no deltas, for a delta that changes nothing, for one that changes only board option values and for one with undo: false", async () => {
    const store = await opened();

    expect(store.apply({ name: "Renamed" })).toBe(true);
    expect(store.apply([{ options: { set: [{ id: N_ROWS, value: 20 }] } }, { name: "Again" }], "assistant")).toBe(true);
    expect(store.apply([])).toBe(false);
    expect(store.apply({ name: "Again" })).toBe(false);
    expect(store.apply({ options: { set: [{ id: N_ROWS, value: 30 }] } }, "assistant")).toBe(false);
    expect(store.apply({ name: "Seen" }, "user", { undo: false })).toBe(false);
    expect(store.apply([{ options: { set: [{ id: N_ROWS, value: 40 }] } }, { name: "Looked", undo: false }])).toBe(false);

    // The undo list holds the two steps for which apply() returned true.
    expect(store.board().name).toBe("Looked");
    store.undo();
    expect(store.board().name).toBe("Renamed");
    expect(store.canUndo("assistant")).toBe(false);
    store.undo();
    expect(store.board().name).toBe("Iris review");
    expect(store.canUndo()).toBe(false);
  });

  test("returns false for a delta that sets a board option's value and gives a block's state the value it holds, which a subscriber hears with the block's part", async () => {
    const store = await opened();
    const seen = changes(store);

    // Block b holds { n: 6 } on the board of the fixture hello.
    const delta: Delta = { blocks: { mod: { b: { state: { n: 6 } } } }, options: { set: [{ id: N_ROWS, value: 10 }] } };
    expect(store.apply(delta, "assistant")).toBe(false);

    expect(store.board().options["blockr.core"]?.n_rows).toBe(10);
    expect(seen).toEqual([{ delta, origin: "assistant" }]);
    expect(store.canUndo("assistant")).toBe(false);
  });

  test("names each board option whose value a delta sets or removes by its id as core's table holds it, where a caller in plain JS gives a record of its package and its id", async () => {
    const store = await opened();
    const seen = changes(store);

    // The types ask for core's id, which a caller in plain JS may not give.
    const record = (id: string) => ({ package: "blockr.core", id }) as unknown as OptionId;
    store.apply({ options: { set: [{ id: record("dark_mode"), value: "dark" }], unset: [record("n_rows")] } });

    expect(store.board().options).toEqual({ "blockr.core": { dark_mode: "dark" } });
    const change = seen[0];
    const values = change !== undefined && "delta" in change ? change.delta.options : undefined;
    expect(values?.set?.[0]?.id).toBe(DARK_MODE);
    expect(values?.unset?.[0]).toBe(N_ROWS);
  });
});

describe("the afterStep of a plugin's class", () => {
  test("is called once the last delta of a step is in, with the board that the step leaves and the board that it started from, and its patches apply as one more delta of the step, which one undo takes back", async () => {
    const afterStep = vi.fn(placeAdded);
    const store = await placing(afterStep);
    const before = store.board();
    const seen = changes(store);

    store.apply(appended, "assistant");

    expect(afterStep).toHaveBeenCalledTimes(1);
    const [left, startedFrom, id] = afterStep.mock.calls[0] ?? [];
    expect(left?.links.bg).toEqual({ from: "b", to: "g", input: "data" });
    expect(startedFrom).toBe(before);
    expect(id).toBe(dag.id);
    // Block g takes its place by the link from b, which the delta that adds
    // g does not hold.
    expect(dagPositions(store.board()).g).toEqual({ x: 101, y: 1 });
    expect(seen).toHaveLength(3);
    expect(seen[2]).toEqual({
      delta: { patches: [{ op: "add", path: "/plugins/blockr.dag/dag_plugin/positions/g", value: { x: 101, y: 1 } }] },
      origin: "assistant",
    });
    expect(store.editId({ plugin: dag.id })).toBe(store.editId({ block: "g" }));

    store.undo();
    expect(store.board()).toEqual(before);
    expect(store.canUndo()).toBe(false);
  });

  test("gives every class the board that the step's own deltas leave, and applies the patches of all of them as one delta, in the order of the board's plugins", async () => {
    const given: Board[] = [];
    // Notes each block that the step adds.
    const noting: PluginClass = {
      ...noted,
      state: {
        ...noted.state,
        afterStep(board, before, plugin) {
          given.push(board);
          return Object.keys(board.blocks)
            .filter((id) => !Object.hasOwn(before.blocks, id))
            .map((id) => ({ op: "add", path: `${statePath(plugin)}/notes/${id}`, value: "Added" }));
        },
      },
    };
    const store = await placing(
      (board, before, plugin) => {
        given.push(board);
        return placeAdded(board, before, plugin);
      },
      (store) => store.plugins.register(noting),
      withPlugins(plugin(noting, "Notes", { notes: {} }), docking),
    );
    const before = store.board();
    const seen = changes(store);

    store.apply(appended);

    // Each is given the same board, which holds none of the other's patches.
    expect(given).toHaveLength(2);
    expect(given[1]).toBe(given[0]);
    expect(given[0]?.plugins).toBe(before.plugins);
    expect(seen).toHaveLength(3);
    expect(seen[2]).toEqual({
      delta: {
        patches: [
          { op: "add", path: "/plugins/blockr.dag/dag_plugin/positions/g", value: { x: 101, y: 1 } },
          { op: "add", path: "/plugins/blockr.notes/notes_plugin/notes/g", value: "Added" },
        ],
      },
      origin: "user",
    });
    expect(pluginNotes(store.board())).toEqual({ g: "Added" });
  });

  test("has its delta expanded through the update of each plugin's class, as any other delta", async () => {
    // The DAG's class keeps how far right its blocks reach, which its update
    // brings in line with each position that a delta adds, whoever adds it.
    const reaching: PluginClass = {
      ...dag,
      state: {
        ...dag.state,
        afterStep: placeAdded,
        update(delta, board, plugin) {
          const prefix = `${statePath(plugin)}/positions/`;
          const added = (delta.patches ?? []).filter((patch) => patch.op === "add" && patch.path.startsWith(prefix));
          if (added.length === 0) return [];
          const xs = [...Object.values(dagPositions(board)), ...added.map((patch) => patch.value as unknown as Position)];
          return [{ op: "add", path: `${statePath(plugin)}/right`, value: Math.max(...xs.map(({ x }) => x)) }];
        },
      },
    };
    const store = await docked(undefined, reaching);
    const seen = changes(store);

    store.apply(appended);

    expect(pluginState(store.board(), dag.id)).toMatchObject({ right: 101 });
    expect(seen).toHaveLength(3);
    expect(seen[2]).toEqual({
      delta: {
        patches: [
          { op: "add", path: "/plugins/blockr.dag/dag_plugin/positions/g", value: { x: 101, y: 1 } },
          { op: "add", path: "/plugins/blockr.dag/dag_plugin/right", value: 101 },
        ],
      },
      origin: "user",
    });
  });

  test("refuses the whole step where it throws, changing nothing, and logs what it threw at error, naming its class", async () => {
    const thrown = new Error("No room.");
    const store = await placing(() => {
      throw thrown;
    });
    const board = store.board();
    const seen = changes(store);
    const failure = 'The afterStep of the plugin class "dag_plugin of blockr.dag" failed: No room.';
    const reported = logged();

    expect(() => {
      store.apply(appended);
    }).toThrow(failure);
    reported.restore();
    expect(store.board()).toBe(board);
    expect(seen).toEqual([]);
    expect(store.canUndo()).toBe(false);
    expect(reported.lines().map((line) => [line.level, line.message, line.error?.cause, line.attributes])).toEqual([
      ["error", failure, thrown, { "blockr.plugin.class_id": "dag_plugin", "blockr.plugin.package": "blockr.dag" }],
    ]);
  });

  const failures: [string, AfterStep, string | RegExp][] = [
    [
      "returns no array of patches",
      () => ({}) as unknown as Patch[],
      'The afterStep of the plugin class "dag_plugin of blockr.dag" returned no array of patches.',
    ],
    [
      "returns a patch without a value",
      (_board, _before, plugin) => [{ op: "add", path: `${statePath(plugin)}/positions/g` }],
      'The afterStep of the plugin class "dag_plugin of blockr.dag" returned a patch that has no value.',
    ],
    [
      "returns a patch outside the state of its plugin",
      () => [{ op: "replace", path: "/plugins/blockr.dock/dock_plugin/views", value: {} }],
      'The afterStep of the plugin class "dag_plugin of blockr.dag" returned a patch at "/plugins/blockr.dock/dock_plugin/views", outside that plugin\'s state.',
    ],
    [
      "returns a patch that the schema of its plugin's state refuses",
      (_board, _before, plugin) => [{ op: "add", path: `${statePath(plugin)}/positions/g`, value: { x: "left" } }],
      /- What afterStep returned: The state of the plugin "dag_plugin of blockr\.dag" fails its schema/,
    ],
    [
      "returns a patch that does not find its path",
      (_board, _before, plugin) => [{ op: "add", path: `${statePath(plugin)}/spots/g`, value: { x: 0, y: 0 } }],
      /- What afterStep returned: The patch 1, add at "\/plugins\/blockr\.dag\/dag_plugin\/spots\/g", finds no "spots"/,
    ],
  ];

  test.each(failures)("refuses the whole step where it %s, changing nothing", async (_, afterStep, failure) => {
    const store = await placing(afterStep);
    const board = store.board();
    const seen = changes(store);

    expect(() => {
      store.apply(appended);
    }).toThrow(failure);
    expect(store.board()).toBe(board);
    expect(seen).toEqual([]);
    expect(store.canUndo()).toBe(false);
  });

  test("is called after an undo and a redo too, whose steps take its patches back and apply them again, over what another origin changed since", async () => {
    // Keeps the number of blocks on the board.
    const afterStep = vi.fn<AfterStep>((board, _before, plugin) => {
      const blocks = Object.keys(board.blocks).length;
      return (pluginState(board, plugin) as { readonly blocks: number }).blocks === blocks
        ? []
        : [{ op: "replace", path: `${statePath(plugin)}/blocks`, value: blocks }];
    });
    const tally: PluginClass = {
      id: interned("blockr.tally", "tally_plugin"),
      state: {
        schema: { type: "object", properties: { blocks: { type: "integer" } }, required: ["blocks"] },
        default: { blocks: 0 },
        afterStep,
      },
    };
    const store = await opened(
      (store) => store.plugins.register(tally),
      withPlugins(plugin(tally, "Tally", { blocks: 6 })),
    );
    const tallied = () => (pluginState(store.board(), tally.id) as { readonly blocks: number }).blocks;

    store.apply({ blocks: { add: { g: head() } } });
    store.apply({ blocks: { add: { h: head() } } }, "assistant");
    expect(tallied()).toBe(8);
    const before = store.board();
    afterStep.mockClear();

    // The undo takes back the user's step, past the assistant's, and so sets
    // the tally back to 6, which afterStep brings in line with the 7 blocks.
    store.undo("user");
    expect(afterStep).toHaveBeenCalledTimes(1);
    expect(afterStep.mock.calls[0]?.[1]).toBe(before);
    expect(Object.keys(store.board().blocks)).toEqual(["a", "b", "c", "d", "e", "f", "h"]);
    expect(tallied()).toBe(7);

    store.redo();
    expect(afterStep).toHaveBeenCalledTimes(2);
    expect(Object.keys(store.board().blocks)).toHaveLength(8);
    expect(tallied()).toBe(8);

    store.undo();
    store.undo();
    expect(Object.keys(store.board().blocks)).toHaveLength(6);
    expect(tallied()).toBe(6);
  });

  test("returns patches that take no undo step where the step's own deltas take none, and its delta is announced with undo: false", async () => {
    const store = await placing();
    const seen = changes(store);

    expect(store.apply(appended, "user", { undo: false })).toBe(false);

    expect(dagPositions(store.board()).g).toEqual({ x: 101, y: 1 });
    expect(seen[2]).toEqual({
      delta: { patches: [{ op: "add", path: "/plugins/blockr.dag/dag_plugin/positions/g", value: { x: 101, y: 1 } }], undo: false },
      origin: "user",
    });
    expect(store.canUndo()).toBe(false);
  });

  test("is not called for a step that changes nothing", async () => {
    const afterStep = vi.fn(placeAdded);
    const store = await placing(afterStep);

    expect(store.apply([])).toBe(false);
    expect(store.apply({ name: store.board().name })).toBe(false);
    store.undo();
    expect(afterStep).not.toHaveBeenCalled();
  });
});

describe("a dry run", () => {
  test("gives the board that the deltas leave as apply() applies them, and commits, announces and numbers nothing", async () => {
    const store = await opened();
    const board = store.board();
    const b = store.editId({ block: "b" });
    const seen = changes(store);
    const deltas: Delta[] = [
      { blocks: { add: { g: head(3) } } },
      { links: { add: { dg: { from: "d", to: "g", input: "data" } } }, blocks: { mod: { b: { edit: b, name: "Top" } } } },
    ];

    const after = store.dryRun(deltas);

    expect(store.board()).toBe(board);
    expect(seen).toEqual([]);
    expect(store.canUndo()).toBe(false);
    expect(store.editId({ block: "b" })).toBe(b);
    expect(store.editId({ block: "g" })).toBeUndefined();
    store.apply(deltas);
    expect(after).toEqual(store.board());
  });

  test("expands the deltas as apply() does, through the update of each plugin's class too", async () => {
    const store = await docked();
    const board = store.board();

    const after = store.dryRun({ blocks: { rm: ["b"] } });

    expect(Object.values(after.links).some((link) => link.from === "b" || link.to === "b")).toBe(false);
    expect(after.stacks.s1?.blocks).toEqual(["a"]);
    expect(dockViews(after)).toEqual({ main: { panels: ["a"] } });
    expect(store.board()).toBe(board);
  });

  test("throws what apply() would throw, and changes nothing", async () => {
    const store = await opened();
    const edit = store.editId({ block: "b" });
    store.apply({ blocks: { mod: { b: { edit, state: { n: 7 } } } } });
    const board = store.board();

    expect(() => store.dryRun({ links: { add: { zh: { from: "z", to: "a", input: "data" } } } })).toThrow(StoreError);
    expect(() => store.dryRun({ blocks: { mod: { b: { edit, state: { n: 8 } } } } })).toThrow(
      /built on edit \d+ of block "b", which another edit has replaced/,
    );
    expect(store.board()).toBe(board);
    expect(() => createStoreWithCoreOptions().dryRun({ name: "Sepals" })).toThrow(
      "The store holds no board until it opens one.",
    );
  });

  test("gives the board as it is for no deltas, or for deltas that change nothing", async () => {
    const store = await opened();
    expect(store.dryRun([])).toBe(store.board());
    expect(store.dryRun({ name: "Iris review" })).toBe(store.board());
  });

  test("calls no afterStep, so that it gives the board between the deltas of a step, on which a batch plans its next command", async () => {
    const afterStep = vi.fn(placeAdded);
    const store = await placing(afterStep);

    const after = store.dryRun(appended);

    expect(after.links.bg).toEqual({ from: "b", to: "g", input: "data" });
    expect(dagPositions(after).g).toBeUndefined();
    expect(afterStep).not.toHaveBeenCalled();
  });

  test("runs while the store announces a change, after which the store refuses a subscriber's delta still", async () => {
    const store = await opened();
    let named: string | undefined;
    let caught: unknown;
    store.subscribe((change) => {
      if (!("delta" in change)) return;
      named = store.dryRun({ name: "Again" }).name;
      try {
        store.apply({ name: "Again" });
      } catch (error) {
        caught = error;
      }
    });

    store.apply({ name: "Renamed" });

    expect(named).toBe("Again");
    expect(String(caught)).toMatch(/applying or announcing a change/);
    expect(store.board().name).toBe("Renamed");
  });
});

describe("the locks", () => {
  // R's reply to hello with the locks given, whose opening board, the sample
  // board, gives the head block b a lock of false, which the board lock leaves
  // open, and the merge block c a lock of true, while every other block's lock
  // is null, which follows the board lock.
  function locking(lock: HelloReply["lock"]): HelloReply {
    const { blocks } = hello.board.board;
    const blockWithLock = (id: string, locked: boolean | null): JsonBlock => {
      const block = blocks[id];
      if (block === undefined) throw new Error(`The fixture's board has no block ${id}.`);
      return { ...block, locked };
    };
    return {
      ...hello,
      lock,
      board: {
        ...hello.board,
        board: { ...hello.board.board, blocks: { ...blocks, b: blockWithLock("b", false), c: blockWithLock("c", true) } },
      },
    };
  }

  test("says which blocks a lock fixes, by the board lock and each block's lock", async () => {
    const loading = await opened(undefined, locking({ board: false, load: true }));
    expect(["a", "b", "c"].map((id) => loading.locked(id))).toEqual([false, false, false]);

    const store = await opened(undefined, locking({ board: true, load: false }));
    expect(store.board().blocks.a?.locked).toBeNull();
    // A block that the board lacks reads as fixed, since no delta adds one.
    expect(["a", "b", "c", "z"].map((id) => store.locked(id))).toEqual([true, false, true, true]);
  });

  test.each<[string, Delta, string]>([
    ["adding a block", { blocks: { add: { g: head(3) } } }, 'The board lock refuses to add block "g".'],
    ["removing a block", { blocks: { rm: ["f"] } }, 'The board lock refuses to remove block "f".'],
    ["renaming a block", { blocks: { mod: { b: { name: "Top" } } } }, 'The board lock refuses to rename block "b".'],
    [
      "changing a block's lock",
      { blocks: { mod: { b: { locked: true } } } },
      'The board lock refuses to change the lock of block "b".',
    ],
    [
      "changing the state of a block whose lock is true",
      { blocks: { mod: { c: { state: { all_x: true } } } } },
      'The lock of block "c" fixes its state under the board lock.',
    ],
    [
      "unsetting a state arg of a block whose lock follows the board lock",
      { blocks: { mod: { a: { unset: ["package"] } } } },
      'The board lock fixes the state of block "a", whose lock follows the board lock.',
    ],
    ["adding a link", { links: { add: { fe: { from: "f", to: "e", input: "" } } } }, 'The board lock refuses to add link "fe".'],
    ["changing a link", { links: { mod: { ad: { from: "b" } } } }, 'The board lock refuses to change link "ad".'],
    ["removing a link", { links: { rm: ["ab"] } }, 'The board lock refuses to remove link "ab".'],
    ["moving a link", { links: { before: { de: "be" } } }, 'The board lock refuses to move link "de".'],
    [
      "adding a stack",
      { stacks: { add: { s2: { name: "More", blocks: ["c"], color: null } } } },
      'The board lock refuses to add stack "s2".',
    ],
    ["changing a stack", { stacks: { mod: { s1: { color: "#66c2a5" } } } }, 'The board lock refuses to change stack "s1".'],
    ["removing a stack", { stacks: { rm: ["s1"] } }, 'The board lock refuses to remove stack "s1".'],
    ["renaming the board", { name: "Sepals" }, "The board lock refuses to rename the board."],
    // The store keeps no inverse of such a delta, but the lock reads it.
    ["renaming the board in a delta with undo: false", { name: "Sepals", undo: false }, "The board lock refuses to rename the board."],
  ])("under the board lock, refuses %s, naming the lock, and changes nothing", async (_, delta, message) => {
    const store = await opened(undefined, locking({ board: true, load: false }));
    const board = store.board();

    expect(() => {
      store.apply(delta);
    }).toThrow(message);
    expect(store.board()).toBe(board);
    expect(store.canUndo()).toBe(false);
  });

  test("under the board lock, applies a change to the state of a block that it leaves open and to a board option's value", async () => {
    const store = await opened(undefined, locking({ board: true, load: true }));

    store.apply({ blocks: { mod: { b: { state: { n: 3 } } } } });
    expect(store.board().blocks.b?.state).toEqual({ n: 3, direction: "head" });
    store.undo();
    expect(store.board().blocks.b?.state).toEqual({ n: 6, direction: "head" });
    store.redo();
    expect(store.board().blocks.b?.state).toEqual({ n: 3, direction: "head" });

    store.apply({ options: { set: [{ id: N_ROWS, value: 25 }] } });
    expect(store.board().options["blockr.core"]?.n_rows).toBe(25);

    // Setting what a locked block holds already changes nothing, so the lock
    // refuses nothing.
    const board = store.board();
    store.apply({ blocks: { mod: { c: { state: { all_x: false } } } } });
    expect(store.board()).toBe(board);
  });

  test("applies under the load lock alone what the board lock refuses, and opens a JSON board's text under the board lock alone", async () => {
    const loading = await opened(undefined, locking({ board: false, load: true }));
    loading.apply([{ blocks: { mod: { c: { state: { all_x: true }, locked: false } } } }, { name: "Sepals" }]);
    expect(loading.board().blocks.c?.locked).toBe(false);

    const store = unopened(undefined, locking({ board: true, load: false }));
    await store.open(file({}));
    expect(store.board().id).toBe("amber_tapir");
    expect(store.locked("a")).toBe(true);
  });
});

describe("edit ids", () => {
  test("change for a block with its own edits only", async () => {
    const store = await opened();
    const b = store.editId({ block: "b" });
    expect(b).toBeTypeOf("number");

    store.apply({ blocks: { mod: { c: { name: "Joined" } } } });
    expect(store.editId({ block: "b" })).toBe(b);

    store.apply({ blocks: { mod: { b: { state: { n: 7 } } } } });
    expect(store.editId({ block: "b" })).not.toBe(b);
  });

  test("are the number of the step that last changed what they belong to", async () => {
    const store = await opened();
    const opening = store.editId({ block: "a" });
    expect(store.editId({ block: "b" })).toBe(opening);

    store.apply({ blocks: { mod: { a: { name: "Data" }, c: { name: "Joined" } } } });
    const step = store.editId({ block: "a" });
    expect(step).toBeGreaterThan(opening ?? Infinity);
    expect(store.editId({ block: "c" })).toBe(step);
    expect(store.editId({ block: "b" })).toBe(opening);
  });

  test("refuse a delta built on an edit that another has replaced", async () => {
    const store = await opened();
    const edit = store.editId({ block: "b" });
    store.apply({ blocks: { mod: { b: { edit, state: { n: 7 } } } } });

    expect(() => {
      store.apply({ blocks: { mod: { b: { edit, state: { n: 8 } } } } });
    }).toThrow(/built on edit \d+ of block "b", which another edit has replaced with edit \d+/);
    expect(store.board().blocks.b?.state.n).toBe(7);
  });

  test("of a step's deltas are those the board had as the step started", async () => {
    const store = await opened();
    const edit = store.editId({ block: "b" });
    store.apply([
      { blocks: { mod: { b: { edit, state: { n: 7 } } } } },
      { blocks: { mod: { b: { edit, name: "Top" } } } },
    ]);
    expect(store.board().blocks.b).toMatchObject({ state: { n: 7 }, name: "Top" });
  });

  test("are kept for each plugin, which a patch names", async () => {
    const store = await docked();
    const first = store.editId({ plugin: dock.id });
    const placed = store.editId({ plugin: dag.id });
    expect(first).toBeTypeOf("number");

    store.apply({ patches: [{ op: "add", path: "/plugins/blockr.dock/dock_plugin/views/side", value: { panels: [] } }] });
    expect(store.editId({ plugin: dag.id })).toBe(placed);
    const edit = store.editId({ plugin: dock.id });
    expect(edit).toBeGreaterThan(first ?? Infinity);

    store.apply({ patches: [{ op: "replace", path: "/plugins/blockr.dock/dock_plugin/views/side/panels", value: ["a"], edit }] });
    expect(() => {
      store.apply({ patches: [{ op: "replace", path: "/plugins/blockr.dock/dock_plugin/views/side/panels", value: ["b"], edit }] });
    }).toThrow(/built on edit \d+ of the plugin "dock_plugin of blockr\.dock", which another edit has replaced with edit \d+\.$/);
    expect(dockViews(store.board()).side).toEqual({ panels: ["a"] });
    expect(store.editId({ plugin: noted.id })).toBeUndefined();
  });
});

describe("undo", () => {
  test("reverts the last step, and redo applies it again", async () => {
    const store = await opened();
    const seen = changes(store);
    store.apply({ name: "Renamed" });
    expect([store.canUndo(), store.canRedo()]).toEqual([true, false]);

    store.undo();
    expect(store.board().name).toBe("Iris review");
    expect([store.canUndo(), store.canRedo()]).toEqual([false, true]);

    store.redo();
    expect(store.board().name).toBe("Renamed");
    expect(seen).toEqual([
      { delta: { name: "Renamed" }, origin: "user" },
      { delta: { name: "Iris review" }, origin: "user" },
      { delta: { name: "Renamed" }, origin: "user" },
    ]);
  });

  test("puts a removed block back whole and in its place, with its links and its place in its stack", async () => {
    const store = await opened();
    const before = store.board();
    store.apply({ blocks: { rm: ["b"] } });
    store.undo();

    const after = store.board();
    expect(after).toEqual(before);
    expect(after.blocks.b).toBe(before.blocks.b);
    expect(Object.keys(after.blocks)).toEqual(Object.keys(before.blocks));
    expect(Object.keys(after.links)).toEqual(Object.keys(before.links));
  });

  test("removes again what a step set where there was none", async () => {
    const store = await opened();
    // The scatter block's class requires neither of its state args.
    store.apply({ blocks: { mod: { f: { unset: ["y"] } } } });
    const before = store.board();

    store.apply({ blocks: { mod: { f: { state: { y: "Petal.Width" } }, a: { name: "Renamed" } } } });
    store.undo();

    expect(store.board()).toEqual(before);
    expect(Object.hasOwn(store.board().blocks.f?.state ?? {}, "y")).toBe(false);
  });

  test("leaves the board option values that its step set or removed, and so does redo, while both take back and apply again the rest of the step", async () => {
    const store = await opened((store) => {
      store.options.register({
        id: SEED,
        label: "Seed",
        category: "Board options",
        schema: { type: "integer" },
        default: 0,
        ui: noUi,
      });
    });
    const seen = changes(store);

    store.apply([
      { options: { set: [{ id: N_ROWS, value: 20 }, { id: DARK_MODE, value: "dark" }, { id: SEED, value: 42 }] } },
      { blocks: { mod: { b: { state: { n: 7 } } } }, options: { unset: [DARK_MODE] }, name: "Renamed" },
    ]);
    const { options } = store.board();
    expect(options).toEqual({ "blockr.core": { n_rows: 20 }, "blockr.test": { seed: 42 } });

    store.undo();
    expect([store.board().blocks.b?.state.n, store.board().name]).toEqual([6, "Iris review"]);
    expect(store.board().options).toBe(options);

    store.redo();
    expect([store.board().blocks.b?.state.n, store.board().name]).toEqual([7, "Renamed"]);
    expect(store.board().options).toBe(options);

    // What the undo and the redo announce holds no board option values.
    expect(seen.slice(2)).toEqual([
      { delta: { blocks: { mod: { b: { state: { n: 6 } } } }, name: "Iris review" }, origin: "user" },
      { delta: { blocks: { mod: { b: { state: { n: 7 } } } }, name: "Renamed" }, origin: "user" },
    ]);
  });

  test("a step that sets or removes only board option values is no undo step, and leaves the undo and redo lists as they are, whoever takes it", async () => {
    const store = await opened();
    store.apply({ name: "Renamed" });
    store.apply({ name: "Again" });
    store.undo();
    const seen = changes(store);

    // Core adds the board options that a module requires as such a step.
    const delta: Delta = { options: { set: [{ id: DARK_MODE, value: "dark" }], unset: [N_ROWS] } };
    store.apply(delta, "blockr.core");
    expect(seen).toEqual([{ delta, origin: "blockr.core" }]);
    expect([store.canUndo(), store.canRedo(), store.canUndo("blockr.core")]).toEqual([true, true, false]);

    store.redo();
    expect(store.board().name).toBe("Again");
    store.undo();
    store.undo();
    expect(store.board().name).toBe("Iris review");
    expect(store.canUndo()).toBe(false);
    expect(store.board().options).toEqual({ "blockr.core": { dark_mode: "dark" } });
  });

  test("a step applied with undo: false is no undo step: it is applied, announced and numbered as any other, with undo: false on each delta, and leaves the undo and redo lists as they are, whoever takes it", async () => {
    const store = await opened();
    store.apply({ name: "Renamed" });
    store.apply({ name: "Again" });
    store.undo();
    const seen = changes(store);
    const edit = store.editId({ block: "b" });

    const delta: Delta = { blocks: { mod: { b: { state: { n: 7 } } } } };
    store.apply(delta, "assistant", { undo: false });
    expect(seen).toEqual([{ delta: { ...delta, undo: false }, origin: "assistant" }]);
    expect(store.editId({ block: "b" })).toBeGreaterThan(edit ?? Infinity);
    expect([store.canUndo(), store.canRedo(), store.canUndo("assistant")]).toEqual([true, true, false]);

    store.redo();
    expect(store.board().name).toBe("Again");
    store.undo();
    store.undo();
    expect(store.board().name).toBe("Iris review");
    expect(store.canUndo()).toBe(false);
    expect(store.board().blocks.b?.state.n).toBe(7);
  });

  test("keeps no inverse of a delta with undo: false, so that neither undo nor redo takes back its change, but keeps those of the other deltas of its step", async () => {
    const store = await opened();
    const seen = changes(store);

    const looked: Delta = { blocks: { mod: { b: { state: { n: 7 } } } }, undo: false };
    store.apply([{ name: "Renamed" }, looked]);
    expect(seen).toEqual([
      { delta: { name: "Renamed" }, origin: "user" },
      { delta: looked, origin: "user" },
    ]);
    expect(store.canUndo()).toBe(true);

    store.undo();
    expect(store.board().name).toBe("Iris review");
    expect(store.board().blocks.b?.state.n).toBe(7);
    store.redo();
    expect(store.board().name).toBe("Renamed");
    expect(store.board().blocks.b?.state.n).toBe(7);
  });

  test("a step whose deltas change only board option values, beside deltas with undo: false, is no undo step, and leaves the undo and redo lists as they are", async () => {
    const store = await opened();
    store.apply({ name: "Renamed" });
    store.undo();

    store.apply([{ options: { set: [{ id: N_ROWS, value: 20 }] } }, { blocks: { mod: { b: { state: { n: 7 } } } }, undo: false }]);
    expect(store.board().options["blockr.core"]?.n_rows).toBe(20);
    expect(store.board().blocks.b?.state.n).toBe(7);
    expect([store.canUndo(), store.canRedo()]).toEqual([false, true]);

    store.redo();
    expect(store.board().name).toBe("Renamed");
    expect(store.board().blocks.b?.state.n).toBe(7);
  });

  test("sets back a stack's colour, null for none, by steps that survive JSON", async () => {
    const store = await opened();
    const seen = changes(store);
    store.apply({ stacks: { mod: { s1: { color: "#66c2a5" } } } });
    store.apply({ stacks: { mod: { s1: { color: null } } } });
    expect(store.board().stacks.s1?.color).toBeNull();

    store.undo();
    expect(store.board().stacks.s1?.color).toBe("#66c2a5");
    store.undo();
    expect(store.board().stacks.s1).toStrictEqual({ name: "Input", blocks: ["a", "b"], color: null });

    const undone = seen.slice(2);
    expect(undone).toEqual([
      { delta: { stacks: { mod: { s1: { color: "#66c2a5" } } } }, origin: "user" },
      { delta: { stacks: { mod: { s1: { color: null } } } }, origin: "user" },
    ]);
    expect(JSON.parse(JSON.stringify(undone))).toEqual(undone);
  });

  test("takes back a step's patches by those that invert them, in the order that does, which survive JSON", async () => {
    const store = await docked();
    const before = store.board();
    const seen = changes(store);

    store.apply({
      patches: [
        { op: "add", path: "/plugins/blockr.dock/dock_plugin/views/side", value: { panels: ["a"] } },
        { op: "add", path: "/plugins/blockr.dock/dock_plugin/views/main/panels/0", value: "c" },
        { op: "replace", path: "/plugins/blockr.dag/dag_plugin/positions/a", value: { x: 5, y: 5 } },
      ],
    });
    store.undo();

    expect(store.board()).toEqual(before);
    const undo = seen[1];
    expect(undo && "delta" in undo ? JSON.parse(JSON.stringify(undo.delta)) : undefined).toEqual({
      patches: [
        { op: "replace", path: "/plugins/blockr.dag/dag_plugin/positions/a", value: { x: 0, y: 0 } },
        { op: "remove", path: "/plugins/blockr.dock/dock_plugin/views/main/panels/0" },
        { op: "remove", path: "/plugins/blockr.dock/dock_plugin/views/side" },
      ],
    });
  });

  test("puts a member that a patch removed back in its place, before the member that followed it", async () => {
    const store = await docked();
    const order = () => Object.keys(dockViews(store.board()));
    store.apply({
      patches: [
        { op: "add", path: "/plugins/blockr.dock/dock_plugin/views/side", value: { panels: [] } },
        { op: "add", path: "/plugins/blockr.dock/dock_plugin/views/data", value: { panels: [] } },
      ],
    });
    expect(order()).toEqual(["main", "side", "data"]);

    store.apply({
      patches: [
        { op: "remove", path: "/plugins/blockr.dock/dock_plugin/views/side" },
        { op: "remove", path: "/plugins/blockr.dock/dock_plugin/views/main" },
      ],
    });
    expect(order()).toEqual(["data"]);
    store.undo();
    expect(order()).toEqual(["main", "side", "data"]);

    // Redo removes them again, and the undo after it puts them back again.
    store.redo();
    store.undo();
    expect(order()).toEqual(["main", "side", "data"]);
  });

  test("puts a removed member back before the member that followed it where another origin changed the object since, and last where that member is gone", async () => {
    const store = await docked();
    const order = () => Object.keys(dockViews(store.board()));
    store.apply(
      {
        patches: [
          { op: "add", path: "/plugins/blockr.dock/dock_plugin/views/side", value: { panels: [] } },
          { op: "add", path: "/plugins/blockr.dock/dock_plugin/views/data", value: { panels: [] } },
        ],
      },
      "setup",
    );

    store.apply({ patches: [{ op: "remove", path: "/plugins/blockr.dock/dock_plugin/views/side" }] });
    store.apply({ patches: [{ op: "add", path: "/plugins/blockr.dock/dock_plugin/views/extra", value: { panels: [] } }] }, "assistant");
    store.undo("user");
    expect(order()).toEqual(["main", "side", "data", "extra"]);

    store.apply({ patches: [{ op: "remove", path: "/plugins/blockr.dock/dock_plugin/views/side" }] });
    store.apply({ patches: [{ op: "remove", path: "/plugins/blockr.dock/dock_plugin/views/data" }] }, "assistant");
    store.undo("user");
    expect(order()).toEqual(["main", "extra", "side"]);
  });

  test("sets back a plugin's state over what another origin changed since, and leaves out the patches whose path is gone", async () => {
    const store = await docked();
    store.apply({
      patches: [
        { op: "add", path: "/plugins/blockr.dock/dock_plugin/views/side", value: { panels: ["a"] } },
        { op: "replace", path: "/plugins/blockr.dock/dock_plugin/views/main/panels", value: ["b", "a"] },
      ],
    });
    store.apply(
      {
        patches: [
          { op: "remove", path: "/plugins/blockr.dock/dock_plugin/views/side" },
          { op: "replace", path: "/plugins/blockr.dock/dock_plugin/views/main/panels", value: ["a"] },
        ],
      },
      "assistant",
    );

    store.undo("user");
    expect(dockViews(store.board())).toEqual({ main: { panels: ["a", "b"] } });

    // Redo brings back the board as it was before the undo.
    store.redo();
    expect(dockViews(store.board())).toEqual({ main: { panels: ["a"] } });
  });

  test("leaves out the patches of a plugin's state that no longer find their path, and puts back what another origin removed", async () => {
    const store = await docked();
    store.apply({ patches: [{ op: "replace", path: "/plugins/blockr.dag/dag_plugin/positions/a", value: { x: 5, y: 5 } }] });
    store.apply({ patches: [{ op: "remove", path: "/plugins/blockr.dag/dag_plugin/positions/a" }] }, "assistant");

    // The user's step changed a position that the assistant has removed since.
    store.undo("user");
    expect(Object.hasOwn(dagPositions(store.board()), "a")).toBe(false);

    store.undo("assistant");
    expect(dagPositions(store.board()).a).toEqual({ x: 5, y: 5 });
  });

  test("keeps the steps of every origin in one history, whose last step undo takes back, whoever took it, as a change of the user's", async () => {
    const store = await opened();
    store.apply({ name: "Renamed" });
    store.apply({ stacks: { mod: { s1: { name: "Inputs" } } } }, "assistant");
    const seen = changes(store);

    store.undo();
    expect([store.board().name, store.board().stacks.s1?.name]).toEqual(["Renamed", "Input"]);
    expect([store.canUndo(), store.canUndo("user"), store.canUndo("assistant")]).toEqual([true, true, false]);

    store.undo();
    expect(store.board().name).toBe("Iris review");
    expect(store.canUndo()).toBe(false);
    expect(seen).toEqual([
      { delta: { stacks: { mod: { s1: { name: "Input" } } } }, origin: "user" },
      { delta: { name: "Iris review" }, origin: "user" },
    ]);
  });

  test("takes back the last step of the origin given, past the steps of others after it, as a change of that origin", async () => {
    const store = await opened();
    store.apply({ stacks: { mod: { s1: { name: "Inputs" } } } }, "assistant");
    store.apply({ name: "Renamed" });
    const seen = changes(store);

    store.undo("assistant");
    expect([store.board().name, store.board().stacks.s1?.name]).toEqual(["Renamed", "Input"]);
    expect(seen).toEqual([{ delta: { stacks: { mod: { s1: { name: "Input" } } } }, origin: "assistant" }]);
    expect([store.canUndo(), store.canUndo("assistant")]).toEqual([true, false]);

    // An origin with no step left changes nothing.
    store.undo("assistant");
    expect(seen).toHaveLength(1);

    store.undo();
    expect(store.board().name).toBe("Iris review");
  });

  test("names a plugin's steps by the id of its class, which undo finds by ===, as it finds a record of the two that a caller in plain JS gives", async () => {
    const store = await opened();
    const dock = interned("blockr.dock", "dock_plugin");
    const seen = changes(store);
    store.apply({ stacks: { mod: { s1: { name: "Inputs" } } } }, dock);
    store.apply({ name: "Renamed" });

    const origin = (change: Change | undefined): Origin | undefined => (change !== undefined && "delta" in change ? change.origin : undefined);
    expect(seen.map(origin)).toEqual([dock, "user"]);
    expect(origin(seen[0])).toBe(dock);
    // The types ask for core's id, which a caller in plain JS may not give.
    const record = { package: "blockr.dock", id: "dock_plugin" } as unknown as PluginClassId;
    expect([store.canUndo(dock), store.canUndo(record), store.canUndo(interned("blockr.dock", "other_plugin"))]).toEqual([true, true, false]);

    store.undo(record);
    expect([store.board().name, store.board().stacks.s1?.name]).toEqual(["Renamed", "Input"]);
    expect(origin(seen.at(-1))).toBe(dock);
    expect(store.canUndo(dock)).toBe(false);
  });

  test("redoes the step that the last undo took back, whoever took it, as a change of the user's", async () => {
    const store = await opened();
    store.apply({ name: "Renamed" });
    store.apply({ stacks: { mod: { s1: { name: "Inputs" } } } }, "assistant");
    store.undo("assistant");
    store.undo();
    const seen = changes(store);

    store.redo();
    expect([store.board().name, store.board().stacks.s1?.name]).toEqual(["Renamed", "Input"]);
    store.redo();
    expect(store.board().stacks.s1?.name).toBe("Inputs");
    expect(store.canRedo()).toBe(false);
    expect(seen).toEqual([
      { delta: { name: "Renamed" }, origin: "user" },
      { delta: { stacks: { mod: { s1: { name: "Inputs" } } } }, origin: "user" },
    ]);
  });

  test("keeps the origin of a step through its undo and redo, so that the origin's undo takes it back once redo has applied it again", async () => {
    const store = await opened();
    store.apply({ stacks: { mod: { s1: { name: "Inputs" } } } }, "assistant");
    // The user takes back the assistant's step and applies it again.
    store.undo();
    store.redo();
    store.apply({ name: "Renamed" });

    store.undo("assistant");
    expect([store.board().name, store.board().stacks.s1?.name]).toEqual(["Renamed", "Input"]);

    // The redo of that undo is the assistant's step again.
    store.redo();
    expect(store.board().stacks.s1?.name).toBe("Inputs");
    expect(store.canUndo("assistant")).toBe(true);
  });

  test("sets back what its step changed over what another origin changed since, as the last writer", async () => {
    const store = await opened();
    store.apply({ blocks: { mod: { b: { state: { n: 7 } } } } });
    store.apply({ blocks: { mod: { b: { state: { n: 8 } } } } }, "assistant");
    const seen = changes(store);

    store.undo("user");
    expect(store.board().blocks.b?.state.n).toBe(6);
    expect(seen).toEqual([{ delta: { blocks: { mod: { b: { state: { n: 6 } } } } }, origin: "user" }]);
    expect(store.canUndo("assistant")).toBe(true);
  });

  test("undoes and redoes as steps of their own, so that edit ids only grow", async () => {
    const store = await opened();
    const opening = store.editId({ block: "b" }) ?? 0;
    store.apply({ blocks: { mod: { b: { state: { n: 7 } } } } });
    store.apply({ blocks: { mod: { b: { state: { n: 8 } } } } });

    store.undo();
    const undone = store.editId({ block: "b" }) ?? 0;
    store.undo();
    expect(store.board().blocks.b?.state.n).toBe(6);
    expect(store.editId({ block: "b" })).toBeGreaterThan(undone);
    expect(undone).toBeGreaterThan(opening);

    store.redo();
    store.redo();
    expect(store.board().blocks.b?.state.n).toBe(8);
  });

  test("redo brings back what was there as the step was undone, whatever another origin changed in between", async () => {
    const store = await opened();
    store.apply({ stacks: { mod: { s1: { blocks: ["a"] } } } });
    store.apply({ stacks: { mod: { s1: { blocks: ["a", "c"] } } } }, "assistant");
    const before = store.board();

    store.undo("user");
    expect(store.board().stacks.s1?.blocks).toEqual(["a", "b"]);

    store.redo();
    expect(store.board()).toEqual(before);
  });

  test("does nothing where what its step changed is gone", async () => {
    const store = await opened();
    store.apply({ blocks: { mod: { d: { name: "Narrow" } } } });
    store.apply({ blocks: { rm: ["d"] } }, "assistant");
    const board = store.board();
    const seen = changes(store);

    store.undo("user");
    expect(store.board()).toBe(board);
    expect(seen).toEqual([]);
    expect(store.canUndo("user")).toBe(false);

    store.redo();
    expect(store.board()).toBe(board);
  });

  test("moves a link back last where the link that it went before is gone since, and does nothing where the link is gone", async () => {
    const store = await opened();
    store.apply({ links: { before: { ac: "ab" } } });
    store.apply({ links: { rm: ["bc"] } }, "assistant");

    store.undo("user");
    expect(Object.keys(store.board().links)).toEqual(["ab", "ad", "be", "de", "keen_finch", "ac"]);

    store.apply({ links: { before: { de: "be" } } });
    store.apply({ links: { rm: ["de"] } }, "assistant");
    const board = store.board();

    store.undo("user");
    expect(store.board()).toBe(board);
  });

  test("takes an added block back with what another origin has linked to it since", async () => {
    const store = await opened();
    store.apply({ blocks: { add: { g: head(3) } } });
    store.apply({ links: { add: { dg: { from: "d", to: "g", input: "data" } } } }, "assistant");

    store.undo("user");
    expect(Object.hasOwn(store.board().blocks, "g")).toBe(false);
    expect(Object.hasOwn(store.board().links, "dg")).toBe(false);
  });

  test("puts a removed block back without its links to a block that is gone since", async () => {
    const store = await opened();
    store.apply({ blocks: { rm: ["b"] } });
    store.apply({ blocks: { rm: ["e"] } }, "assistant");

    store.undo("user");
    const board = store.board();
    expect(Object.hasOwn(board.blocks, "b")).toBe(true);
    expect(board.links.ab).toEqual({ from: "a", to: "b", input: "data" });
    expect(board.links.bc).toEqual({ from: "b", to: "c", input: "y" });
    expect(Object.hasOwn(board.links, "be")).toBe(false);
    expect(board.stacks.s1?.blocks).toEqual(["a", "b"]);
  });

  test("a new step empties the redo list, whoever takes it", async () => {
    const store = await opened();
    store.apply({ name: "Renamed" });
    store.undo();
    expect(store.canRedo()).toBe(true);

    store.apply({ stacks: { mod: { s1: { name: "Inputs" } } } }, "assistant");
    expect(store.canRedo()).toBe(false);
    store.redo();
    expect(store.board().name).toBe("Iris review");
  });

  test("steps never merge", async () => {
    const store = await opened();
    store.apply({ name: "A" });
    store.apply({ name: "B" });
    store.undo();
    expect(store.board().name).toBe("A");
    store.undo();
    expect(store.board().name).toBe("Iris review");
  });

  test("redoes the deltas of a step in order, and announces each", async () => {
    const store = await opened();
    store.apply([
      { blocks: { add: { g: head(3) } } },
      { links: { add: { dg: { from: "d", to: "g", input: "data" } } } },
    ]);
    const after = store.board();
    store.undo();
    const seen = changes(store);

    store.redo();
    expect(store.board()).toEqual(after);
    expect(seen.map((change) => ("delta" in change ? Object.keys(change.delta) : []))).toEqual([
      ["blocks"],
      ["links"],
    ]);
  });
});

describe("the number of the undo list's last step", () => {
  test("is 0 until the board takes an undo step, and then the number that the store's count gave the last step", async () => {
    const store = await opened();
    expect(store.lastUndoStep()).toBe(0);

    store.apply({ blocks: { mod: { b: { state: { n: 7 } } } } });
    expect(store.lastUndoStep()).toBe(store.editId({ block: "b" }));
    store.apply({ blocks: { mod: { a: { name: "Data" } } } }, "assistant");
    expect(store.lastUndoStep()).toBe(store.editId({ block: "a" }));
  });

  test("goes back to the number from before a step when undo() takes the step back, and redo() gives the step its number back, although each takes a number of its own", async () => {
    const store = await opened();
    store.apply({ blocks: { mod: { b: { state: { n: 7 } } } } });
    const first = store.lastUndoStep();
    store.apply({ blocks: { mod: { b: { state: { n: 8 } } } } });
    const saved = store.lastUndoStep();

    store.undo();
    expect(store.lastUndoStep()).toBe(first);
    expect(store.editId({ block: "b" })).toBeGreaterThan(saved);

    // The board is back as it was at the save, and so is the number.
    store.redo();
    expect(store.lastUndoStep()).toBe(saved);
  });

  test("stays as it is for a step that does not take an undo step, so that undoing the steps before it gives the number of the board as it opened", async () => {
    const store = await opened();

    // The assistant edits a block. Then it adds its reply, which does not take
    // an undo step. A change of a block's name stands in for the reply here.
    store.apply({ blocks: { mod: { b: { state: { n: 7 } } } } }, "assistant");
    const edited = store.lastUndoStep();
    store.apply({ blocks: { mod: { c: { name: "Reply" } } } }, "assistant", { undo: false });
    store.apply({ options: { set: [{ id: DARK_MODE, value: "dark" }] } });
    expect(store.lastUndoStep()).toBe(edited);

    // The user undoes the edit. The board keeps the reply.
    store.undo();
    expect(store.board().blocks.c?.name).toBe("Reply");
    expect(store.lastUndoStep()).toBe(0);
  });

  test("changes when an undo given an origin takes a step out of the middle of the list, and stays new once undo() takes back the steps that were above it", async () => {
    const store = await opened();
    store.apply({ stacks: { mod: { s1: { name: "Inputs" } } } }, "assistant");
    const assistant = store.lastUndoStep();
    store.apply({ name: "Renamed" });
    const renamed = store.lastUndoStep();
    store.apply({ blocks: { mod: { b: { state: { n: 7 } } } } });
    const saved = store.lastUndoStep();
    const before = [0, assistant, renamed, saved];

    // The assistant takes its step back, from below the user's two steps.
    store.undo("assistant");
    const without = store.lastUndoStep();
    expect(before).not.toContain(without);

    // The user takes back the last step. The list then holds the user's first
    // step alone, as no list before the assistant's undo did.
    store.undo();
    const alone = store.lastUndoStep();
    expect([...before, without]).not.toContain(alone);

    // A redo onto the list as it was when the user's undo took the step back
    // gives the step its number back.
    store.redo();
    expect(store.lastUndoStep()).toBe(without);

    // A redo puts the assistant's step onto the end of the list, which no list
    // held before.
    store.redo();
    expect([...before, without, alone]).not.toContain(store.lastUndoStep());
  });

  test("stays as it is when the undo list, full at 1,000 steps, drops its oldest step for a new one", async () => {
    const store = await opened();
    // Each step sets n of block b to the value that it does not hold.
    const step = (i: number): boolean => store.apply({ blocks: { mod: { b: { state: { n: 7 + (i % 2) } } } } });
    step(0);
    const oldest = store.lastUndoStep();
    for (let i = 1; i < 1000; i++) step(i);
    const saved = store.lastUndoStep();

    // The user changes the block and undoes the change. The store dropped the
    // oldest step when the board took the change, but the number is back as
    // it was at the save.
    step(1000);
    store.undo();
    expect(store.lastUndoStep()).toBe(saved);

    // The list holds the 999 steps after the oldest. Once undo() has taken
    // them back, the list is empty, but the board still holds what the oldest
    // step changed, so the number is that step's rather than 0.
    for (let i = 0; i < 999; i++) store.undo();
    expect(store.canUndo()).toBe(false);
    expect(store.board().blocks.b?.state).toMatchObject({ n: 7 });
    expect(store.lastUndoStep()).toBe(oldest);
  });

  test("is the new number when a subscriber hears the step", async () => {
    const store = await opened();
    const heard: number[] = [];
    store.subscribe(() => {
      heard.push(store.lastUndoStep());
    });
    store.apply({ name: "Renamed" });
    const renamed = store.lastUndoStep();
    store.undo();
    expect(heard).toEqual([renamed, 0]);
  });

  test("is the same at two times only if the board took the same undo steps, and the same for the same steps unless undos given two origins took steps out of the middle of the list, through steps of two origins, with and without an undo step, undos and redos, in random orders", async () => {
    // Runs of 40 operations on the board as it opened, with undos given either
    // origin or the assistant's alone, and runs that fill the undo list first,
    // so that the store drops steps.
    type Origins = readonly [string, ...string[]];
    const both: Origins = ["user", "assistant"];
    const assistant: Origins = ["assistant"];
    const runs: readonly { seed: number; fill: number; operations: number; given: Origins }[] = [
      ...Array.from({ length: 40 }, (_, i) => ({ seed: i + 1, fill: 0, operations: 40, given: both })),
      ...Array.from({ length: 40 }, (_, i) => ({ seed: i + 1, fill: 0, operations: 40, given: assistant })),
      ...Array.from({ length: 4 }, (_, i) => ({ seed: i + 41, fill: 1000, operations: 80, given: both })),
    ];
    for (const { seed, fill, operations, given: origins } of runs) {
      const draw = seeded(seed);
      const store = await opened();
      // The steps that the store dropped, and the steps of the undo list and of
      // the redo list, by the edit ids that they gave block b, and by origin.
      type Kept = readonly { readonly id: number; readonly origin: string }[];
      let dropped: readonly number[] = [];
      let undo: Kept = [];
      let redo: Kept = [];
      // The steps that the board took, those that the store dropped first, as
      // a key, by the number that lastUndoStep() gave for them, and that
      // number by the steps. Once undos given two origins have taken steps out
      // of the middle of the list, a list that holds the same steps as earlier
      // may have another number, so the test then forgets the numbers at each
      // such undo.
      const keys = new Map<number, string>();
      const numbers = new Map<string, number>();
      // The origins of the undos that took a step out of the middle.
      const named = new Set<string>();
      const record = (where: string): void => {
        const key = [...dropped, ...undo.map((step) => step.id)].join(",");
        const number = store.lastUndoStep();
        expect(keys.get(number) ?? key, where).toBe(key);
        expect(numbers.get(key) ?? number, where).toBe(number);
        keys.set(number, key);
        numbers.set(key, number);
      };
      const take = (origin: string, n: number, opts: { undo?: false } = {}): void => {
        if (!store.apply({ blocks: { mod: { b: { state: { n } } } } }, origin, opts)) return;
        undo = [...undo, { id: store.editId({ block: "b" }) ?? 0, origin }];
        redo = [];
        if (undo.length > 1000) {
          dropped = [...dropped, ...undo.slice(0, undo.length - 1000).map((step) => step.id)];
          undo = undo.slice(undo.length - 1000);
        }
      };

      for (let i = 0; i < fill; i++) take(pick(draw, both), 7 + (i % 2));
      record(`seed ${String(seed)}, filled`);

      for (let i = 0; i < operations; i++) {
        const op = pick(draw, ["step", "step", "step without undo", "options", "undo", "undo of the origin", "redo"]);
        // An undo given an origin names one of the origins that the run gives.
        const origin = pick(draw, op === "undo of the origin" ? origins : both);
        if (op === "step" || op === "step without undo") {
          // A value of n that b holds already makes no step.
          const n = 1 + Math.floor(draw() * 3);
          if (op === "step") take(origin, n);
          else store.apply({ blocks: { mod: { b: { state: { n } } } } }, origin, { undo: false });
        } else if (op === "options") {
          store.apply({ options: { set: [{ id: N_ROWS, value: 1 + Math.floor(draw() * 50) }] } }, origin);
        } else if (op === "redo") {
          store.redo();
          const last = redo.at(-1);
          if (last !== undefined) {
            undo = [...undo, last];
            redo = redo.slice(0, -1);
          }
        } else {
          const given = op === "undo" ? undefined : origin;
          store.undo(given);
          const at = given === undefined ? undo.length - 1 : undo.map((step) => step.origin).lastIndexOf(given);
          const taken = undo[at];
          if (taken !== undefined) {
            if (given !== undefined && at < undo.length - 1) {
              named.add(given);
              if (named.size > 1) numbers.clear();
            }
            undo = undo.filter((_, j) => j !== at);
            redo = [...redo, taken];
          }
        }

        const where = `seed ${String(seed)}, operation ${String(i)}, ${op} of ${origin}`;
        record(where);
        expect([store.canUndo(), store.canRedo(), store.canUndo("assistant")], where).toEqual([
          undo.length > 0,
          redo.length > 0,
          undo.some((step) => step.origin === "assistant"),
        ]);
      }
    }
  });

  test("is the same only if the board is the same, but for what steps without an undo step changed, as long as undo() takes back the steps in order", async () => {
    // The board without the name of block c, which only steps without an undo
    // step change here.
    const kept = (board: Board): Board => {
      const c = board.blocks.c;
      return c === undefined ? board : { ...board, blocks: { ...board.blocks, c: { ...c, name: "" } } };
    };

    // Runs on the board as it opened, and runs that fill the undo list first,
    // so that the store drops steps.
    const runs = [
      ...Array.from({ length: 40 }, (_, i) => ({ seed: i + 1, fill: 0 })),
      ...Array.from({ length: 2 }, (_, i) => ({ seed: i + 41, fill: 1000 })),
    ];
    for (const { seed, fill } of runs) {
      const draw = seeded(seed);
      const store = await opened();
      for (let i = 0; i < fill; i++) store.apply({ blocks: { mod: { a: { name: `Fill ${String(i % 2)}` } } } });
      // The board, as kept() gives it, by the number that lastUndoStep() gave
      // the first time it gave it.
      const boards = new Map([[store.lastUndoStep(), kept(store.board())]]);

      for (let i = 0; i < 40; i++) {
        const origin = pick(draw, ["user", "assistant"]);
        const op = pick(draw, ["state", "name", "step without undo", "undo", "redo"]);
        const value = 1 + Math.floor(draw() * 3);
        if (op === "state") store.apply({ blocks: { mod: { b: { state: { n: value } } } } }, origin);
        else if (op === "name") store.apply({ blocks: { mod: { a: { name: `Data ${String(value)}` } } } }, origin);
        else if (op === "step without undo") {
          store.apply({ blocks: { mod: { c: { name: `Reply ${String(value)}` } } } }, origin, { undo: false });
        } else if (op === "undo") store.undo();
        else store.redo();

        const key = store.lastUndoStep();
        const seen = boards.get(key);
        if (seen === undefined) boards.set(key, kept(store.board()));
        else expect(kept(store.board()), `seed ${String(seed)}, operation ${String(i)}, ${op} of ${origin}`).toEqual(seen);
      }
    }
  });
});

describe("registering", () => {
  test("holds no plugin class until a package registers one", () => {
    expect(createStoreWithCoreOptions().plugins.registered()).toEqual(new Map());
  });

  test("a plugin class or a board option id registered twice fails", () => {
    const store = createStoreWithCoreOptions();
    store.plugins.register(dock);

    expect(() => store.plugins.register({ ...dock })).toThrow('The plugin class "dock_plugin of blockr.dock" is registered already.');
    // A record of the same package and id, which is not the id that core's
    // table holds, names the same class.
    expect(() => store.plugins.register({ ...dock, id: { package: "blockr.dock", id: "dock_plugin" } as PluginClassId })).toThrow(
      'The plugin class "dock_plugin of blockr.dock" is registered already.',
    );
    const rows = { label: "Rows", category: "Table options", schema: {}, default: 50, ui: noUi };
    expect(() => store.options.register({ ...rows, id: N_ROWS })).toThrow(
      'The board option "n_rows of blockr.core" is registered already.',
    );
    // A record of the same package and id names the same board option.
    expect(() => store.options.register({ ...rows, id: { package: "blockr.core", id: "n_rows" } as OptionId })).toThrow(
      'The board option "n_rows of blockr.core" is registered already.',
    );
    // A board option of another package may have the same id.
    const other = interned("blockr.test", "n_rows");
    expect(() => store.options.register({ ...rows, id: other })).not.toThrow();
    expect(store.options.registered().get(other)?.label).toBe("Rows");
    expect(store.options.registered().get(N_ROWS)?.label).toBe("Preview rows");
  });

  test("a board option is named as R names one, by a package and an id, and registered under its id as core's table holds it", () => {
    const store = createStoreWithCoreOptions();
    const seed = { label: "Seed", category: "Board options", schema: {}, default: 1, ui: noUi };
    // As a package that writes its JS without types may register it.
    const register = (def: unknown) => store.options.register(def as Option);

    expect(() => register({ ...seed, id: "seed" })).toThrow(
      'The board option id "seed" is not named as R names a board option, as { package: "blockr.core", id: "n_rows" }.',
    );
    expect(() => register({ ...seed, id: { package: "blockr.test" } })).toThrow(
      'The board option id {"package":"blockr.test"} is not named as R names a board option',
    );

    register({ ...seed, id: { package: "blockr.test", id: "seed" } });
    const registered = store.options.registered().get(SEED);
    expect(registered?.id).toBe(SEED);
    expect([...store.options.registered().keys()]).toEqual([N_ROWS, DARK_MODE, SEED]);
  });

  test("a plugin class is named as R names one, by a package and an id that ends in _plugin, and registered under its id as core's table holds it", () => {
    const store = createStoreWithCoreOptions();

    for (const id of [
      "blockr.dock-dock_plugin",
      { package: "blockr.dock", id: "dock" },
      { package: "blockr.dock", id: "_plugin" },
      { package: "", id: "dock_plugin" },
      { package: null, id: "dock_plugin" },
      { package: "blockr.dock", id: "dock_plugin", name: "Dock" },
      { id: "dock_plugin" },
      7,
    ]) {
      expect(() => store.plugins.register({ id } as unknown as PluginClass)).toThrow(
        `The plugin class id ${JSON.stringify(id)} is not named as R names a plugin class, as { package: "blockr.dag", id: "dag_plugin" }.`,
      );
    }
    expect(store.plugins.registered()).toEqual(new Map());

    // A record that a package writes by hand names the class, whose id is then
    // the one that core's table holds.
    const id = interned("blockr.dock2", "my_dock_plugin");
    expect(() => store.plugins.register({ id: { package: "blockr.dock2", id: "my_dock_plugin" } as PluginClassId })).not.toThrow();
    expect([...store.plugins.registered().keys()]).toEqual([id]);
    expect(store.plugins.registered().get(id)?.id).toBe(id);
  });

  test("a plugin class's members are of their kinds", () => {
    const store = createStoreWithCoreOptions();
    // As a package that writes its JS without types may register it.
    const register = (def: unknown) => store.plugins.register(def as PluginClass);
    const id = { package: "blockr.dock", id: "dock_plugin" };
    const named = "dock_plugin of blockr.dock";

    const state = { schema: {}, default: {} };
    expect(() => register({ id, state: { ...state, update: "views" } })).toThrow(
      `The plugin class "${named}" has a state whose update is no function.`,
    );
    expect(() => register({ id, state: { ...state, afterStep: [] } })).toThrow(
      `The plugin class "${named}" has a state whose afterStep is no function.`,
    );
    expect(() => register({ id, state: { ...state, migrate: 3 } })).toThrow(
      `The plugin class "${named}" has a state whose migrate is no function.`,
    );
    expect(() => register({ id, start: {} })).toThrow(`The plugin class "${named}" has a start that is no function.`);
    expect(() => register({ id, ui: "blockr.dock-dock" })).toThrow(`The plugin class "${named}" has a ui without a render() function.`);
    expect(() => register({ id, frontend: {} })).toThrow(`The plugin class "${named}" has a frontend without a render() function.`);
    expect(() => register({ id, frontend: { render: () => undefined, advanced: "sidebar" } })).toThrow(
      `The plugin class "${named}" has a frontend whose advanced is no function.`,
    );
    expect(() => register({ id, storage: { save: () => undefined } })).toThrow(
      `The plugin class "${named}" has a storage without a controls() function.`,
    );
    expect(() => register({ id, storage: { controls: () => [], subscribe: true } })).toThrow(
      `The plugin class "${named}" has a storage whose subscribe is no function.`,
    );
    expect(() => register({ id, storage: { controls: () => [], load: "board" } })).toThrow(
      `The plugin class "${named}" has a storage whose load is no function.`,
    );
    expect(() => register({ id, commands: { relayout: {} } })).toThrow(`The plugin class "${named}" gives commands that are no array.`);
    expect(() => register({ id, state: { schema: {} } })).toThrow(
      `The plugin class "${named}" gives a state without a schema and a default.`,
    );
    expect(store.plugins.registered()).toEqual(new Map());
  });

  test("a plugin class gives update, afterStep and migrate in its state alone, since the store calls them nowhere else", () => {
    const store = createStoreWithCoreOptions();
    // As a package that writes its JS without types may register it.
    const register = (def: unknown) => store.plugins.register(def as PluginClass);
    const { id, state } = dag;
    const named = "dag_plugin of blockr.dag";
    const update = () => [];

    // On a class without state, and on one with state alike.
    for (const given of [{ id, ui: drawn }, { id, ui: drawn, state }]) {
      expect(() => register({ ...given, update })).toThrow(`The plugin class "${named}" gives an update outside its state.`);
      expect(() => register({ ...given, afterStep: update })).toThrow(
        `The plugin class "${named}" gives an afterStep outside its state.`,
      );
      expect(() => register({ ...given, migrate: (old: Json) => old })).toThrow(
        `The plugin class "${named}" gives a migrate outside its state.`,
      );
    }
    expect(store.plugins.registered()).toEqual(new Map());
  });

  test("keeps the validator of a plugin class's state, and none for a class without state", () => {
    const registrations = createRegistrations();
    registrations.plugins.register(dag);
    const kept = storage(interned("blockr.core", "storage_plugin"));
    registrations.plugins.register(kept);

    expect(registrations.plugin(dag.id)?.validate?.({ positions: {} })).toEqual([]);
    expect(registrations.plugin(dag.id)?.validate?.({ positions: [] })).not.toEqual([]);
    expect(registrations.plugin(kept.id)).toBeDefined();
    expect(registrations.plugin(kept.id)?.validate).toBeUndefined();
  });

  test("registered() returns the same map until a registration changes it", () => {
    const store = createStoreWithCoreOptions();
    const before = store.plugins.registered();
    expect(store.plugins.registered()).toBe(before);

    const unregister = store.plugins.register(dock);
    const during = store.plugins.registered();
    expect(during).not.toBe(before);
    expect(during).toEqual(new Map([[dock.id, dock]]));

    unregister();
    expect(store.plugins.registered()).toEqual(before);
    expect(() => store.plugins.register(dock)).not.toThrow();
  });


  test("a board option without a UI module, or with an onChange that is no function, fails", () => {
    const store = createStoreWithCoreOptions();
    const seed = { id: SEED, label: "Seed", category: "Board options", schema: {}, default: 1 };
    // As a package that writes its JS without types may register them.
    const register = (def: unknown) => store.options.register(def as Option);

    expect(() => register(seed)).toThrow('The board option "seed of blockr.test" has no UI module with a render() function.');
    expect(() => register({ ...seed, ui: {} })).toThrow(
      'The board option "seed of blockr.test" has no UI module with a render() function.',
    );
    expect(() => register({ ...seed, ui: noUi, onChange: "dark" })).toThrow(
      'The onChange of the board option "seed of blockr.test" is no function.',
    );
    expect(() => register({ ...seed, ui: noUi, onChange: () => undefined })).not.toThrow();
  });

  test("a default that its schema refuses fails", () => {
    const store = createStoreWithCoreOptions();
    expect(() =>
      store.options.register({
        id: SEED,
        label: "Seed",
        category: "Board options",
        schema: { type: "integer" },
        default: "one",
        ui: noUi,
      }),
    ).toThrow(
      'The default of the board option "seed of blockr.test" fails its schema: Instance type "string" is invalid. Expected "integer".',
    );
    expect(() =>
      store.plugins.register({ ...dock, state: { schema: { type: "object" }, default: [] } }),
    ).toThrow(
      'The default of the state of the plugin class "dock_plugin of blockr.dock" fails its schema: Instance type "array" is invalid. Expected "object".',
    );
  });

  test("a board option whose scope is neither board nor user fails", () => {
    const store = createStoreWithCoreOptions();
    const seed = { id: SEED, label: "Seed", category: "Board options", schema: {}, default: 1, ui: noUi };
    // As a package that writes its JS without types may register it.
    const register = (def: unknown) => store.options.register(def as Option);

    expect(() => register({ ...seed, scope: "browser" })).toThrow(
      'The board option "seed of blockr.test" has the scope "browser", where a scope is "board" or "user".',
    );
    expect(() => register({ ...seed, scope: "board" })).not.toThrow();
  });

  test("a board option's migrate that is no function fails", () => {
    const store = createStoreWithCoreOptions();
    expect(() =>
      store.options.register({
        id: SEED,
        label: "Seed",
        category: "Board options",
        schema: { type: "integer" },
        default: 0,
        ui: noUi,
        migrate: "yes",
      } as unknown as Option),
    ).toThrow('The board option "seed of blockr.test" has a migrate that is no function.');
  });

  test("leaves a default that is a function to whatever needs the board option first", () => {
    const store = createStoreWithCoreOptions();
    const read = vi.fn(() => Promise.resolve<number>(25));
    const pageRows = interned("blockr.test", "page_rows");
    store.options.register({
      id: pageRows,
      label: "Rows a page shows",
      category: "Table options",
      schema: { type: "integer" },
      default: read,
      ui: noUi,
    });
    expect(read).not.toHaveBeenCalled();
    expect(store.options.registered().get(pageRows)?.default).toBe(read);
  });

  test("reads the draft a schema declares", () => {
    const store = createStoreWithCoreOptions();
    store.options.register({
      id: SEED,
      label: "Seed",
      category: "Board options",
      schema: { $schema: "http://json-schema.org/draft-07/schema#", type: "integer" },
      default: 1,
      ui: noUi,
    });
    expect(store.options.registered().get(SEED)?.default).toBe(1);
  });
});

test("the board's types are read-only", () => {
  // Never called: the compiler checks that each change fails.
  function change(board: Board, block: Block, stacked: Board["stacks"][string]): void {
    // @ts-expect-error: a board never changes in place.
    board.name = "Renamed";
    // @ts-expect-error: nor do its collections.
    board.blocks.a = head();
    // @ts-expect-error: nor what they hold.
    stacked.blocks[0] = "c";
    // @ts-expect-error: nor a block's state.
    block.state.n = 1;
  }
  expect(change).toBeTypeOf("function");
});
