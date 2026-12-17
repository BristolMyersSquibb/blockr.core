// The app's plugins on the CoreApi for tests: which run and of which class, as
// R's reply to hello names them, each from the module of its class, the
// storage whose controls a frontend draws, mounting a plugin's UI where a
// frontend places it, and what a frontend offers other plugins, the
// notifications they raise, which block has focus, which blocks and plugins
// are on screen, and showing a block or a plugin, and the board objects that
// the user selected.

import { describe, expect, test } from "vitest";
// The modules of core's own plugin classes, which the build bundles on their
// own.
// eslint-disable-next-line no-restricted-imports
import basicFrontend from "../modules/basic/index.tsx";
// eslint-disable-next-line no-restricted-imports
import editBoard from "../modules/edit-board/index.tsx";
import type { HelloReply, Lock } from "../protocol/index.ts";
import type { Option, PluginClass } from "../store/index.ts";
import { HELLO, stubCore } from "../stubs/index.ts";
import type { StubCoreOptions } from "../stubs/index.ts";
import { held } from "../testing/notifications.ts";
import { classModule, listedModules, noBoard, optionModule, pluginUi, refusedClass } from "../testing/plugins.ts";
import { logged } from "../testing/logged.ts";
import { withOptions, withoutPlugins, withPlugins } from "../testing/store.ts";
import type { GivenPlugin } from "../testing/store.ts";
import type { OptionId, PluginClassId } from "../types/board.ts";
import type { BoardObject, CoreApi, Notification, Raised } from "../types/core-api.ts";
import { idText, interned, nestedEntries, nestedRecord, nestedValue } from "../internal/index.ts";

// The classes of core's own plugins, which the app of the fixture hello runs.
const BASIC: PluginClassId = interned("blockr.core", "basic_frontend_plugin");
const FILE: PluginClassId = interned("blockr.core", "file_storage_plugin");
const EDIT: PluginClassId = interned("blockr.core", "edit_board_plugin");

// Core's board option n_rows, a board option of blockr.test's, which the
// tests here register, and one that no package defines.
const N_ROWS: OptionId = interned("blockr.core", "n_rows");
const ZOOM: OptionId = interned("blockr.test", "zoom");
const NOWHERE: OptionId = interned("blockr.test", "nowhere");

const saving: PluginClass = {
  id: interned("blockr.test", "session_plugin"),
  storage: { controls: () => [] },
};
const zoom: Option = {
  id: ZOOM,
  label: "Zoom",
  category: "View options",
  schema: { type: "number" },
  default: 1,
  ui: { render: () => undefined },
};

// A module for each renderer that the fixture's block classes name, which
// draws nothing.
const RENDERERS: Readonly<Record<string, unknown>> = Object.fromEntries(
  HELLO.block_registry.flatMap((entry) =>
    (entry.renderers ?? []).map((renderer) => [renderer.module, { api: 1, default: { render: () => undefined } }]),
  ),
);

// The CoreApi for tests on the board of the fixture hello, whose app runs core's
// plugins and the plugins given too, by the package and then by the id of each
// one's class, of the classes given, each the default export of its class's
// module, and whose reply names the board options given, each the default
// export of its module.
function stubbed(
  classes: readonly PluginClass[],
  plugins: Readonly<Record<string, Readonly<Record<string, GivenPlugin>>>>,
  options: StubCoreOptions & { readonly options?: readonly Option[] } = {},
  replied: HelloReply = HELLO,
) {
  const given = options.options ?? [];
  const listed = listedModules(classes);
  // The modules of the board options given, by package and then by id.
  const optionModules = nestedRecord(given.map(({ id, ...def }) => [id, optionModule(def)] as const));
  // The modules of the classes and the board options given and those that the
  // test gives, by package and then by id.
  const offered: Record<string, Record<string, unknown>> = {};
  for (const source of [listed.offered, optionModules, options.offered ?? {}]) {
    for (const [pkg, byId] of Object.entries(source)) offered[pkg] = { ...offered[pkg], ...byId };
  }
  return stubCore({
    ...options,
    hello: withOptions(
      given.map(({ id }) => id),
      withPlugins(plugins, replied),
    ),
    modules: { ...options.modules },
    offered,
  });
}

// Opens the fixture's board again, under another name, which starts core
// again, and resolves with the CoreApi of the board that opens.
async function reopen(s: Awaited<ReturnType<typeof stubCore>>): Promise<CoreApi> {
  await s.core.store.open(JSON.stringify({ ...HELLO.board, board: { ...HELLO.board.board, name: "Next" } }));
  await s.settled();
  return s.core;
}

describe("the plugins that run", () => {
  test("are the app's plugins that the reply names, which pluginClass() gives", async () => {
    const ui = pluginUi();
    const notes: PluginClass = { id: interned("blockr.test", "notes_plugin"), ui: ui.ui };
    // A class whose plugin draws with the ui of the notes' class.
    const report: PluginClass = { id: interned("blockr.test", "report_plugin"), ui: ui.ui };
    // The app saves through blockr.test's storage plugin in place of core's.
    const s = await stubbed(
      [notes, report, saving],
      {
        "blockr.test": {
          notes_plugin: { name: "Notes" },
          report_plugin: { name: "Report" },
          session_plugin: { name: "Session", storage: true },
        },
      },
      {},
      withoutPlugins(HELLO, FILE),
    );
    const { core } = s;

    // In the order of the reply, core's own first.
    expect([...core.plugins.appPlugins().keys()]).toEqual([BASIC, EDIT, notes.id, report.id, saving.id]);
    expect(core.plugins.appPlugins().get(report.id)).toEqual({ name: "Report" });
    expect(core.plugins.appPlugins().get(BASIC)).toEqual({ name: "Basic frontend" });
    expect(core.plugins.appPlugins().get(EDIT)).toEqual({ name: "Edit board" });
    expect(core.plugins.appPlugins()).toBe(core.plugins.appPlugins());
    // The default export of the class's module, under the id that R gives it.
    expect(core.plugins.pluginClass(report.id)).toEqual(report);
    expect(core.plugins.pluginClass(report.id).ui).toBe(ui.ui);
    expect(core.plugins.pluginClass(BASIC).frontend).toBe(basicFrontend.frontend);
    // Core's Edit board plugin has a ui alone, so that the board holds nothing
    // for it.
    expect(core.plugins.pluginClass(EDIT)).toEqual({ id: EDIT, ui: editBoard.ui });
    expect(nestedEntries(core.store.board().plugins).map(([id]) => id)).not.toContain(EDIT);
    expect(() => core.plugins.pluginClass(interned("blockr.gone", "gone_plugin"))).toThrow(
      'The app runs no plugin "gone_plugin of blockr.gone" on the open board.',
    );
    s.stop();
  });

  test("register the commands of their classes, which change their plugins' state", async () => {
    const notes: PluginClass = {
      id: interned("blockr.test", "notes_plugin"),
      state: { schema: { type: "object" }, default: { text: "" } },
      commands: [
        {
          id: "clear_notes",
          label: "Clear the notes",
          run: () => ({ patches: [{ op: "replace", path: "/plugins/blockr.test/notes_plugin/text", value: "" }] }),
        },
      ],
    };
    // The command, under the package of its class.
    const clear = interned("blockr.test", "clear_notes");
    const s = await stubbed([notes], { "blockr.test": { notes_plugin: { name: "Notes", state: { text: "To do" } } } });

    expect([...s.core.commands.registered().keys()]).toContain(clear);
    await s.core.commands.run(clear);
    expect(nestedValue(s.core.store.board().plugins, notes.id)).toEqual({ text: "" });

    // As each board opens, since an opening ends the commands of the board
    // before.
    const next = await reopen(s);
    expect([...next.commands.registered().keys()]).toContain(clear);
    s.stop();
  });

  test("open no board where the command registry refuses commands of their class, naming each in the line of the class's module", async () => {
    // The command registry registers the commands of a class under the class's
    // package, so the second command with the id "fine" clashes with the first.
    const clashing: PluginClass = {
      id: interned("blockr.test", "clashing_plugin"),
      commands: [
        { id: "fine", label: "Fine", run: () => ({}) },
        { id: "fine", label: "Fine again", run: () => ({}) },
        { id: "unlabelled", label: "", run: () => ({}) },
      ],
    };
    const reported = logged();
    await expect(stubbed([clashing], { "blockr.test": { clashing_plugin: { name: "Clashing" } } })).rejects.toThrow(
      noBoard(refusedClass(clashing.id, 'The command "fine of blockr.test" is registered already. The command "unlabelled of blockr.test" has no label.')),
    );
    reported.restore();
  });

  test("hand the commands of their classes the app's locks, the blockr options that R gives and ids in the shape that rand_id names", async () => {
    const got: { lock?: Lock; limit?: unknown } = {};
    const notes: PluginClass = {
      id: interned("blockr.test", "notes_plugin"),
      state: { schema: { type: "object" }, default: {} },
      commands: [
        {
          id: "add_note",
          label: "Add a note",
          preflight(_board, _args, { lock }) {
            got.lock = lock;
            return true;
          },
          prepare: (_board, _args, { blockrOption }) => blockrOption("notes_limit"),
          run(_board, limit, { mintId }) {
            got.limit = limit;
            return { patches: [{ op: "add", path: `/plugins/blockr.test/notes_plugin/${mintId(() => false)}`, value: "To do" }] };
          },
        },
      ],
    };
    const s = await stubbed(
      [notes],
      { "blockr.test": { notes_plugin: { name: "Notes", state: {} } } },
      { blockrOptions: { rand_id: "letters_8", notes_limit: 3 } },
      { ...HELLO, lock: { board: true, load: false } },
    );

    // Under the board lock, the store applies a patch inside a plugin's state,
    // which the plugin's commands lock themselves.
    await s.core.commands.run(interned("blockr.test", "add_note"));

    expect(got).toEqual({ lock: { board: true, load: false }, limit: 3 });
    const state = nestedValue(s.core.store.board().plugins, notes.id) as Readonly<Record<string, unknown>>;
    expect(Object.entries(state)).toEqual([[expect.stringMatching(/^[a-z]{8}$/), "To do"]]);
    s.stop();
  });

  test("open no board where the module of their class fails to load, declares another major of core's JS API, or gives a class that the store refuses, naming each module with its package", async () => {
    const reported = logged();
    const starting = stubCore({
      hello: withPlugins({
        "blockr.gone": { gone_plugin: { name: "Gone" } },
        "blockr.test": {
          old_plugin: { name: "Old" },
          bad_plugin: { name: "Bad" },
        },
      }),
      offered: {
        "blockr.test": {
          old_plugin: { api: 2, default: {} },
          bad_plugin: classModule({ start: "now" } as unknown as Omit<PluginClass, "id">),
        },
      },
    });
    const why = noBoard(
      "The module blockr.gone/gone_plugin.js of blockr.gone failed to load: The test gives no module blockr.gone/gone_plugin.js.",
      "The module blockr.test/old_plugin.js of blockr.test was built against major 2 of core's JS API, where core's is 1.",
      refusedClass({ package: "blockr.test", id: "bad_plugin" }, 'The plugin class "bad_plugin of blockr.test" has a start that is no function.'),
    );
    await expect(starting).rejects.toThrow(why);
    reported.restore();

    expect(reported.errors().map((line) => line.message)).toEqual([why]);
  });

  test("are the reply's plugins, whatever the opening board holds the state of", async () => {
    const dag: PluginClass = {
      id: interned("blockr.test", "dag_plugin"),
      state: { schema: { type: "object" }, default: { positions: {} } },
    };
    const kept: PluginClass = {
      id: interned("blockr.test", "kept_plugin"),
      state: { schema: { type: "object" }, default: { kept: false } },
    };
    const replied = withPlugins({ "blockr.test": { kept_plugin: { name: "Kept" } } });
    // An opening board that holds the state of a plugin that the app does not
    // run, and none for the plugin that it runs.
    const hello: HelloReply = {
      ...replied,
      board: {
        ...replied.board,
        board: { ...replied.board.board, plugins: { "blockr.test": { dag_plugin: { state: { positions: { a: { x: 1 } } }, version: 1 } } } },
      },
    };
    const s = await stubCore({ hello, ...listedModules([dag, kept]) });

    expect([...s.core.plugins.appPlugins().keys()]).toEqual([BASIC, FILE, EDIT, kept.id]);
    expect(s.core.store.board().plugins).toEqual({ "blockr.test": { kept_plugin: { kept: false } } });
    expect(() => s.core.plugins.pluginClass(dag.id)).toThrow(`The app runs no plugin "${idText(dag.id)}" on the open board.`);

    // The next board runs the same plugins.
    const next = await reopen(s);
    expect([...next.plugins.appPlugins().keys()]).toEqual([BASIC, FILE, EDIT, kept.id]);
    s.stop();
  });

  test("give a frontend the storage plugin whose controls it draws, by the id of its class beside its storage: the app's storage plugin, or none where the app runs none", async () => {
    // Core's own storage plugin, whose buttons save a download and open an
    // upload, where the app runs no other.
    const t = await stubCore();
    const own = t.core.plugins.storage();
    expect(own?.plugin).toBe(FILE);
    expect(own?.storage.controls({ core: t.core, plugin: FILE }).map((control) => control.id)).toEqual(["save", "open"]);
    // It gives the same object while the board is open, and an equal one
    // as the next board opens.
    expect(t.core.plugins.storage()).toBe(own);
    expect(Object.isFrozen(own)).toBe(true);
    expect((await reopen(t)).plugins.storage()).toEqual(own);
    expect([...t.core.plugins.appPlugins().keys()]).toEqual([BASIC, FILE, EDIT]);
    t.stop();

    // The storage plugin that takes the place of core's own.
    const s = await stubbed([saving], { "blockr.test": { session_plugin: { name: "Session", storage: true } } }, {}, withoutPlugins(HELLO, FILE));
    expect(s.core.plugins.storage()).toEqual({ plugin: saving.id, storage: saving.storage });
    expect(s.core.plugins.storage()?.storage).toBe(saving.storage);
    s.stop();

    const u = await stubCore({ hello: withoutPlugins(HELLO, FILE) });
    expect(u.core.plugins.storage()).toBeUndefined();
    expect([...u.core.plugins.appPlugins().keys()]).toEqual([BASIC, EDIT]);
    u.stop();
  });
});

describe("mounting a plugin's UI", () => {
  test("calls the ui of its class, with CoreApi, the id of the class and a signal, until the work in which the frontend called the cleanup is done", async () => {
    const ui = pluginUi();
    const notes: PluginClass = { id: interned("blockr.test", "notes_plugin"), ui: ui.ui };
    const report: PluginClass = { id: interned("blockr.test", "report_plugin"), ui: ui.ui };
    const s = await stubbed([notes, report], { "blockr.test": { notes_plugin: { name: "Notes" }, report_plugin: { name: "Report" } } });
    const first = document.createElement("div");
    const second = document.createElement("div");

    // One ui draws the plugin of each class that holds it, by the id that it
    // gets.
    const end = s.core.mountPlugin(first, notes.id);
    s.core.mountPlugin(second, report.id);
    await s.settled();

    expect(ui.renders.map((render) => render.plugin)).toEqual([notes.id, report.id]);
    expect(ui.renders[0]?.core).toBe(s.core);
    expect([first.textContent, second.textContent]).toEqual(["Notes", "Report"]);

    end();
    expect(ui.renders[0]?.signal.aborted).toBe(false);
    await s.settled();
    expect(ui.renders[0]?.signal.aborted).toBe(true);
    expect(ui.cleanups()).toBe(1);
    expect(first.childNodes).toHaveLength(0);

    // The next board ends every mount of the board before.
    const next = await reopen(s);
    expect(ui.renders[1]?.signal.aborted).toBe(true);
    expect(ui.cleanups()).toBe(2);
    expect(() => s.core.mountPlugin(first, notes.id)).not.toThrow();
    expect(next).not.toBe(ui.renders[0]?.core);
    s.stop();
  });

  test("throws for a plugin that the app does not run or whose class has no ui, and leaves the element empty where its ui fails, raising why", async () => {
    const broken: PluginClass = {
      id: interned("blockr.test", "broken_plugin"),
      ui: {
        render: () => {
          throw new Error("boom");
        },
      },
    };
    const s = await stubbed(
      [saving, broken],
      { "blockr.test": { session_plugin: { name: "Session", storage: true }, broken_plugin: { name: "Broken" } } },
      {},
      withoutPlugins(HELLO, FILE),
    );
    const el = (): HTMLElement => document.createElement("div");

    expect(() => s.core.mountPlugin(el(), interned("blockr.test", "nowhere_plugin"))).toThrow(
      'The app runs no plugin "nowhere_plugin of blockr.test" on the open board.',
    );
    expect(() => s.core.mountPlugin(el(), saving.id)).toThrow(
      'The class of the plugin "session_plugin of blockr.test" has no ui to mount.',
    );
    expect(() => s.core.mountPlugin(el(), BASIC)).toThrow(
      'The class of the plugin "basic_frontend_plugin of blockr.core" has no ui to mount.',
    );

    const reported = logged();
    const failing = el();
    s.core.mountPlugin(failing, broken.id);
    await s.settled();
    reported.restore();

    expect(failing.textContent).toBe("");
    expect(held(s.core, (n) => n.about !== undefined && "plugin" in n.about)).toEqual([
      {
        severity: "error",
        message: 'The ui of the plugin class "broken_plugin of blockr.test" failed in render(): boom',
        source: {
          kind: "core",
          code: "module_failed",
          module: { object: { plugin: broken.id }, package: "blockr.test" },
        },
        about: { plugin: broken.id },
      },
    ]);
    expect(reported.errors()).toHaveLength(1);
    s.stop();
  });

  test("adds the board options that the plugin's class requires before render(), and where one does not go onto the board, leaves the UI's element empty and raises why about the board option, and that the UI cannot draw about the plugin", async () => {
    const seen: unknown[] = [];
    const ui = {
      render({ core }: { core: CoreApi }) {
        seen.push(nestedValue(core.store.board().options, ZOOM));
        return undefined;
      },
    };
    const zoomed: PluginClass = { id: interned("blockr.test", "notes_plugin"), ui };
    const needy: PluginClass = { id: interned("blockr.test", "needy_plugin"), ui };
    const reported = logged();
    const s = await stubbed(
      [zoomed, needy],
      { "blockr.test": { notes_plugin: { name: "Notes", options: [ZOOM] }, needy_plugin: { name: "Needy", options: [NOWHERE] } } },
      { options: [zoom] },
    );
    const fine = document.createElement("div");
    const failing = document.createElement("div");
    s.core.mountPlugin(fine, zoomed.id);
    s.core.mountPlugin(failing, needy.id);
    await s.settled();
    reported.restore();

    expect(seen).toEqual([1]);
    expect(failing.textContent).toBe("");
    expect(held(s.core, (n) => n.source.kind === "core").map((n) => [n.source, n.about, n.message])).toEqual([
      [
        { kind: "core", code: "board_option_failed" },
        { option: NOWHERE },
        'The board option "nowhere of blockr.test", which the plugin class "needy_plugin of blockr.test" requires, is defined by no package loaded.',
      ],
      [
        { kind: "core", code: "module_failed", module: { object: { plugin: needy.id }, package: "blockr.test" } },
        { plugin: needy.id },
        'Without the board option "nowhere of blockr.test", the ui of the plugin class "needy_plugin of blockr.test" cannot draw.',
      ],
    ]);
    s.stop();
  });
});

describe("what a frontend offers other plugins", () => {
  test("holds each notification that a plugin raises until it withdraws it, from the plugin and about the plugin unless it names another board object, hands every subscriber those that hold, and holds none once the next board opens", async () => {
    const s = await stubCore();
    const { core } = s;
    const heard: (readonly Notification[])[] = [];
    core.notifications.subscribe((all) => heard.push(all));
    const off = core.notifications.subscribe((all) => heard.push(all));
    const before = core.notifications.get();

    const saved = core.notifications.notify(FILE, { severity: "message", code: "saved", message: "Saved." });
    off();
    core.notifications.notify(FILE, { severity: "error", code: "share_failed", message: "Not shared.", about: { block: "b" } });
    core.notifications.notify(FILE, { severity: "warning", code: "quota", message: "Almost full.", about: null });
    const all = core.notifications.get();
    const source = { kind: "module", module: { object: { plugin: FILE }, package: "blockr.core" } } as const;
    expect(all).toHaveLength(before.length + 3);
    expect(all.slice(before.length)).toEqual([
      {
        id: expect.any(String) as string,
        severity: "message",
        message: "Saved.",
        source: { ...source, code: "saved" },
        about: { plugin: FILE },
      },
      {
        id: expect.any(String) as string,
        severity: "error",
        message: "Not shared.",
        source: { ...source, code: "share_failed" },
        about: { block: "b" },
      },
      {
        id: expect.any(String) as string,
        severity: "warning",
        message: "Almost full.",
        source: { ...source, code: "quota" },
      },
    ]);
    expect(heard.map((notifications) => notifications.length)).toEqual([
      before.length + 1,
      before.length + 1,
      before.length + 2,
      before.length + 3,
    ]);
    expect(Object.isFrozen(all)).toBe(true);
    expect(Object.isFrozen(all.at(-1))).toBe(true);
    expect(Object.isFrozen(all.at(-1)?.source)).toBe(true);
    expect(Object.isFrozen(all.at(-2)?.about)).toBe(true);
    expect(core.notifications.get()).toBe(all);

    saved();
    saved();
    expect(core.notifications.get().map((n) => n.message).slice(before.length)).toEqual(["Not shared.", "Almost full."]);
    expect(heard).toHaveLength(5);

    await reopen(s);
    expect(heard.at(-1)).toEqual([]);
    expect(s.core.notifications.get().some((n) => n.source.kind === "module")).toBe(false);
    // The board before ends with its notifications, so a plugin raises none
    // there.
    const late = core.notifications.notify(FILE, { severity: "warning", code: "late", message: "Late." });
    late();
    expect(core.notifications.get()).toEqual([]);
    s.stop();
  });

  test("refuses a notification whose members are of the wrong kind", async () => {
    const s = await stubCore();
    const { notifications } = s.core;
    const base = { severity: "message", code: "saved", message: "Saved." } as const;
    const refused =
      (given: unknown, plugin: unknown = FILE): (() => void) =>
      () => {
        notifications.notify(plugin as PluginClassId, given as Raised);
      };
    expect(refused({ ...base, severity: "fatal" })).toThrow(
      'The severity of a notification is "message", "warning" or "error", not "fatal".',
    );
    expect(refused({ ...base, message: 1 })).toThrow("The message of a notification is a string, not 1.");
    expect(refused({ ...base, code: "" })).toThrow('The code of a notification is a non-empty string, as "render_failed", not "".');
    const part =
      "A notification concerns one board object, as { block: \"a\" }: a block, a link, a stack, a board option or a plugin, or null for the board, not";
    expect(refused({ ...base, about: { block: "b", link: "ab" } })).toThrow(`${part} {"block":"b","link":"ab"}.`);
    expect(refused({ ...base, about: { row: "b" } })).toThrow(`${part} {"row":"b"}.`);
    expect(refused({ ...base, about: { block: "" } })).toThrow(`${part} {"block":""}.`);
    expect(refused({ ...base, about: "b" })).toThrow(`${part} "b".`);
    expect(refused("Saved.")).toThrow('A notification is an object, not "Saved.".');
    expect(refused(base, "")).toThrow(
      'A plugin\'s notification names a plugin by the id of its class, as core.id("blockr.dag", "dag_plugin") gives it, not by "".',
    );
    s.stop();
  });

  test("holds nothing of a notification about a block, a link or a stack that the board does not hold, which the work that raises it can outlive, logging it at debug, and logs at error one about a board object that it has never held, and one that a plugin that the app does not run raises", async () => {
    const s = await stubCore();
    const { notifications } = s.core;
    // The link "ab" leaves with its block.
    s.core.store.apply({ blocks: { rm: ["b"] } });
    await s.settled();
    const before = notifications.get();
    const heard: (readonly Notification[])[] = [];
    notifications.subscribe((all) => heard.push(all));

    const reported = logged();
    const base = { severity: "error", code: "share_failed", message: "Not shared." } as const;
    const raised = [
      notifications.notify(FILE, { ...base, about: { block: "b" } }),
      notifications.notify(FILE, { ...base, about: { link: "ab" } }),
      notifications.notify(FILE, { ...base, about: { block: "nowhere" } }),
      notifications.notify(FILE, { ...base, about: { stack: "nowhere" } }),
      notifications.notify(FILE, { ...base, about: { option: NOWHERE } }),
      notifications.notify(FILE, { ...base, about: { plugin: saving.id } }),
      notifications.notify(saving.id, base),
    ];
    for (const withdraw of raised) withdraw();
    const lines = reported.lines();
    reported.restore();
    expect(notifications.get()).toBe(before);
    expect(heard).toEqual([]);
    expect(lines.filter((line) => line.level === "debug").map((line) => line.message)).toEqual([
      `Core drops a notification that the plugin "${idText(FILE)}" raised about the block "b", which has left the board.`,
      `Core drops a notification that the plugin "${idText(FILE)}" raised about the link "ab", which has left the board.`,
    ]);
    expect(lines.filter((line) => line.level === "error").map((line) => line.message)).toEqual([
      `Core drops a notification that the plugin "${idText(FILE)}" raised about the block "nowhere", which the board has never held.`,
      `Core drops a notification that the plugin "${idText(FILE)}" raised about the stack "nowhere", which the board has never held.`,
      `Core drops a notification that the plugin "${idText(FILE)}" raised about the board option "nowhere of blockr.test", which no loaded package defines.`,
      `Core drops a notification that the plugin "${idText(FILE)}" raised about the plugin "session_plugin of blockr.test", which the app does not run.`,
      'Core drops a notification that the plugin "session_plugin of blockr.test" raised, which the app does not run.',
    ]);
    s.stop();
  });

  test("gives a log whose lines name the package given, and refuses one that is no non-empty string", async () => {
    const s = await stubCore();
    const reported = logged();
    s.core.log("blockr.dock").warn("Careful.", { "blockr.block.id": "a" });
    reported.restore();
    expect(reported.lines().map(({ level, package: pkg, message, attributes }) => ({ level, package: pkg, message, attributes }))).toEqual([
      { level: "warn", package: "blockr.dock", message: "Careful.", attributes: { "blockr.block.id": "a" } },
    ]);
    for (const pkg of ["", 1, null]) {
      expect(() => s.core.log(pkg as string)).toThrow(
        `A log names the package whose lines it writes, as core.log("blockr.dock"), not ${JSON.stringify(pkg)}.`,
      );
    }
    s.stop();
  });

  test("gives a block of the board focus, which goes back to none where the block leaves the board, and is none as the next board opens", async () => {
    const s = await stubCore();
    const { core } = s;
    const heard: (string | null)[] = [];
    core.focus.subscribe((block) => heard.push(block));
    expect(core.focus.get()).toBeNull();

    core.focus.set("b");
    core.focus.set("b");
    expect(core.focus.get()).toBe("b");
    expect(() => {
      core.focus.set("nowhere");
    }).toThrow('The board holds no block "nowhere" to give focus to.');

    core.store.apply({ blocks: { rm: ["b"] } });
    expect(core.focus.get()).toBeNull();
    expect(heard).toEqual(["b", null]);

    core.focus.set("a");
    const next = await reopen(s);
    expect(next.focus.get()).toBeNull();
    s.stop();
  });

  test("holds the blocks and plugins on screen as the frontend sets them, none until it does, and none as the next board opens", async () => {
    const s = await stubCore();
    const { core } = s;
    const heard: unknown[] = [];
    core.onScreen.subscribe((shown) => heard.push(shown));
    expect(core.onScreen.get()).toBeNull();

    const given = { blocks: ["a", "b"], plugins: [EDIT] };
    core.onScreen.set(given);
    const first = core.onScreen.get();
    expect(first).toEqual({ blocks: ["a", "b"], plugins: [EDIT] });
    // Core keeps a copy, which the frontend's arrays do not change, and the
    // same object while the frontend sets the same ids, in whatever order.
    given.blocks.push("c");
    core.onScreen.set({ blocks: ["b", "a"], plugins: [EDIT] });
    expect(core.onScreen.get()).toBe(first);
    expect(first).toEqual({ blocks: ["a", "b"], plugins: [EDIT] });

    core.onScreen.set({ blocks: ["a"], plugins: [] });
    expect(heard).toEqual([
      { blocks: ["a", "b"], plugins: [EDIT] },
      { blocks: ["a"], plugins: [] },
    ]);
    for (const given of [null, {}, { blocks: ["a"] }, { blocks: "a", plugins: [] }, { blocks: [1], plugins: [] }]) {
      expect(() => {
        core.onScreen.set(given as never);
      }).toThrow(
        `A frontend says what is on screen as { blocks: ["a"], plugins: [core.id("blockr.md", "md_plugin")] }, not ${JSON.stringify(given)}.`,
      );
    }

    const next = await reopen(s);
    expect(next.onScreen.get()).toBeNull();
    s.stop();
  });

  test("has core ask R for an output in a plugin's UI while onScreen holds the plugin, for one on the frontend's page while it holds the block, and for one outside the page whatever it holds", async () => {
    // The frontend draws a card with Head's output on its page and places the
    // report, whose UI holds the output of Wide sepals in a shadow root. A
    // popover at the end of the page's body holds the output of Iris.
    const page = document.createElement("div");
    const popover = document.createElement("div");
    document.body.append(page, popover);
    const report: PluginClass = {
      id: interned("blockr.test", "report_plugin"),
      ui: {
        render({ el, core }) {
          const figure = document.createElement("figure");
          el.attachShadow({ mode: "open" }).append(figure);
          return core.mountOutput(figure, "d");
        },
      },
    };
    const s = await stubbed([report], { "blockr.test": { report_plugin: { name: "Report" } } }, {
      el: page,
      modules: RENDERERS,
      offered: {
        "blockr.core": {
          basic_frontend_plugin: classModule({
            frontend: {
              render({ el, core }) {
                const shown = core.scheduler.demand("blockr.test", ["a", "b", "d"]);
                const card = document.createElement("article");
                const section = document.createElement("section");
                el.append(card, section);
                core.onScreen.set({ blocks: [], plugins: [] });
                const stops = [core.mountOutput(card, "b"), core.mountPlugin(section, report.id), core.mountOutput(popover, "a")];
                return () => {
                  for (const stop of stops) stop();
                  shown.release();
                };
              },
            },
          }),
        },
      },
    });
    await s.settled();
    const asked = (): string[] => s.sent.flatMap((request) => (request.kind === "output" ? [request.block] : []));
    expect(asked()).toEqual(["a"]);

    s.core.onScreen.set({ blocks: ["b"], plugins: [] });
    await s.settled();
    expect(asked()).toEqual(["a", "b"]);

    // The output of Wide sepals sits in the report's UI, so it waits for the
    // report, whatever onScreen holds of its block.
    s.core.onScreen.set({ blocks: ["b", "d"], plugins: [] });
    await s.settled();
    expect(asked()).toEqual(["a", "b"]);

    s.core.onScreen.set({ blocks: [], plugins: [report.id] });
    await s.settled();
    expect(asked()).toEqual(["a", "b", "d"]);
    s.stop();
  });

  test("has the frontend show a block or a plugin through the show() of its module, giving a block focus, and resolves once that has", async () => {
    const el = document.createElement("div");
    const asked: { object: unknown; el: boolean; board: string }[] = [];
    let finish = (): void => undefined;
    const s = await stubCore({
      el,
      offered: {
        "blockr.core": {
          basic_frontend_plugin: classModule({
            frontend: {
              render: () => undefined,
              show({ object, el: at, core: given }: { object: unknown; el: HTMLElement; core: CoreApi }) {
                asked.push({ object, el: at === el, board: given.store.board().name });
                return new Promise<void>((resolve) => {
                  finish = resolve;
                });
              },
            },
          }),
        },
      },
    });
    await s.settled();
    const { core } = s;

    let done = false;
    const showing = core.show({ block: "b" }).then(() => {
      done = true;
    });
    expect(core.focus.get()).toBe("b");
    await Promise.resolve();
    expect(done).toBe(false);
    finish();
    await showing;
    expect(done).toBe(true);

    // A plugin takes no focus from the block.
    const plugin = core.show({ plugin: EDIT });
    finish();
    await plugin;
    expect(core.focus.get()).toBe("b");
    expect(asked).toEqual([
      { object: { block: "b" }, el: true, board: "Iris review" },
      { object: { plugin: EDIT }, el: true, board: "Iris review" },
    ]);
    s.stop();
  });

  test("shows no block that the board does not hold, nor a plugin that the app does not run or whose class has no ui, nor anything else", async () => {
    const s = await stubCore();
    const { core } = s;
    expect(() => core.show({ block: "nowhere" })).toThrow('The board holds no block "nowhere" to show.');
    expect(() => core.show({ plugin: BASIC })).toThrow(`The class of the plugin "${idText(BASIC)}" has no ui to show.`);
    expect(() => core.show({ plugin: interned("blockr.test", "nowhere_plugin") })).toThrow(
      'The app runs no plugin "nowhere_plugin of blockr.test" on the open board.',
    );
    for (const given of [null, "b", { stack: "s" }, { block: "b", plugin: EDIT }, { block: 1 }]) {
      expect(() => core.show(given as never)).toThrow(
        `Core shows a block or a plugin, as { block: "a" } or { plugin: core.id("blockr.md", "md_plugin") }, not ${JSON.stringify(given)}.`,
      );
    }
    expect(core.focus.get()).toBeNull();

    // Where no frontend draws the board, it gives a block focus alone.
    await core.show({ block: "a" });
    expect(core.focus.get()).toBe("a");
    s.stop();
  });

  test("rejects with why the frontend's show() failed, and shows nothing once the next board has opened", async () => {
    const el = document.createElement("div");
    const asked: unknown[] = [];
    const s = await stubCore({
      el,
      offered: {
        "blockr.core": {
          basic_frontend_plugin: classModule({
            frontend: {
              render: () => undefined,
              show({ object }: { object: unknown }) {
                asked.push(object);
                throw new Error("No room.");
              },
            },
          }),
        },
      },
    });
    await s.settled();
    const before = s.core;
    await expect(before.show({ block: "b" })).rejects.toThrow(`The frontend of the plugin class "${idText(BASIC)}" failed in show(): No room.`);

    await reopen(s);
    await before.show({ block: "b" });
    expect(asked).toEqual([{ block: "b" }]);
    expect(s.core.focus.get()).toBeNull();
    s.stop();
  });
});

describe("the board objects that the user selected", () => {
  test("holds the board objects that a plugin selects, a copy of each once in the order given, nothing as a board opens, and nothing as the next board opens", async () => {
    const s = await stubCore();
    const { core } = s;
    const heard: (readonly BoardObject[])[] = [];
    core.selection.subscribe((objects) => heard.push(objects));
    const unheard: (readonly BoardObject[])[] = [];
    const off = core.selection.subscribe((objects) => unheard.push(objects));
    off();
    expect(core.selection.get()).toEqual([]);

    // The Edit board plugin keeps no state, which the board would hold, and
    // is selected as a plugin that the app runs.
    const given: { block: string }[] = [{ block: "a" }];
    core.selection.set([...given, { link: "ab" }, { stack: "s1" }, { option: N_ROWS }, { plugin: EDIT }]);
    const first = core.selection.get();
    expect(first).toEqual([{ block: "a" }, { link: "ab" }, { stack: "s1" }, { option: N_ROWS }, { plugin: EDIT }]);
    expect(Object.isFrozen(first)).toBe(true);
    expect(first.every((object) => Object.isFrozen(object))).toBe(true);
    // Core keeps a copy, which the plugin's objects do not change, and the
    // same array while the plugin selects the same board objects, in
    // whatever order and however often, a board option named by a record of
    // its package and its id included, as a plugin in plain JS may name it.
    for (const object of given) object.block = "b";
    const record = { package: "blockr.core", id: "n_rows" } as OptionId;
    core.selection.set([{ plugin: EDIT }, { option: record }, { stack: "s1" }, { link: "ab" }, { block: "a" }, { block: "a" }]);
    expect(core.selection.get()).toBe(first);
    expect(first[0]).toEqual({ block: "a" });
    expect(first.find((object) => "option" in object)).toEqual({ option: N_ROWS });

    core.selection.set([{ block: "c" }, { link: "bc" }, { block: "c" }]);
    expect(core.selection.get()).toEqual([{ block: "c" }, { link: "bc" }]);
    core.selection.set([]);
    expect(core.selection.get()).toEqual([]);
    expect(heard).toEqual([first, [{ block: "c" }, { link: "bc" }], []]);
    expect(unheard).toEqual([]);

    core.selection.set([{ block: "a" }]);
    const next = await reopen(s);
    expect(next.selection.get()).toEqual([]);
    s.stop();
  });

  test("holds a block and a link of the same id as two board objects", async () => {
    const s = await stubCore();
    const { core } = s;
    await core.commands.run(interned("blockr.core", "add_block"), { registry_id: { package: "blockr.core", id: "head_block" }, id: "ab" });
    const heard: (readonly BoardObject[])[] = [];
    core.selection.subscribe((objects) => heard.push(objects));

    core.selection.set([{ block: "ab" }, { link: "ab" }, { block: "ab" }]);
    const both = core.selection.get();
    expect(both).toEqual([{ block: "ab" }, { link: "ab" }]);
    core.selection.set([{ link: "ab" }, { block: "ab" }]);
    expect(core.selection.get()).toBe(both);
    core.selection.set([{ link: "ab" }]);
    core.selection.set([{ block: "ab" }]);
    expect(heard).toEqual([both, [{ link: "ab" }], [{ block: "ab" }]]);
    s.stop();
  });

  test("refuses what is no array of board objects, and a board object that the board does not hold, keeping what it selected", async () => {
    const s = await stubbed([], {}, { options: [zoom] });
    const { core } = s;
    core.selection.set([{ block: "a" }]);
    const selected = core.selection.get();
    const heard: (readonly BoardObject[])[] = [];
    core.selection.subscribe((objects) => heard.push(objects));

    for (const given of [null, { block: "a" }, [null], ["a"], [{}], [{ block: 1 }], [{ block: "" }], [{ block: "a", link: "ab" }], [{ node: "a" }]]) {
      expect(() => {
        core.selection.set(given as never);
      }).toThrow(`A selection is an array of board objects, as [{ block: "a" }, { link: "ab" }], not ${JSON.stringify(given)}.`);
    }
    const lacking: [BoardObject, string][] = [
      [{ block: "nowhere" }, 'The board holds no block "nowhere" to select.'],
      [{ link: "nowhere" }, 'The board holds no link "nowhere" to select.'],
      [{ stack: "nowhere" }, 'The board holds no stack "nowhere" to select.'],
      // A board option that a package defines, but whose value the board
      // lacks.
      [{ option: ZOOM }, 'The board holds no board option "zoom of blockr.test" to select.'],
      [{ plugin: interned("blockr.test", "nowhere_plugin") }, 'The app runs no plugin "nowhere_plugin of blockr.test" to select.'],
    ];
    for (const [object, why] of lacking) {
      expect(() => {
        core.selection.set([{ block: "b" }, object]);
      }).toThrow(why);
    }
    expect(core.selection.get()).toBe(selected);
    expect(heard).toEqual([]);
    s.stop();
  });

  test("drops each board object that leaves the board from the selection, at once for a change that removes several", async () => {
    const s = await stubCore();
    const { core } = s;
    const heard: (readonly BoardObject[])[] = [];
    core.selection.subscribe((objects) => heard.push(objects));
    core.selection.set([{ block: "a" }, { link: "ab" }, { link: "bc" }, { stack: "s1" }, { option: N_ROWS }, { plugin: EDIT }]);
    heard.length = 0;

    // A change that removes no selected board object leaves the selection.
    core.store.apply({ name: "Renamed" });
    expect(heard).toEqual([]);

    // Removing a block removes the links into and out of it, as ab.
    core.store.apply({ blocks: { rm: ["a"] } });
    core.store.apply({ stacks: { rm: ["s1"] } });
    core.store.apply({ options: { unset: [N_ROWS] } });
    expect(heard).toEqual([
      [{ link: "bc" }, { stack: "s1" }, { option: N_ROWS }, { plugin: EDIT }],
      [{ link: "bc" }, { option: N_ROWS }, { plugin: EDIT }],
      [{ link: "bc" }, { plugin: EDIT }],
    ]);
    expect(core.selection.get()).toEqual([{ link: "bc" }, { plugin: EDIT }]);
    // An undo brings the block back onto the board, but not into the
    // selection.
    core.store.undo();
    core.store.undo();
    expect(core.selection.get()).toEqual([{ link: "bc" }, { plugin: EDIT }]);
    s.stop();
  });
});
