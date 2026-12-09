// Board actions on the CoreApi for tests: those that core registers, its own and
// those that the classes of the app's plugins list, a class's board action
// that breaks a rule, for which core opens no board, the board actions that
// on() gives for a target, the menu of a target, which the CoreApi for tests
// drives by the labels of its rows, and triggering a board action, one that
// asks the user nothing and one with a quick action.

import { describe, expect, test } from "vitest";
import type { HelloReply } from "../protocol/index.ts";
import type { Delta, PluginClass } from "../store/index.ts";
import { HELLO, stubCore } from "../stubs/index.ts";
import type { StubMenu } from "../stubs/index.ts";
import { logged } from "../testing/logged.ts";
import { held, notificationCode } from "../testing/notifications.ts";
import { listedModules, noBoard, refusedClass } from "../testing/plugins.ts";
import { withPlugins } from "../testing/store.ts";
import type { Board, BoardActionId } from "../types/board.ts";
import type { CoreApi, MenuOpts, Notification } from "../types/core-api.ts";
import { interned, nestedRecord } from "../internal/index.ts";
import type { BoardAction, CommandCall, Target } from "./actions.ts";
import type { QuickLevel } from "./quick.ts";

// Core's board actions on the block b, which come first in every menu of it,
// and on the board. Links feed every input of b, and the stack s1 holds it.
const ON_BLOCK = ofCore(
  "append_block_action",
  "add_link_action",
  "add_stack_action",
  "rename_action",
  "edit_inputs_action",
  "remove_from_stack_action",
  "copy_block_id_action",
  "remove_block_action",
);
const ON_BOARD = ofCore("add_block_action", "add_link_action", "add_stack_action");

// The element that the user triggers from, which a trigger() needs.
const el = document.body;

// A board action as a plugin class defines it, without the package, which core
// sets to that of the class as it registers the class.
type Definition = Omit<BoardAction, "package">;

// A board action of blockr.test on the kinds of target given, labelled by its
// name, which runs no batch unless `more` gives a run of its own.
function action(name: string, on: BoardAction["on"], more: Partial<Definition> = {}): Definition {
  return { id: `${name}_action`, label: name, on, category: "test", run: () => undefined, ...more };
}

// A plugin class of blockr.test, which lists the board actions given.
function listing(name: string, boardActions: readonly unknown[], more: Partial<PluginClass> = {}): PluginClass {
  return { id: interned("blockr.test", `${name}_plugin`), boardActions: boardActions as readonly Omit<BoardAction, "package">[], ...more };
}

// The CoreApi for tests on the board of the fixture hello, whose app runs core's
// plugins and one of each class given, after core's.
// The app runs the classes of each package together, in the order given, and
// the packages in the order of their first classes.
function stubbed(classes: readonly PluginClass[], replied: HelloReply = HELLO) {
  return stubCore({
    hello: withPlugins(nestedRecord(classes.map(({ id }) => [id, { name: id.id }] as const)), replied),
    ...listedModules(classes),
  });
}

// A board action by its package and its id, as a caller names it.
function nameOf(action: Pick<BoardAction, "package" | "id">): { package: string; id: string } {
  return { package: action.package, id: action.id };
}

function ids(actions: readonly BoardAction[]): { package: string; id: string }[] {
  return actions.map(nameOf);
}

// Core's board actions with the ids given, by their package and their ids.
function ofCore(...given: readonly string[]): { package: string; id: string }[] {
  return given.map((id) => ({ package: "blockr.core", id }));
}

// A board action of blockr.test by its package and its id, which core gives it
// as it registers the class that lists it.
function ofTest(action: Pick<Definition, "id">): BoardActionId {
  return interned("blockr.test", action.id);
}

describe("the board actions that core registers", () => {
  test("are core's own, then those that each plugin class lists, in the order of the app's plugins and as each class lists them, as each board opens", async () => {
    const one = action("one", ["block"]);
    const two = action("two", ["block", "board"]);
    const three = action("three", ["block"]);
    const s = await stubbed([listing("first", [one, two]), listing("second", [three])]);

    expect(ids(s.core.boardActions.on({ block: "b" }))).toEqual([...ON_BLOCK, ofTest(one), ofTest(two), ofTest(three)]);
    expect(ids(s.core.boardActions.on({ board: true }))).toEqual([...ON_BOARD, ofTest(two)]);
    // Core holds the board action as the class gives it, with the package of
    // the class, which it sets.
    expect(s.core.boardActions.on({ board: true }).at(-1)).toEqual({ ...two, package: "blockr.test" });

    // Opening a board ends the board actions of the board before, and core
    // registers them again for the next.
    await s.core.store.open(JSON.stringify(HELLO.board));
    await s.settled();
    expect(ids(s.core.boardActions.on({ block: "b" }))).toEqual([...ON_BLOCK, ofTest(one), ofTest(two), ofTest(three)]);
    s.stop();
  });

  test.each<[string, Partial<Definition> & Readonly<Record<string, unknown>>, string]>([
    ["has an empty on", { on: [] }, 'gives the board action "faulty_action", whose on is empty, so that no menu would offer it.'],
    [
      "has run beside quick",
      { quick: () => ({ rows: [] }) },
      'gives the board action "faulty_action", which has run beside quick, while run is for a board action that asks the user nothing.',
    ],
    [
      "has run beside advanced",
      { advanced: { render: () => () => undefined } },
      'gives the board action "faulty_action", which has run beside advanced, while run is for a board action that asks the user nothing.',
    ],
    [
      "has none of run, quick and advanced",
      { run: undefined },
      'gives the board action "faulty_action", which has none of run, quick and advanced.',
    ],
    [
      "has an advanced without render()",
      { run: undefined, advanced: { draw: () => undefined } as unknown as BoardAction["advanced"] },
      'gives the board action "faulty_action", whose advanced has no render() function.',
    ],
    [
      "has a role that is no string",
      { role: 3 as unknown as string },
      'gives the board action "faulty_action", whose role 3 is no role\'s id, as "append_block_role".',
    ],
  ])("open no board where a class's board action %s, and say why, naming the class's module with its package", async (_rule, given, message) => {
    const cls = listing("faulty", [action("fine", ["board"]), { ...action("faulty", ["block"]), ...given }]);
    const why = noBoard(refusedClass(cls.id, `The plugin class "faulty_plugin of blockr.test" ${message}`));
    const reported = logged();
    await expect(stubbed([cls])).rejects.toThrow(why);
    reported.restore();

    expect(reported.errors().map((line) => line.message)).toEqual([why]);
  });

  test("open no board where a class's board action has the id of one that the class lists before it, or that a class of its package lists before it, naming the module of each such class", async () => {
    const twice = listing("twice", [action("same", ["board"]), action("same", ["block"])]);
    const first = listing("first", [action("taken", ["board"])]);
    const second = listing("second", [action("taken", ["block"]), action("free", ["board"])]);
    const reported = logged();
    await expect(stubbed([twice, first, second])).rejects.toThrow(
      noBoard(
        refusedClass(
          twice.id,
          'The plugin class "twice_plugin of blockr.test" gives the board action "same_action", which has the id of another board action of blockr.test.',
        ),
        refusedClass(
          second.id,
          'The plugin class "second_plugin of blockr.test" gives the board action "taken_action", which has the id of another board action of blockr.test.',
        ),
      ),
    );
    reported.restore();
  });

  test("open no board where a class of blockr.core gives a board action with the id of one of core's, while a class of another package may give that id", async () => {
    const removes = action("remove_block", ["block"]);
    const s = await stubbed([listing("test", [removes])]);
    expect(ids(s.core.boardActions.on({ block: "b" }))).toEqual([...ON_BLOCK, ofTest(removes)]);
    s.stop();

    const cls: PluginClass = { ...listing("faulty", [removes]), id: interned("blockr.core", "faulty_plugin") };
    const why = noBoard(
      refusedClass(
        cls.id,
        'The plugin class "faulty_plugin of blockr.core" gives the board action "remove_block_action", which has the id of another board action of blockr.core.',
      ),
    );
    const reported = logged();
    await expect(stubbed([cls])).rejects.toThrow(why);
    reported.restore();

    expect(reported.errors().map((line) => line.message)).toEqual([why]);
  });

  test.each<[string, unknown, string]>([
    ["board actions that are no array", { not: "an array" }, "gives board actions that are no array."],
    ["a board action that is no object", ["remove"], "gives a board action that is no object."],
    [
      "a board action whose id is empty",
      [{ ...action("x", ["block"]), id: "" }],
      'gives a board action whose id "" is no non-empty string, as "remove_block_action".',
    ],
    [
      "a board action whose id is its package and its id, as a caller names it, rather than its id alone",
      [{ ...action("x", ["block"]), id: { package: "blockr.test", id: "x_action" } }],
      'gives a board action whose id {"package":"blockr.test","id":"x_action"} is no non-empty string, as "remove_block_action".',
    ],
    [
      "a board action whose package is not its class's",
      [{ ...action("x", ["block"]), package: "blockr.other" }],
      'gives the board action "x_action" with the package "blockr.other", where core sets the package of its class, blockr.test.',
    ],
    ["a board action without a label", [{ ...action("x", ["block"]), label: "" }], 'gives the board action "x_action" without a label.'],
    [
      "a board action whose icon is no string",
      [{ ...action("x", ["block"]), icon: 1 }],
      'gives the board action "x_action", whose icon is no string of SVG markup.',
    ],
    [
      "a board action whose on is no array",
      [{ ...action("x", ["block"]), on: "block" }],
      'gives the board action "x_action", whose on is no array of the kinds of target that it applies to.',
    ],
    [
      "a board action whose on names no kind of target",
      [{ ...action("x", ["block"]), on: ["block", "node"] }],
      'gives the board action "x_action", whose on names "node", which is none of the kinds of target, "board", "block", "input", "link", "stack", "option", "plugin" and "selection".',
    ],
    ["a board action without a category", [{ ...action("x", ["block"]), category: undefined }], 'gives the board action "x_action" without a category.'],
    [
      "a board action whose run is no function",
      [{ ...action("x", ["block"]), run: [] }],
      'gives the board action "x_action", whose run is no function.',
    ],
    [
      "a board action whose offers is no function",
      [{ ...action("x", ["block"]), offers: true }],
      'gives the board action "x_action", whose offers is no function.',
    ],
    [
      "a board action whose quick is no function",
      [{ ...action("x", ["block"]), run: undefined, quick: { rows: [] } }],
      'gives the board action "x_action", whose quick is no function.',
    ],
  ])("open no board where a class gives %s, as a package that writes its JS without types may", async (_what, given, message) => {
    const cls: PluginClass = { id: interned("blockr.test", "untyped_plugin"), boardActions: given as readonly Omit<BoardAction, "package">[] };
    const reported = logged();
    await expect(stubbed([cls])).rejects.toThrow(noBoard(refusedClass(cls.id, `The plugin class "untyped_plugin of blockr.test" ${message}`)));
    reported.restore();
  });
});

describe("on()", () => {
  test("gives the board actions whose on names the kind of the target and whose offers passes for it or which have none, handing offers only targets of those kinds", async () => {
    const got: [Board, Target, unknown][] = [];
    const picky = action("picky", ["block", "selection"], {
      offers(board, target, lock) {
        got.push([board, target, lock]);
        return "selection" in target || ("block" in target && target.block === "b");
      },
    });
    const open = action("open", ["link"]);
    const s = await stubbed([listing("test", [picky, open])]);

    expect(ids(s.core.boardActions.on({ block: "b" }))).toEqual([...ON_BLOCK, ofTest(picky)]);
    // No stack holds the block c, so that Add to stack applies to it in place
    // of Remove from stack.
    expect(ids(s.core.boardActions.on({ block: "c" }))).toEqual(
      ofCore(
        "append_block_action",
        "add_link_action",
        "add_stack_action",
        "rename_action",
        "edit_inputs_action",
        "add_to_stack_action",
        "copy_block_id_action",
        "remove_block_action",
      ),
    );
    expect(ids(s.core.boardActions.on({ link: "ab" }))).toEqual([
      ...ofCore("insert_block_action", "edit_link_action", "remove_link_action"),
      ofTest(open),
    ]);
    expect(ids(s.core.boardActions.on({ selection: [{ block: "b" }] }))).toEqual([
      ...ofCore("add_stack_action", "remove_from_stack_action", "remove_selected_action"),
      ofTest(picky),
    ]);
    expect(ids(s.core.boardActions.on({ board: true }))).toEqual(ON_BOARD);
    expect(s.core.boardActions.on({ plugin: interned("blockr.core", "edit_board_plugin") })).toEqual([]);

    // The board, a copy of the target and the app's locks.
    expect(got.map(([, target]) => target)).toEqual([{ block: "b" }, { block: "c" }, { selection: [{ block: "b" }] }]);
    expect(got.every(([board, , lock]) => board === s.core.store.board() && lock === s.core.lock)).toBe(true);
    const [first] = got;
    expect(first !== undefined && Object.isFrozen(first[1])).toBe(true);
    s.stop();
  });

  test("leaves out a board action whose offers throws, as a fault of its package, which core logs", async () => {
    const broken = action("broken", ["block"], {
      offers: () => {
        throw new Error("boom");
      },
    });
    const s = await stubbed([listing("test", [broken])]);

    const reported = logged();
    expect(ids(s.core.boardActions.on({ block: "b" }))).toEqual(ON_BLOCK);
    reported.restore();
    expect(reported.errors().map((line) => line.message)).toEqual(['The offers of the board action "broken_action of blockr.test" failed: boom']);
    s.stop();
  });

  test("hands an input's target only to the board actions whose on names inputs, Prepend block and Create link among core's, on an input that no link feeds", async () => {
    const got: Target[] = [];
    const onInput = action("on input", ["input"], {
      offers(_board, target) {
        got.push(target);
        return true;
      },
    });
    const onBlock = action("on block", ["block"], {
      offers(_board, target) {
        got.push(target);
        return true;
      },
    });
    const s = await stubbed([listing("test", [onInput, onBlock])]);
    const on = (target: Target) => ids(s.core.boardActions.on(target));
    const CORE = ofCore("prepend_block_action", "add_link_action");

    // A link feeds the input x of Merge, and none the next place of Bind.
    expect(on({ block: "c", input: "x" })).toEqual([ofTest(onInput)]);
    expect(on({ block: "e", input: "" })).toEqual([...CORE, ofTest(onInput)]);
    await s.core.commands.run(interned("blockr.core", "remove_link"), { id: "ac" });
    expect(on({ block: "c", input: "x" })).toEqual([...CORE, ofTest(onInput)]);
    // The target names an input whatever order the caller gives its block and
    // its input in.
    expect(on({ input: "x", block: "c" })).toEqual([...CORE, ofTest(onInput)]);

    // Merge takes its inputs by name, so it has no next place, and Bind is
    // variadic, so it has none but its next place. Neither has an input z.
    for (const target of [{ block: "c", input: "" }, { block: "c", input: "z" }, { block: "e", input: "x" }]) {
      expect(on(target)).toEqual([ofTest(onInput)]);
    }

    // Core handed the board action on blocks none of them.
    expect(got).toHaveLength(7);
    expect(got.every((target) => "input" in target && Object.isFrozen(target))).toBe(true);
    expect(got[3]).toEqual({ block: "c", input: "x" });
    expect(Object.keys(got[3] ?? {})).toEqual(["block", "input"]);
    s.stop();
  });

  test("hands a board action a plugin's target with the id of the plugin's class as core holds it, whatever record the caller gives", async () => {
    const got: Target[] = [];
    const offers = (_board: Board, target: Target): boolean => {
      got.push(target);
      return true;
    };
    const onPlugin = action("on plugin", ["plugin"], { offers });
    const onSelection = action("on selection", ["selection"], { offers });
    const s = await stubbed([listing("notes", [onPlugin, onSelection])]);
    const notes = interned("blockr.test", "notes_plugin");
    // The caller's record lists the package after the id, where core's ids
    // list it first.
    const given = { plugin: { id: "notes_plugin", package: "blockr.test" } };

    expect(ids(s.core.boardActions.on(given as Target))).toEqual([ofTest(onPlugin)]);
    expect(ids(s.core.boardActions.on({ selection: [{ block: "b" }, given] } as Target))).toContainEqual(ofTest(onSelection));

    expect(got).toHaveLength(2);
    expect(got[0]).toEqual({ plugin: notes });
    expect(got[0] !== undefined && "plugin" in got[0] ? got[0].plugin : undefined).toBe(notes);
    const selected = got[1] !== undefined && "selection" in got[1] ? got[1].selection : [];
    expect(selected[1] !== undefined && "plugin" in selected[1] ? selected[1].plugin : undefined).toBe(notes);
    // The caller's record stays as the caller gave it.
    expect(Object.isFrozen(given.plugin)).toBe(false);
    s.stop();
  });

  test("throws for what is no target, as a plugin in plain JS may give", async () => {
    const s = await stubCore();
    const on = (given: unknown) => () => s.core.boardActions.on(given as Target);

    for (const given of [
      undefined,
      "b",
      { block: "" },
      { block: "b", link: "ab" },
      { board: false },
      { selection: [{ blok: "b" }] },
      { input: "x" },
      { block: "", input: "x" },
      { block: "b", input: 1 },
      { block: "b", input: "x", link: "ab" },
      { selection: [{ block: "b", input: "x" }] },
    ]) {
      expect(on(given)).toThrow(TypeError);
    }
    expect(on({ blok: "b" })).toThrow(
      'A board action acts on the board, as { board: true }, on a board object, as { block: "a" }, on an input of a block, as { block: "a", input: "x" }, or on a selection of board objects, as { selection: [{ block: "a" }, { link: "ab" }] }, not {"blok":"b"}.',
    );
    s.stop();
  });
});

describe("menu()", () => {
  // A board action of blockr.test on blocks whose quick action is the level
  // given.
  function asking(name: string, level: QuickLevel, more: Partial<Definition> = {}): Definition {
    return { ...action(name, ["block"]), run: undefined, quick: () => level, ...more };
  }

  // A multi of the blocks a and b, which ticks none, and whose apply runs the
  // batch that `batch` returns.
  function multi(batch: () => readonly CommandCall[]): QuickLevel {
    return {
      rows: [
        {
          kind: "multi",
          label: "Blocks",
          choices: [
            { id: "a", label: "Iris", picked: false },
            { id: "b", label: "Head", picked: false },
          ],
          apply: batch,
        },
      ],
    };
  }

  const at = { el, anchor: new DOMRect(10, 20, 0, 0) };

  test("opens the menu of the target with a row for each board action that on() gives it, in the order of their categories, which the CoreApi for tests drives by the labels of its rows", async () => {
    const embed = action("Add to document", ["block"], { category: "document", detail: () => "Notes" });
    const s = await stubbed([listing("test", [embed, action("Export", ["board"])])]);

    const menu = s.menu({ block: "b" });

    expect(menu.level()).toEqual({
      label: "Board actions",
      advanced: false,
      back: false,
      loading: false,
      rows: [
        { kind: "item", label: "Append block", icon: expect.stringContaining("<svg") as string, category: "add" },
        { kind: "item", label: "Create link", icon: expect.stringContaining("<svg") as string, category: "add" },
        { kind: "item", label: "Create stack", icon: expect.stringContaining("<svg") as string, category: "add" },
        { kind: "item", label: "Rename", category: "edit" },
        { kind: "item", label: "Edit inputs", category: "edit" },
        { kind: "item", label: "Remove from stack", category: "edit" },
        { kind: "item", label: "Copy block ID", detail: "b", category: "clipboard" },
        { kind: "item", label: "Add to document", detail: "Notes", category: "document" },
        { kind: "item", label: "Remove block", icon: expect.stringContaining("<svg") as string, category: "remove" },
      ],
    });
    expect(s.menu()).toBe(menu);
    expect(() => menu.pick("Nowhere")).toThrow(
      'The menu shows no item or text row "Nowhere". It shows "Append block", "Create link", "Create stack", "Rename", "Edit inputs", "Remove from stack", "Copy block ID", "Add to document" and "Remove block".',
    );
    menu.escape();
    expect(menu.closed()).toBe(true);
    expect(s.menu()).toBeUndefined();
    s.stop();
  });

  test("opens no menu where on() gives the target no board action, and throws for what is no target and for options without an element or an anchor", async () => {
    const s = await stubCore();
    const menu = (...args: unknown[]): void => {
      (s.core.boardActions.menu as (...given: unknown[]) => void)(...args);
    };

    const nRows = interned("blockr.core", "n_rows");
    s.core.boardActions.menu({ option: nRows }, at);
    expect(s.menu()).toBeUndefined();
    expect(() => {
      s.menu({ option: nRows });
    }).toThrow('No board action applies to the target {"option":{"package":"blockr.core","id":"n_rows"}}, so that no menu opens.');

    expect(() => {
      menu({ blok: "b" }, at);
    }).toThrow(TypeError);
    expect(() => {
      menu({ block: "b" });
    }).toThrow(
      new TypeError("The `el` of menu() is the element that the user triggered from, to which the keyboard's focus returns."),
    );
    expect(() => {
      menu({ block: "b" }, { el });
    }).toThrow(new TypeError("The `anchor` of menu() is the box at which the menu opens, a DOMRect."));
    expect(() => {
      menu({ block: "b" }, { ...at, notifier: "toast" });
    }).toThrow(new TypeError("The `notifier` of menu() is a function."));
    expect(() => {
      menu({ block: "b" }, { ...at, extend: "more" });
    }).toThrow(new TypeError("The `extend` of menu() is a function."));
    expect(() => {
      menu({ block: "b" }, { ...at, closed: "later" });
    }).toThrow(new TypeError("The `closed` of menu() is a function, which core calls when the menu closes."));
    expect(s.menu()).toBeUndefined();
    s.stop();
  });

  test("calls closed() once when the menu closes, whatever closed it: a pick, Escape, a click outside the menu or Tab, the open icon, another menu that opens, or the next board, once the menu is off the page", async () => {
    const renames = action("Rename to First", ["block"], { run: () => [{ id: interned("blockr.core", "change_block"), args: { id: "b", name: "First" } }] });
    const s = await stubbed([listing("test", [renames])]);
    // The menu whose closed() core called, by the name that the test gives
    // it, and whether the menu was off the page by then.
    const calls: [string, boolean][] = [];
    const closing = (name: string): Pick<MenuOpts, "closed"> => ({
      closed() {
        calls.push([name, s.menu() === undefined]);
      },
    });

    // A pick of a row that runs a batch.
    await s.menu({ block: "b" }, closing("pick")).pick("Rename to First");
    // A pick of a row that opens its quick action, and Escape from there,
    // leave the menu open. Escape from the first level closes it.
    const escaped = s.menu({ block: "b" }, closing("escape"));
    await escaped.pick("Rename");
    escaped.escape();
    expect(calls).toEqual([["pick", true]]);
    escaped.escape();
    // A click outside the menu, or Tab.
    await s.menu({ block: "b" }, closing("outside")).close();
    // The open icon of a quick action, and the row of Edit inputs, which has
    // an advanced action alone, close the menu and open the advanced action.
    const appending = s.menu({ block: "b" }, closing("icon"));
    await appending.pick("Append block");
    const appended = appending.openAdvanced();
    s.advanced()?.close();
    await appended;
    const editing = s.menu({ block: "b" }, closing("advanced")).pick("Edit inputs");
    s.advanced()?.close();
    await editing;
    // Another menu that opens, and the next board.
    s.menu({ block: "b" }, closing("first"));
    const next = s.menu({ block: "a" }, closing("next"));
    expect(next.closed()).toBe(false);
    await s.core.store.open(JSON.stringify(HELLO.board));
    await s.settled();

    expect(calls).toEqual([
      ["pick", true],
      ["escape", true],
      ["outside", true],
      ["icon", true],
      ["advanced", true],
      ["first", true],
      ["next", true],
    ]);
    s.stop();
  });

  test("calls closed() at once if it opens no menu: for a target to which no board action applies, and on the CoreApi of a board that the next has replaced", async () => {
    const s = await stubCore();
    let calls = 0;
    const opts = {
      ...at,
      closed() {
        calls++;
      },
    };

    s.core.boardActions.menu({ option: interned("blockr.core", "n_rows") }, opts);
    expect(calls).toBe(1);
    const replaced = s.core;
    await s.core.store.open(JSON.stringify(HELLO.board));
    await s.settled();
    expect(s.core).not.toBe(replaced);
    replaced.boardActions.menu({ block: "b" }, opts);
    expect(calls).toBe(2);
    expect(s.menu()).toBeUndefined();
    s.stop();
  });

  test("logs what closed() throws, as a fault of the caller's package, and goes on with what closed the menu, so that the next menu opens", async () => {
    const s = await stubCore();
    const throwing = {
      closed() {
        throw new Error("The button is gone.");
      },
    };

    const reported = logged();
    const first = s.menu({ block: "b" }, throwing);
    const next = s.menu({ block: "a" });
    s.core.boardActions.menu({ option: interned("blockr.core", "n_rows") }, { ...at, ...throwing });
    reported.restore();

    expect(first.closed()).toBe(true);
    expect(s.menu()).toBe(next);
    const message = "The `closed` of menu() failed: The button is gone.";
    expect(reported.errors().map((line) => line.message)).toEqual([message, message]);
    next.escape();
    s.stop();
  });

  test("keeps open the menu that a caller's closed() opens when menu() or trigger() closes the caller's menu, and opens none for that call, so that core shows one menu at a time and closes each", async () => {
    const s = await stubCore();
    // The menus that closed() opened, in the order it opened them.
    const reopened: StubMenu[] = [];
    const reopening = {
      closed() {
        reopened.push(s.menu({ block: "b" }));
      },
    };
    let calls = 0;

    s.menu({ block: "b" }, reopening);
    s.core.boardActions.menu({ block: "a" }, {
      ...at,
      closed() {
        calls++;
      },
    });
    expect(calls).toBe(1);
    expect(s.menu()).toBe(reopened[0]);
    s.menu({ block: "b" }, reopening);
    await s.core.boardActions.trigger(interned("blockr.core", "rename_action"), { block: "a" }, at);
    expect(s.menu()).toBe(reopened[1]);
    // Core closes that menu when the next opens.
    const next = s.menu({ block: "a" });

    expect(reopened.map((menu) => menu.closed())).toEqual([true, true]);
    next.escape();
    s.stop();
  });

  test("opens no menu on the board or on an input under the board lock, where none of core's board actions applies, so that no menu shows empty", async () => {
    const s = await stubCore({ hello: { ...HELLO, lock: { board: true, load: false } } });

    s.core.boardActions.menu({ board: true }, at);
    expect(s.menu()).toBeUndefined();
    s.core.boardActions.menu({ block: "e", input: "" }, at);
    expect(s.menu()).toBeUndefined();
    // Copy block ID applies to a block under the lock too.
    expect(s.menu({ block: "e" }).level()?.rows.map((row) => row.label)).toEqual(["Copy block ID"]);
    s.stop();
  });

  test("opens the menu of an input with a row for each board action whose on names inputs", async () => {
    const embed = action("Feed from document", ["input"], { category: "document" });
    const s = await stubbed([listing("test", [embed, action("Export", ["block"])])]);

    const menu = s.menu({ block: "e", input: "" });

    expect(menu.level()?.rows.map((row) => [row.label, "category" in row ? row.category : undefined])).toEqual([
      ["Prepend block", "add"],
      ["Create link", "add"],
      ["Feed from document", "document"],
    ]);
    menu.escape();
    s.stop();
  });

  test("runs the batch of a row as one step of the user, with the commands that extend returns, and hands the notifier a refusal with the board action that ran the batch", async () => {
    const renames = action("Rename to First", ["block"], { run: () => [{ id: interned("blockr.core", "change_block"), args: { id: "b", name: "First" } }] });
    const breaks = action("Break", ["block"], { run: () => [{ id: interned("blockr.core", "remove_link"), args: { id: "nowhere" } }] });
    const s = await stubbed([listing("test", [renames, breaks])]);
    const board = s.core.store.board();
    const seen: string[][] = [];
    const handed: [string[], { package: string; id: string }][] = [];
    const opts = {
      extend(deltas: readonly Delta[]): CommandCall[] {
        seen.push(deltas.map((delta) => Object.keys(delta.blocks?.mod ?? {})).flat());
        return [{ id: interned("blockr.core", "change_block"), args: { id: "a", name: "Second" } }];
      },
      notifier(notifications: readonly Notification[], by: BoardAction) {
        handed.push([notifications.map(notificationCode), nameOf(by)]);
      },
    };

    const menu = s.menu({ block: "b" }, opts);
    await menu.pick("Rename to First");

    expect(menu.closed()).toBe(true);
    expect(seen).toEqual([["b"]]);
    expect(s.core.store.board().blocks.b?.name).toBe("First");
    expect(s.core.store.board().blocks.a?.name).toBe("Second");
    s.core.store.undo();
    expect(s.core.store.board()).toEqual(board);

    await expect(s.menu({ block: "b" }, opts).pick("Break")).rejects.toThrow('The batch was refused at command 1, "remove_link of blockr.core"');
    expect(handed).toEqual([[["board_edit_failed"], ofTest(breaks)]]);
    expect(held(s.core, (n) => notificationCode(n) === "board_edit_failed")).toEqual([]);
    s.stop();
  });

  test("closes as the user picks a row whose run fails, and raises board_action_failed about the plugin, which core logs, or hands it to the notifier with the board action, as trigger() does", async () => {
    const refused = action("Paste", ["block"], { run: () => Promise.reject(new Error("The clipboard is refused.")) });
    const cls = listing("test", [refused]);
    const s = await stubbed([cls]);
    const message = 'The board action "Paste_action of blockr.test" failed: The clipboard is refused.';

    const reported = logged();
    const menu = s.menu({ block: "b" });
    const picked = menu.pick("Paste");
    // The menu closes before run settles.
    expect(menu.closed()).toBe(true);
    await expect(picked).rejects.toThrow(message);
    const handed: [string[], { package: string; id: string }][] = [];
    await expect(
      s.menu({ block: "b" }, {
        notifier(notifications, by) {
          handed.push([notifications.map(notificationCode), nameOf(by)]);
        },
      }).pick("Paste"),
    ).rejects.toThrow(message);
    reported.restore();

    expect(reported.errors().map((line) => line.message)).toEqual([message, message]);
    expect(held(s.core, (n) => notificationCode(n) === "board_action_failed")).toEqual([
      {
        severity: "error",
        message,
        source: { kind: "core", code: "board_action_failed", module: { object: { plugin: cls.id }, package: "blockr.test" } },
        about: { plugin: cls.id },
      },
    ]);
    expect(handed).toEqual([[["board_action_failed"], ofTest(refused)]]);
    s.stop();
  });

  test("runs nothing for a row whose board action no longer applies to the target, as where the block left the board since the menu opened", async () => {
    const s = await stubCore();
    const menu = s.menu({ block: "f" });

    await s.core.commands.run([{ id: interned("blockr.core", "remove_block"), args: { id: "f" } }]);
    const board = s.core.store.board();
    await menu.pick("Remove block");

    expect(menu.closed()).toBe(true);
    expect(s.core.store.board()).toBe(board);
    expect(held(s.core, (n) => n.source.kind === "core")).toEqual([]);
    s.stop();
  });

  test("closes the menu that is open as another opens, as a click outside it does, which applies the ticks of a multi", async () => {
    const ticks = asking("Ticks", multi(() => [{ id: interned("blockr.core", "change_block"), args: { id: "b", name: "Ticked" } }]));
    const s = await stubbed([listing("test", [ticks])]);

    const first = s.menu({ block: "b" });
    await first.pick("Ticks");
    first.tick("Blocks", "Head");
    const second = s.menu({ block: "a" });

    expect(first.closed()).toBe(true);
    expect(second.closed()).toBe(false);
    expect(s.menu()).toBe(second);
    await s.settled();
    expect(s.core.store.board().blocks.b?.name).toBe("Ticked");
    s.stop();
  });

  test("closes the menu that is open as the next board opens, and drops its ticks", async () => {
    const ticks = asking("Ticks", multi(() => [{ id: interned("blockr.core", "change_block"), args: { id: "b", name: "Ticked" } }]));
    const s = await stubbed([listing("test", [ticks])]);

    const menu = s.menu({ block: "b" });
    await menu.pick("Ticks");
    menu.tick("Blocks", "Head");
    await s.core.store.open(JSON.stringify(HELLO.board));
    await s.settled();

    expect(menu.closed()).toBe(true);
    expect(s.menu()).toBeUndefined();
    expect(s.core.store.board().blocks.b?.name).toBe("Head");
    s.stop();
  });

  test("raises board_action_failed about the plugin where a multi's apply fails as the menu closes, which core logs, or hands it to the notifier with the board action", async () => {
    const ticks = asking(
      "Ticks",
      multi(() => {
        throw new Error("boom");
      }),
    );
    const cls = listing("test", [ticks]);
    const s = await stubbed([cls]);
    const message = 'A row of the quick action of the board action "Ticks_action of blockr.test" failed: boom';

    const reported = logged();
    const menu = s.menu({ block: "b" });
    await menu.pick("Ticks");
    menu.tick("Blocks", "Iris");
    await menu.close();
    const handed: [string[], { package: string; id: string }][] = [];
    const notified = s.menu({ block: "b" }, {
      notifier(notifications, by) {
        handed.push([notifications.map(notificationCode), nameOf(by)]);
      },
    });
    await notified.pick("Ticks");
    notified.tick("Blocks", "Iris");
    await notified.close();
    reported.restore();

    expect(reported.errors().map((line) => line.message)).toEqual([message, message]);
    expect(held(s.core, (n) => notificationCode(n) === "board_action_failed")).toEqual([
      {
        severity: "error",
        message,
        source: { kind: "core", code: "board_action_failed", module: { object: { plugin: cls.id }, package: "blockr.test" } },
        about: { plugin: cls.id },
      },
    ]);
    expect(handed).toEqual([[["board_action_failed"], ofTest(ticks)]]);
    s.stop();
  });
});

describe("trigger()", () => {
  // A plugin class whose board action on blocks runs the batch that `run`
  // returns, and records what it got.
  function running(run: NonNullable<BoardAction["run"]>, more: Partial<Definition> = {}) {
    const got: { board: Board; target: Target; core: CoreApi }[] = [];
    const runs = action("runs", ["block"], {
      run(board, target, core) {
        got.push({ board, target, core });
        return run(board, target, core);
      },
      ...more,
    });
    return { got, cls: listing("test", [runs]), id: ofTest(runs) };
  }

  const rename = (name: string): CommandCall[] => [{ id: interned("blockr.core", "change_block"), args: { id: "b", name } }];

  test("runs the batch that run returns as one step of the user, which one undo takes back, and calls run at once with the board, the target and CoreApi", async () => {
    const { got, cls, id } = running(() => [...rename("First"), { id: interned("blockr.core", "remove_link"), args: { id: "ab" } }]);
    const s = await stubbed([cls]);
    const board = s.core.store.board();

    const triggered = s.core.boardActions.trigger(id, { block: "b" }, { el });
    // Before trigger() waits for anything, as a copy within the user's click
    // needs.
    expect(got).toHaveLength(1);
    await expect(triggered).resolves.toBeUndefined();

    expect(got).toEqual([{ board, target: { block: "b" }, core: s.core }]);
    expect(s.core.store.board().blocks.b?.name).toBe("First");
    expect(Object.hasOwn(s.core.store.board().links, "ab")).toBe(false);
    s.core.store.undo();
    expect(s.core.store.board()).toEqual(board);
    expect(s.core.store.canUndo()).toBe(false);
    s.stop();
  });

  test("waits for the batch where run returns a promise of it", async () => {
    const { cls, id } = running(() => Promise.resolve(rename("Later")));
    const s = await stubbed([cls]);

    await s.core.boardActions.trigger(id, { block: "b" }, { el });

    expect(s.core.store.board().blocks.b?.name).toBe("Later");
    s.stop();
  });

  test("hands extend the deltas that the batch will apply, and runs the commands that it returns after the batch, in the same step", async () => {
    const { cls, id } = running(() => [{ id: interned("blockr.core", "add_block"), args: { registry_id: { package: "blockr.core", id: "head_block" }, id: "n" } }]);
    const s = await stubbed([cls]);
    const board = s.core.store.board();
    const seen: unknown[] = [];

    await s.core.boardActions.trigger(id, { block: "b" }, {
      el,
      extend(deltas) {
        seen.push(...deltas.map((delta) => Object.keys(delta.blocks?.add ?? {})));
        return [{ id: interned("blockr.core", "change_block"), args: { id: "n", name: "Placed" } }];
      },
    });

    expect(seen).toEqual([["n"]]);
    expect(s.core.store.board().blocks.n?.name).toBe("Placed");
    s.core.store.undo();
    expect(s.core.store.board()).toEqual(board);
    s.stop();
  });

  test("runs nothing where on() leaves the board action out for the target, and resolves", async () => {
    const { got, cls, id } = running(() => rename("Never"), { offers: (_board, target) => "block" in target && target.block === "c" });
    const s = await stubbed([cls]);
    const board = s.core.store.board();

    await s.core.boardActions.trigger(id, { block: "b" }, { el });
    // A link is no target of the board action, whose on names blocks alone.
    await s.core.boardActions.trigger(id, { link: "ab" }, { el });

    expect(got).toEqual([]);
    expect(s.core.store.board()).toBe(board);
    s.stop();
  });

  test("runs nothing, not even extend, where run returns no batch or an empty one", async () => {
    const none = action("none", ["block"]);
    const empty = action("empty", ["block"], { run: () => [] });
    const s = await stubbed([listing("test", [none, empty])]);
    const board = s.core.store.board();
    let extended = 0;
    const extend = (): CommandCall[] => {
      extended++;
      return rename("Never");
    };

    await s.core.boardActions.trigger(ofTest(none), { block: "b" }, { el, extend });
    await s.core.boardActions.trigger(ofTest(empty), { block: "b" }, { el, extend });

    expect(extended).toBe(0);
    expect(s.core.store.board()).toBe(board);
    expect(s.core.store.canUndo()).toBe(false);
    s.stop();
  });

  test("tells the user why the command registry refused the batch, or hands that to the notifier, and rejects with the refusal", async () => {
    const { cls, id } = running(() => [...rename("First"), { id: interned("blockr.core", "remove_link"), args: { id: "nowhere" } }]);
    const s = await stubbed([cls]);
    const board = s.core.store.board();
    const refusals = () => held(s.core, (n) => notificationCode(n) === "board_edit_failed");

    await expect(s.core.boardActions.trigger(id, { block: "b" }, { el })).rejects.toThrow(
      'The batch was refused at command 2, "remove_link of blockr.core"',
    );
    expect(refusals()).toEqual([
      {
        severity: "error",
        message: expect.stringContaining('The batch was refused at command 2, "remove_link of blockr.core"') as string,
        source: { kind: "core", code: "board_edit_failed" },
      },
    ]);
    expect(s.core.store.board()).toBe(board);

    const handed: (readonly Notification[])[] = [];
    await expect(
      s.core.boardActions.trigger(id, { block: "b" }, {
        el,
        notifier(notifications) {
          handed.push(notifications);
        },
      }),
    ).rejects.toThrow('The batch was refused at command 2, "remove_link of blockr.core"');
    expect(handed.map((notifications) => notifications.map(notificationCode))).toEqual([["board_edit_failed"]]);
    // The refusal before still holds, and the notifier took the second.
    expect(refusals()).toHaveLength(1);
    s.stop();
  });

  test("hands the notifier why the command registry refused to plan the batch for extend, which it does not call", async () => {
    const { cls, id } = running(() => [{ id: interned("blockr.core", "remove_link"), args: { id: "nowhere" } }]);
    const s = await stubbed([cls]);
    const handed: (readonly Notification[])[] = [];
    let extended = false;

    await expect(
      s.core.boardActions.trigger(id, { block: "b" }, {
        el,
        extend() {
          extended = true;
          return [];
        },
        notifier(notifications) {
          handed.push(notifications);
        },
      }),
    ).rejects.toThrow('The batch was refused at command 1, "remove_link of blockr.core"');

    expect(extended).toBe(false);
    expect(handed.map((notifications) => notifications.map(notificationCode))).toEqual([["board_edit_failed"]]);
    expect(held(s.core, (n) => notificationCode(n) === "board_edit_failed")).toEqual([]);
    s.stop();
  });

  test.each<[string, NonNullable<BoardAction["run"]>, string]>([
    [
      "throws",
      () => {
        throw new Error("boom");
      },
      'The board action "runs_action of blockr.test" failed: boom',
    ],
    ["rejects", () => Promise.reject(new Error("boom")), 'The board action "runs_action of blockr.test" failed: boom'],
    [
      "returns no batch",
      () => ({ package: "blockr.core", id: "remove_block" }) as unknown as CommandCall[],
      'The run of the board action "runs_action of blockr.test" returned no batch of commands, as [{ id: core.id("blockr.core", "remove_block"), args: { id: "a" } }].',
    ],
  ])("rejects where run %s, as a fault of the board action's package, which core logs and raises as board_action_failed about the plugin", async (_what, run, message) => {
    const { cls, id } = running(run);
    const s = await stubbed([cls]);

    const reported = logged();
    await expect(s.core.boardActions.trigger(id, { block: "b" }, { el })).rejects.toThrow(message);
    // Anew for each failure, in place of the one before.
    await expect(s.core.boardActions.trigger(id, { block: "b" }, { el })).rejects.toThrow(message);
    reported.restore();

    expect(reported.errors().map((line) => line.message)).toEqual([message, message]);
    expect(held(s.core, (n) => n.source.kind === "core")).toEqual([
      {
        severity: "error",
        message,
        source: { kind: "core", code: "board_action_failed", module: { object: { plugin: cls.id }, package: "blockr.test" } },
        about: { plugin: cls.id },
      },
    ]);
    s.stop();
  });

  test("hands the notifier the board_action_failed of a run that fails, in place of core raising it", async () => {
    const { cls, id } = running(() => Promise.reject(new Error("boom")));
    const s = await stubbed([cls]);
    const handed: (readonly Notification[])[] = [];

    const reported = logged();
    await expect(
      s.core.boardActions.trigger(id, { block: "b" }, {
        el,
        notifier(notifications) {
          handed.push(notifications);
        },
      }),
    ).rejects.toThrow('The board action "runs_action of blockr.test" failed: boom');
    reported.restore();

    expect(handed.map((notifications) => notifications.map(notificationCode))).toEqual([["board_action_failed"]]);
    expect(held(s.core, (n) => n.source.kind === "core")).toEqual([]);
    expect(reported.errors()).toHaveLength(1);
    s.stop();
  });

  test("rejects for an id that no board action has, for what names neither a board action nor a role, and for what is no target, no element, no anchor, no notifier, no extend or no place for advanced actions", async () => {
    const s = await stubCore();
    const trigger = (...args: unknown[]) => (s.core.boardActions.trigger as (...given: unknown[]) => Promise<void>)(...args);
    const remove = { package: "blockr.core", id: "remove_block_action" };

    await expect(trigger({ package: "blockr.test", id: "nowhere_action" }, { block: "b" }, { el })).rejects.toThrow(
      'No board action "nowhere_action of blockr.test" is registered.',
    );
    // A caller names a board action by its package and its id, and a role by
    // its id alone, a string.
    await expect(trigger({ id: "remove_block_action" }, { block: "b" }, { el })).rejects.toThrow(
      new TypeError(
        'A board action is named by its id, as core.id("blockr.core", "rename_action") gives it, and a role by its id, as "rename_role", not by {"id":"remove_block_action"}.',
      ),
    );
    await expect(trigger(remove, { blok: "b" }, { el })).rejects.toThrow(TypeError);
    for (const opts of [undefined, {}, { el: "body" }]) {
      await expect(trigger(remove, { block: "b" }, opts)).rejects.toThrow(
        new TypeError("The `el` of trigger() is the element that the user triggered from, to which the keyboard's focus returns."),
      );
    }
    await expect(trigger(remove, { block: "b" }, { el, anchor: { x: 1 } })).rejects.toThrow(
      new TypeError("The `anchor` of trigger() is the box at which the menu opens, a DOMRect."),
    );
    await expect(trigger(remove, { block: "b" }, { el, notifier: "toast" })).rejects.toThrow(
      new TypeError("The `notifier` of trigger() is a function."),
    );
    await expect(trigger(remove, { block: "b" }, { el, extend: [] })).rejects.toThrow(new TypeError("The `extend` of trigger() is a function."));
    await expect(trigger(remove, { block: "b" }, { el, advanced: "sidebar" })).rejects.toThrow(
      new TypeError("The `advanced` of trigger() is a function, which shows an advanced action in a place of the caller's."),
    );
    await expect(trigger(remove, { block: "b" }, { el, extend: () => "rename" })).rejects.toThrow(
      'The `extend` of trigger() returned no batch of commands, as [{ id: core.id("blockr.core", "remove_block"), args: { id: "a" } }].',
    );
    expect(Object.hasOwn(s.core.store.board().blocks, "b")).toBe(true);
    s.stop();
  });

  test("hands the notifier the board action whose batch was refused", async () => {
    const { cls, id } = running(() => [{ id: interned("blockr.core", "remove_link"), args: { id: "nowhere" } }]);
    const s = await stubbed([cls]);
    const handed: { package: string; id: string }[] = [];

    await expect(
      s.core.boardActions.trigger(id, { block: "b" }, {
        el,
        notifier(_notifications, by) {
          handed.push(nameOf(by));
        },
      }),
    ).rejects.toThrow("refused");

    expect(handed).toEqual([id]);
    s.stop();
  });

  test("opens the quick action of a board action as a menu, and resolves once the menu closes without a batch, or once its batch has run", async () => {
    const got: unknown[] = [];
    const asks: Definition = {
      ...action("asks", ["block"]),
      run: undefined,
      quick(board, target, core) {
        got.push([board, target, core]);
        return { rows: [{ kind: "item", label: "First", pick: () => rename("First") }] };
      },
    };
    const s = await stubbed([listing("test", [asks])]);

    const closed = s.core.boardActions.trigger(ofTest(asks), { block: "b" }, { el });
    expect(got).toEqual([[s.core.store.board(), { block: "b" }, s.core]]);
    expect(s.menu()?.level()).toMatchObject({ label: "asks", back: false, rows: [{ kind: "item", label: "First" }] });
    s.menu()?.escape();
    await expect(closed).resolves.toBeUndefined();
    expect(s.core.store.canUndo()).toBe(false);

    const ran = s.core.boardActions.trigger(ofTest(asks), { block: "b" }, { el, anchor: new DOMRect(1, 2, 0, 0) });
    await s.menu()?.pick("First");
    await expect(ran).resolves.toBeUndefined();
    expect(s.core.store.board().blocks.b?.name).toBe("First");
    s.stop();
  });

  test("rejects with the refusal of the batch that its quick action ran, which the notifier takes with the board action", async () => {
    const asks: Definition = {
      ...action("asks", ["block"]),
      run: undefined,
      quick: () => ({ rows: [{ kind: "item", label: "Break", pick: () => [{ id: interned("blockr.core", "remove_link"), args: { id: "nowhere" } }] }] }),
    };
    const s = await stubbed([listing("test", [asks])]);
    const handed: [string[], { package: string; id: string }][] = [];

    const triggered = s.core.boardActions.trigger(ofTest(asks), { block: "b" }, {
      el,
      notifier(notifications, by) {
        handed.push([notifications.map(notificationCode), nameOf(by)]);
      },
    });
    await expect(s.menu()?.pick("Break")).rejects.toThrow("refused");
    await expect(triggered).rejects.toThrow('The batch was refused at command 1, "remove_link of blockr.core"');

    expect(handed).toEqual([[["board_edit_failed"], ofTest(asks)]]);
    s.stop();
  });

  test("opens no quick action where on() leaves its board action out for the target, and resolves", async () => {
    const asks: Definition = {
      ...action("asks", ["block"]),
      run: undefined,
      quick: () => ({ rows: [] }),
      offers: () => false,
    };
    const s = await stubbed([listing("test", [asks])]);

    await expect(s.core.boardActions.trigger(ofTest(asks), { block: "b" }, { el })).resolves.toBeUndefined();
    expect(s.menu()).toBeUndefined();
    s.stop();
  });
});
