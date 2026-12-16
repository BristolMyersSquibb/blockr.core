// The advanced actions of board actions on the CoreApi for tests, with a board
// action of the tests' own: opening one from a menu, from trigger() and from
// the open icon of a quick action, what its done() runs, a batch that the
// store refuses, the place that shows it, core's dialog, a caller's place or
// the frontend's, ending one as its target leaves the board or the next board
// opens, and mounting one in a plugin's room.

import { createElement, useLayoutEffect, useState } from "react";
import type { ReactElement } from "react";
import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import { describe, expect, test } from "vitest";
import { step } from "@blockr/ui/stubs";
import type { HelloReply } from "../protocol/index.ts";
import type { Delta, PluginClass } from "../store/index.ts";
import { HELLO, stubCore } from "../stubs/index.ts";
import type { StubCoreOptions } from "../stubs/index.ts";
import { logged } from "../testing/logged.ts";
import { held, notificationCode } from "../testing/notifications.ts";
import { classModule, listedModules } from "../testing/plugins.ts";
import { pick, seeded } from "../testing/random.ts";
import { withPlugins } from "../testing/store.ts";
import { turn } from "../testing/turn.ts";
import type { Notification } from "../types/core-api.ts";
import { drawForm } from "../ui/index.ts";
import { interned, nestedRecord } from "../internal/index.ts";
import type { BoardAction, CommandCall } from "./actions.ts";
import type { AdvancedModule, PlaceArgs } from "./advanced.ts";
import type { BoardActionId } from "../types/board.ts";

// The element that the user triggers from, which a trigger() needs.
const el = document.body;

type Args = Parameters<AdvancedModule["render"]>[0];

// An advanced action that writes its target into its element, keeps what each
// render() gets, and counts its cleanups.
function form() {
  const renders: Args[] = [];
  let cleanups = 0;
  const module: AdvancedModule = {
    render(args) {
      renders.push(args);
      args.el.textContent = `The form of ${JSON.stringify(args.target)}`;
      return () => {
        cleanups++;
      };
    },
  };
  return {
    module,
    renders,
    cleanups: () => cleanups,
    // What the latest render() got.
    last(): Args {
      const args = renders.at(-1);
      if (args === undefined) throw new Error("The advanced action has not rendered.");
      return args;
    },
  };
}

// A board action as a plugin class defines it, without the package, which core
// sets to that of the class as it registers the class.
type Definition = Omit<BoardAction, "package">;

// A board action of blockr.test on the kinds of target given, labelled by its
// name, with the advanced action given and no quick action unless `more`
// gives one.
function asking(name: string, on: BoardAction["on"], advanced: AdvancedModule, more: Partial<Definition> = {}): Definition {
  return { id: `${name.toLowerCase().replaceAll(" ", "_")}_action`, label: name, on, category: "test", advanced, ...more };
}

// The plugin class of blockr.test, which lists the board actions given.
// The definitions leave out the package, which core sets as it registers the
// class.
function listing(boardActions: readonly Definition[], more: Partial<PluginClass> = {}): PluginClass {
  return { id: FORMS, boardActions, ...more };
}

const FORMS = interned("blockr.test", "forms_plugin");

// A board action of blockr.test by its package and its id, as a caller names
// it, which core gives it as it registers the class that lists it.
function ofTest(action: Pick<Definition, "id">): BoardActionId {
  return interned("blockr.test", action.id);
}

// The CoreApi for tests on the board of the fixture hello, whose app runs core's
// plugins and one of each class given, after core's, with the modules of the
// classes beside those that the options give.
function stubbed(classes: readonly PluginClass[], options: StubCoreOptions = {}, replied: HelloReply = HELLO) {
  const listed = listedModules(classes);
  return stubCore({
    hello: withPlugins(nestedRecord(classes.map(({ id }) => [id, { name: id.id }] as const)), replied),
    ...options,
    offered: { ...listed.offered, ...options.offered },
  });
}

const rename = (name: string): CommandCall[] => [{ id: interned("blockr.core", "change_block"), args: { id: "b", name } }];
const refused: CommandCall[] = [{ id: interned("blockr.core", "remove_link"), args: { id: "nowhere" } }];
const REFUSAL = 'The batch was refused at command 1, "remove_link of blockr.core"';

// A place of the test's, which records what core hands it and counts the
// times that core calls what it returned, and mounts the advanced action where
// the test asks.
function place() {
  const shown: PlaceArgs[] = [];
  let ended = 0;
  return {
    shown,
    ended: () => ended,
    advanced: (args: PlaceArgs) => {
      shown.push(args);
      return () => {
        ended++;
      };
    },
    // The args of the latest advanced action that core handed the place.
    last(): PlaceArgs {
      const args = shown.at(-1);
      if (args === undefined) throw new Error("Core handed the place nothing.");
      return args;
    },
  };
}

// The ids of the blocks that the deltas add.
function added(deltas: readonly Delta[]): string[] {
  return deltas.flatMap((delta) => Object.keys(delta.blocks?.add ?? {}));
}

// The element of a place, drawn by React, which calls mount() from a layout
// effect once React has committed the element, and the cleanup as the element
// goes, both within React's work.
// React hands the element to the component's state as it commits it, and
// commits again at once.
function InEffect({ mount }: { readonly mount: PlaceArgs["mount"] }): ReactElement {
  const [at, setAt] = useState<HTMLDivElement | null>(null);
  useLayoutEffect(() => (at === null ? undefined : mount(at)), [at, mount]);
  return createElement("div", { ref: setAt });
}

describe("opening an advanced action", () => {
  test("opens it in core's dialog as the user picks the row of a board action with an advanced action alone, titled with its label, and renders it with CoreApi, the target and a signal", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);

    const picked = s.menu({ block: "b" }).pick("Edit form");

    expect(s.menu()).toBeUndefined();
    const dialog = s.advanced();
    expect(dialog).toMatchObject({ title: "Edit form", target: { block: "b" } });
    await turn();
    expect(dialog?.el.textContent).toBe('The form of {"block":"b"}');
    const args = shown.last();
    expect(args.core).toBe(s.core);
    expect(args.target).toEqual({ block: "b" });
    expect(args).not.toHaveProperty("picked");
    expect(args).not.toHaveProperty("filter");
    expect(args.signal.aborted).toBe(false);

    // Closing the dialog, as Escape or its Close button does, ends it, and
    // the pick resolves.
    dialog?.close();
    await picked;
    expect(s.advanced()).toBeUndefined();
    expect(dialog?.closed()).toBe(true);
    expect(dialog?.el.isConnected).toBe(false);
    expect(args.signal.aborted).toBe(true);
    expect(shown.cleanups()).toBe(1);
    expect(s.core.store.canUndo()).toBe(false);
    s.stop();
  });

  test("opens it from trigger() on a board action with an advanced action alone, and from a quick action that gives no level for the target, where trigger() opens no menu", async () => {
    const shown = form();
    const link = asking("Create link", ["block", "board"], shown.module, {
      quick: (_board, target) =>
        "board" in target ? undefined : { rows: [{ kind: "item", label: "Iris", pick: () => [{ id: interned("blockr.core", "change_block"), args: { id: "b", name: "Linked" } }] }] },
    });
    const s = await stubbed([listing([link])]);

    const onBoard = s.core.boardActions.trigger(ofTest(link), { board: true }, { el });
    expect(s.menu()).toBeUndefined();
    expect(s.advanced()?.target).toEqual({ board: true });
    s.advanced()?.close();
    await onBoard;

    // On a block, the quick action gives a level, which shows as a menu.
    const onBlock = s.core.boardActions.trigger(ofTest(link), { block: "b" }, { el });
    expect(s.menu()?.level()).toMatchObject({ advanced: true, rows: [{ label: "Iris" }] });
    expect(s.advanced()).toBeUndefined();
    await s.menu()?.pick("Iris");
    await onBlock;
    expect(s.core.store.board().blocks.b?.name).toBe("Linked");
    s.stop();
  });

  test("opens it from the open icon of a level with the level's picked and the filter's text, and of an item with the item's advanced", async () => {
    const shown = form();
    const add = asking("Append test block", ["block"], shown.module, {
      quick: () => ({
        filter: true,
        picked: { input: "data" },
        rows: [
          { kind: "item", label: "Head", pick: () => rename("Head"), advanced: { class: "head" } },
          { kind: "item", label: "Sort", pick: () => rename("Sort") },
        ],
      }),
    });
    const s = await stubbed([listing([add])]);

    const menu = s.menu({ block: "b" });
    await menu.pick("Append test block");
    menu.type("Hea");
    const fromLevel = menu.openAdvanced();
    expect(menu.closed()).toBe(true);
    await turn();
    expect(shown.last()).toMatchObject({ picked: { input: "data" }, filter: "Hea", target: { block: "b" } });
    s.advanced()?.close();
    await fromLevel;

    const triggered = s.core.boardActions.trigger(ofTest(add), { block: "b" }, { el });
    const opened = s.menu();
    expect(() => opened?.openAdvanced("Sort")).toThrow('The item "Sort" shows no open icon.');
    void opened?.openAdvanced("Head");
    await turn();
    expect(shown.last()).toMatchObject({ picked: { class: "head" }, filter: "" });
    s.advanced()?.close();
    await triggered;
    expect(s.core.store.board().blocks.b?.name).toBe("Head");
    s.stop();
  });

  test("shows one advanced action at a time in core's dialog, so that opening another ends the one before", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);

    const first = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el });
    const dialog = s.advanced();
    await turn();
    const second = s.core.boardActions.trigger(ofTest(edit), { block: "c" }, { el });

    await first;
    expect(dialog?.closed()).toBe(true);
    expect(shown.renders[0]?.signal.aborted).toBe(true);
    expect(s.advanced()?.target).toEqual({ block: "c" });
    s.advanced()?.close();
    await second;
    s.stop();
  });

  test("raises module_failed about the plugin where the advanced action throws in render(), which core logs, and leaves the element empty", async () => {
    const edit = asking("Edit form", ["block"], {
      render: () => {
        throw new Error("No form.");
      },
    });
    const reported = logged();
    const s = await stubbed([listing([edit])]);

    const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el });
    await s.settled();
    reported.restore();

    const why = 'The advanced action of the board action "edit_form_action of blockr.test" failed in render(): No form.';
    expect(reported.errors().map((line) => line.message)).toEqual([why]);
    expect(held(s.core, (n) => notificationCode(n) === "module_failed")).toEqual([
      {
        severity: "error",
        message: why,
        source: { kind: "core", code: "module_failed", module: { object: { plugin: FORMS }, package: "blockr.test" } },
        about: { plugin: FORMS },
      },
    ]);
    expect(s.advanced()?.el.childNodes).toHaveLength(0);
    s.advanced()?.close();
    await triggered;
    s.stop();
  });
});

describe("done()", () => {
  test("runs the batch as one step of the user, with the commands that the caller's extend returns for the deltas that core planned, closes, and resolves trigger() once the advanced action has ended", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);
    const board = s.core.store.board();
    const seen: string[][] = [];
    let ended = false;

    const triggered = s.core.boardActions
      .trigger(ofTest(edit), { block: "b" }, {
        el,
        extend(deltas) {
          seen.push(added(deltas));
          return rename("Placed").map((call) => ({ ...call, args: { id: "n", name: "Placed" } }));
        },
      })
      .then(() => {
        ended = true;
      });
    await turn();
    const args = shown.last();
    await args.done([{ id: interned("blockr.core", "add_block"), args: { registry_id: { package: "blockr.core", id: "head_block" }, id: "n" } }]);

    expect(seen).toEqual([["n"]]);
    expect(s.core.store.board().blocks.n?.name).toBe("Placed");
    expect(s.advanced()).toBeUndefined();
    expect(args.signal.aborted).toBe(true);
    await triggered;
    expect(ended).toBe(true);
    s.core.store.undo();
    expect(s.core.store.board()).toEqual(board);
    expect(s.core.store.canUndo()).toBe(false);
    s.stop();
  });

  test("only closes without a batch, or with an empty one, and runs nothing", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);
    const board = s.core.store.board();

    for (const batch of [undefined, []]) {
      const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el });
      await turn();
      await shown.last().done(batch);
      await triggered;
      expect(s.advanced()).toBeUndefined();
    }

    expect(s.core.store.board()).toBe(board);
    expect(s.core.store.canUndo()).toBe(false);
    s.stop();
  });

  test("rejects with the refusal where the store refuses the batch, and the advanced action stays open, with its notifier taking the notifications, or else the caller's, or else core raising them", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);
    const refusals = () => held(s.core, (n) => notificationCode(n) === "board_edit_failed");
    const own: (readonly Notification[])[] = [];
    const caller: [string[], { package: string; id: string }][] = [];

    const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, {
      el,
      notifier(notifications, action) {
        caller.push([notifications.map(notificationCode), { package: action.package, id: action.id }]);
      },
    });
    await turn();
    const args = shown.last();
    await expect(
      args.done(refused, {
        notifier(notifications) {
          own.push(notifications);
        },
      }),
    ).rejects.toThrow(REFUSAL);
    expect(own.map((notifications) => notifications.map(notificationCode))).toEqual([["board_edit_failed"]]);
    expect(caller).toEqual([]);
    expect(args.signal.aborted).toBe(false);
    expect(s.advanced()?.closed()).toBe(false);

    // Without a notifier of its own, the caller's takes them, with the board
    // action.
    await expect(args.done(refused)).rejects.toThrow(REFUSAL);
    expect(caller).toEqual([[["board_edit_failed"], ofTest(edit)]]);
    expect(refusals()).toEqual([]);
    s.advanced()?.close();
    await triggered;

    // Without either, core raises them.
    const again = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el });
    await turn();
    await expect(shown.last().done(refused)).rejects.toThrow(REFUSAL);
    expect(refusals()).toHaveLength(1);
    expect(s.advanced()?.closed()).toBe(false);
    s.advanced()?.close();
    await again;
    s.stop();
  });

  test("rejects what is no batch, a second done() while one runs, one once the advanced action has ended, and a notifier that is no function", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);

    const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el });
    await turn();
    const args = shown.last();
    const done = args.done as (...given: unknown[]) => Promise<void>;
    await expect(done("rename")).rejects.toThrow(
      new TypeError(
        'The done() of the advanced action of the board action "edit_form_action of blockr.test" takes a batch of commands, as [{ id: core.id("blockr.core", "remove_block"), args: { id: "a" } }], or none.',
      ),
    );
    await expect(done(rename("First"), { notifier: "toast" })).rejects.toThrow(new TypeError("The `notifier` of done() is a function."));

    const first = args.done(rename("First"));
    await expect(args.done(rename("Second"))).rejects.toThrow('The advanced action of the board action "edit_form_action of blockr.test" runs a done() already.');
    await first;
    await triggered;
    await expect(args.done(rename("Third"))).rejects.toThrow(
      'The advanced action of the board action "edit_form_action of blockr.test" has ended, so its done() runs nothing.',
    );
    expect(s.core.store.board().blocks.b?.name).toBe("First");
    s.stop();
  });
});

describe("the place of an advanced action", () => {
  test("is the caller's advanced, in place of the frontend's, which core calls with the board action's label, the target, a mount() and a close()", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);
    const room = place();

    const picked = s.menu({ block: "b" }, { advanced: room.advanced }).pick("Edit form");

    expect(s.advanced()).toBeUndefined();
    const args = room.last();
    expect(args).toEqual({
      title: "Edit form",
      target: { block: "b" },
      mount: expect.any(Function) as PlaceArgs["mount"],
      close: expect.any(Function) as PlaceArgs["close"],
    });
    expect(shown.renders).toEqual([]);
    const at = document.createElement("div");
    const unmount = args.mount(at);
    // Core renders it once the work in which the place called mount() is
    // done.
    expect(at.childNodes).toHaveLength(0);
    await turn();
    expect(at.textContent).toBe('The form of {"block":"b"}');

    // The cleanup that mount() returns unmounts it and empties the element,
    // once the work in which the place called the cleanup is done, and a
    // mount afresh renders it again.
    unmount();
    expect(shown.cleanups()).toBe(0);
    await turn();
    expect(shown.cleanups()).toBe(1);
    expect(at.childNodes).toHaveLength(0);
    args.mount(at);
    await turn();
    expect(shown.renders).toHaveLength(2);
    expect(() => args.mount("sidebar" as unknown as HTMLElement)).toThrow(
      new TypeError("The `el` of mount() is the element in which core renders the advanced action."),
    );

    // The place's close() ends it, and the pick resolves.
    args.close();
    await picked;
    expect(shown.last().signal.aborted).toBe(true);
    expect(room.ended()).toBe(0);
    s.stop();
  });

  test("holds one mount, so that a second mount() ends the first and renders the advanced action afresh", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);
    const room = place();

    const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el, advanced: room.advanced });
    const args = room.last();
    const first = document.createElement("div");
    const second = document.createElement("div");
    const unmountFirst = args.mount(first);
    await turn();
    const before = shown.last();
    args.mount(second);
    await turn();

    expect(before.signal.aborted).toBe(true);
    expect(shown.cleanups()).toBe(1);
    expect(first.childNodes).toHaveLength(0);
    expect(second.textContent).toBe('The form of {"block":"b"}');

    // The cleanup of the mount before leaves the mount after it as it is.
    unmountFirst();
    await turn();
    expect(shown.last().signal.aborted).toBe(false);
    expect(second.textContent).toBe('The form of {"block":"b"}');

    await shown.last().done(rename("Second"));
    await triggered;
    expect(s.core.store.board().blocks.b?.name).toBe("Second");
    expect(second.childNodes).toHaveLength(0);
    expect(room.ended()).toBe(1);
    s.stop();
  });

  test("renders nothing for a mount() that a later one follows in the same work, and has the later mount() end the one before even if the place ends the later one in the same work", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);
    const room = place();
    const first = document.createElement("div");
    const second = document.createElement("div");

    const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el, advanced: room.advanced });
    const args = room.last();
    args.mount(first);
    args.mount(second);
    await turn();
    expect(shown.renders).toHaveLength(1);
    expect(shown.last().el).toBe(second);
    expect(first.childNodes).toHaveLength(0);

    args.mount(first)();
    await turn();
    expect(shown.renders).toHaveLength(1);
    expect(shown.last().signal.aborted).toBe(true);
    expect(second.childNodes).toHaveLength(0);
    expect(first.childNodes).toHaveLength(0);

    args.close();
    await triggered;
    expect(room.ended()).toBe(0);
    s.stop();
  });

  test("renders the advanced action in the element of the place's latest mount() and nowhere else once a turn has passed, unless the place has ended that mount or closed, and renders and unmounts nothing within the place's calls, through mounts, cleanups and a close in random orders", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);
    const live = (): number => shown.renders.length - shown.cleanups();

    for (let seed = 1; seed <= 100; seed++) {
      const draw = seeded(seed);
      const room = place();
      const elements: [HTMLElement, ...HTMLElement[]] = [document.createElement("div"), document.createElement("div"), document.createElement("div")];
      const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el, advanced: room.advanced });
      const args = room.last();
      // Each mount() that the place called: the element, the cleanup, and
      // whether the place has called the cleanup.
      const mounts: { readonly at: HTMLElement; readonly cleanup: () => void; ended: boolean }[] = [];
      let closed = false;
      const steps: string[] = [];
      // The renders and cleanups of the module at the last turn.
      let settled = [shown.renders.length, shown.cleanups()];
      const check = (): void => {
        const where = `seed ${String(seed)}: ${steps.join(", ")}`;
        const latest = mounts.at(-1);
        const at = closed || latest === undefined || latest.ended ? undefined : latest.at;
        expect(
          elements.map((each) => each.textContent),
          where,
        ).toEqual(elements.map((each) => (each === at ? 'The form of {"block":"b"}' : "")));
        expect(live(), where).toBe(at === undefined ? 0 : 1);
        if (at !== undefined) expect(shown.last().el, where).toBe(at);
        settled = [shown.renders.length, shown.cleanups()];
      };

      for (let i = 0; i < 30; i++) {
        const op = draw() < 0.03 ? "close" : pick(draw, ["mount", "mount", "cleanup", "cleanup", "turn"] as const);
        if (op === "turn") {
          await turn();
          steps.push("turn");
          check();
          continue;
        }
        if (op === "mount") {
          const at = pick(draw, elements);
          mounts.push({ at, cleanup: args.mount(at), ended: false });
          steps.push(`mount in ${String(elements.indexOf(at))}`);
        } else if (op === "cleanup") {
          const [one, ...more] = mounts.filter((each) => !each.ended);
          if (one === undefined) continue;
          const which = pick(draw, [one, ...more]);
          which.ended = true;
          which.cleanup();
          steps.push(`cleanup of mount ${String(mounts.indexOf(which))}`);
        } else {
          closed = true;
          args.close();
          steps.push("close");
        }
        expect([shown.renders.length, shown.cleanups()], `seed ${String(seed)}: ${steps.join(", ")}`).toEqual(settled);
      }

      closed = true;
      args.close();
      steps.push("close");
      await turn();
      check();
      await triggered;
      expect(room.ended()).toBe(0);
    }
    s.stop();
  });

  test("shows the advanced action with what the open icon handed it, and its done() runs the batch with the caller's extend and notifier", async () => {
    const shown = form();
    const append = asking("Append form", ["block"], shown.module, {
      quick: () => ({ filter: true, picked: { input: "data" }, rows: [{ kind: "item", label: "Head", pick: () => rename("Head") }] }),
    });
    const s = await stubbed([listing([append])]);
    const room = place();
    const extended: string[][] = [];
    const caller: string[][] = [];

    const menu = s.menu(
      { block: "b" },
      {
        advanced: room.advanced,
        extend(deltas) {
          extended.push(added(deltas));
          return [];
        },
        notifier(notifications) {
          caller.push(notifications.map(notificationCode));
        },
      },
    );
    await menu.pick("Append form");
    menu.type("Hea");
    const opened = menu.openAdvanced();
    room.last().mount(document.createElement("div"));
    await turn();
    const args = shown.last();
    expect(args).toMatchObject({ target: { block: "b" }, picked: { input: "data" }, filter: "Hea" });

    await expect(args.done(refused)).rejects.toThrow(REFUSAL);
    expect(caller).toEqual([["board_edit_failed"]]);

    await args.done([{ id: interned("blockr.core", "add_block"), args: { registry_id: { package: "blockr.core", id: "head_block" }, id: "n" } }]);
    await opened;
    expect(extended).toEqual([["n"]]);
    expect(room.ended()).toBe(1);
    s.stop();
  });

  test("hears once done() ends the advanced action, with a batch or without one, and mounts nothing after its end", async () => {
    const shown = form();
    const add = asking("Add form", ["board"], shown.module);
    const s = await stubbed([listing([add])]);
    const room = place();

    const triggered = s.core.boardActions.trigger(ofTest(add), { board: true }, { el, advanced: room.advanced });
    const args = room.last();
    args.mount(document.createElement("div"));
    await turn();
    await shown.last().done([{ id: interned("blockr.core", "add_block"), args: { registry_id: { package: "blockr.core", id: "head_block" }, id: "n" } }]);
    await triggered;

    expect(s.core.store.board().blocks.n).toBeDefined();
    expect(room.ended()).toBe(1);
    expect(shown.last().signal.aborted).toBe(true);

    // The advanced action has ended, so a mount() renders nothing, and a
    // close() tells the place nothing.
    const after = document.createElement("div");
    args.mount(after);
    await turn();
    expect(shown.renders).toHaveLength(1);
    expect(after.childNodes).toHaveLength(0);
    args.close();
    expect(room.ended()).toBe(1);

    const again = s.core.boardActions.trigger(ofTest(add), { board: true }, { el, advanced: room.advanced });
    room.last().mount(document.createElement("div"));
    await turn();
    await shown.last().done();
    await again;
    expect(room.ended()).toBe(2);
    s.stop();
  });

  test("hears that the advanced action ended only once it has returned, since core renders the advanced action only then, even if the place mounts it at once and the module calls done() as it renders", async () => {
    const edit = asking("Edit form", ["block"], {
      render: ({ done }) => {
        void done();
      },
    });
    const s = await stubbed([listing([edit])]);
    const heard: string[] = [];

    await s.core.boardActions.trigger(ofTest(edit), { block: "b" }, {
      el,
      advanced: (args) => {
        args.mount(document.createElement("div"));
        heard.push("returned");
        return () => {
          heard.push("ended");
        };
      },
    });

    expect(heard).toEqual(["returned", "ended"]);
    s.stop();
  });

  test("renders the advanced action even if a menu of the target no longer offers the board action by the time core renders it, since the opening checked that", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module, {
      offers: (board, target) => !("block" in target) || board.blocks[target.block]?.name !== "Hidden",
    });
    const s = await stubbed([listing([edit])]);
    const room = place();
    const at = document.createElement("div");

    const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el, advanced: room.advanced });
    await s.core.commands.run(interned("blockr.core", "change_block"), { id: "b", name: "Hidden" });
    expect(s.core.boardActions.on({ block: "b" }).map((action) => action.id)).not.toContain(edit.id);
    room.last().mount(at);
    await turn();

    expect(at.textContent).toBe('The form of {"block":"b"}');
    expect(room.ended()).toBe(0);
    room.last().close();
    await triggered;
    s.stop();
  });

  test("ends the advanced action, as a done() without a batch does, if the board no longer holds a board object that the target names by the time core comes to render it", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);
    const room = place();
    const at = document.createElement("div");

    const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "d" }, { el, advanced: room.advanced });
    await s.core.commands.run(interned("blockr.core", "remove_block"), { id: "d" });
    // Core watches the target from the render on, which waits for the mount.
    expect(room.ended()).toBe(0);
    room.last().mount(at);
    await triggered;

    expect(shown.renders).toEqual([]);
    expect(at.childNodes).toHaveLength(0);
    expect(room.ended()).toBe(1);
    s.stop();
  });

  test("renders nothing if the place ends the mount, or closes, in the work in which it called mount(), and tells the place nothing", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);
    const room = place();
    const at = document.createElement("div");

    const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el, advanced: room.advanced });
    room.last().mount(at)();
    await turn();
    expect(shown.renders).toEqual([]);

    room.last().mount(at);
    room.last().close();
    await triggered;
    await turn();
    expect(shown.renders).toEqual([]);
    expect(at.childNodes).toHaveLength(0);
    expect(room.ended()).toBe(0);
    s.stop();
  });

  test("renders nothing if core stops in the work in which the place called mount(), and the promise of trigger() resolves", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);
    const room = place();
    const at = document.createElement("div");

    const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el, advanced: room.advanced });
    room.last().mount(at);
    s.stop();
    await turn();
    await triggered;

    expect(shown.renders).toEqual([]);
    expect(at.childNodes).toHaveLength(0);
    expect(room.ended()).toBe(0);
  });

  test("ends the advanced action at once as the place closes, and unmounts it before trigger() resolves, once the work in which the place called close() is done", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);
    const room = place();
    const at = document.createElement("div");

    const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el, advanced: room.advanced });
    room.last().mount(at);
    await turn();
    const args = shown.last();
    room.last().close();
    expect(args.signal.aborted).toBe(false);
    await triggered;

    expect(args.signal.aborted).toBe(true);
    expect(shown.cleanups()).toBe(1);
    expect(at.childNodes).toHaveLength(0);
    s.stop();
  });

  test("lets a place that React draws call mount() and its cleanup from a layout effect, within React's work, so that an advanced action written in React draws there, its root later removes what it drew, and React logs no error", async () => {
    const edit = asking("Edit form", ["block"], { render: ({ el: at }) => drawForm(at, createElement("input", { "aria-label": "Name" })) });
    const s = await stubbed([listing([edit])]);
    const room = place();
    const host = document.createElement("div");
    document.body.append(host);
    const root = createRoot(host);
    let triggered: Promise<void> = Promise.resolve();

    // React commits the place's element, and calls mount() as it does.
    await step(() => {
      triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el, advanced: room.advanced });
      flushSync(() => {
        root.render(createElement(InEffect, { mount: room.last().mount }));
      });
    });
    const at = host.firstElementChild;
    expect(at?.querySelector('input[aria-label="Name"]')).not.toBeNull();

    // React takes the element off the page, and calls the cleanup as it does.
    await step(() => {
      flushSync(() => {
        root.render(null);
      });
    });
    expect(at?.childNodes).toHaveLength(0);

    room.last().close();
    await triggered;
    s.stop();
  });

  test("is the frontend's where the caller gives none, which core calls as a method of the frontend's module, and core's dialog where the frontend gives none", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const room = place();
    const frontend = {
      render: () => undefined,
      advanced(this: unknown, args: PlaceArgs) {
        expect(this).toBe(frontend);
        return room.advanced(args);
      },
    };
    const s = await stubbed([listing([edit])], {
      el: document.createElement("div"),
      offered: { "blockr.core": { basic_frontend_plugin: classModule({ frontend }) } },
    });

    const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el });
    expect(s.advanced()).toBeUndefined();
    expect(room.last()).toMatchObject({ title: "Edit form", target: { block: "b" } });
    room.last().close();
    await triggered;
    s.stop();

    // A frontend that gives no place, as core's basic frontend gives none,
    // leaves the advanced action to core's dialog.
    const none = await stubbed([listing([edit])], {
      el: document.createElement("div"),
      offered: { "blockr.core": { basic_frontend_plugin: classModule({ frontend: { render: () => undefined } }) } },
    });
    void none.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el });
    expect(none.advanced()?.title).toBe("Edit form");
    none.stop();
  });

  test("falls back to core's dialog where the place throws, which core logs", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);
    const reported = logged();

    const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, {
      el,
      advanced: () => {
        throw new Error("No sidebar.");
      },
    });
    reported.restore();
    await turn();

    expect(reported.errors().map((line) => line.message)).toEqual([
      `The place that was to show the advanced action of the board action "edit_form_action of blockr.test" failed, so core's dialog shows it: No sidebar.`,
    ]);
    expect(s.advanced()?.el.textContent).toBe('The form of {"block":"b"}');
    s.advanced()?.close();
    await triggered;
    s.stop();
  });
});

describe("ending an advanced action", () => {
  test("ends it as a done() without a batch does where a board object that its target names leaves the board", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block", "selection"], shown.module);
    const s = await stubbed([listing([edit])]);
    const room = place();

    const inDialog = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el });
    await turn();
    await s.core.commands.run(interned("blockr.core", "remove_block"), { id: "b" });
    await inDialog;
    expect(s.advanced()).toBeUndefined();
    expect(shown.last().signal.aborted).toBe(true);

    // In a caller's place, core calls what the place returned.
    const inPlace = s.core.boardActions.trigger(ofTest(edit), { selection: [{ block: "c" }, { link: "ad" }] }, { el, advanced: room.advanced });
    room.last().mount(document.createElement("div"));
    await turn();
    await s.core.commands.run(interned("blockr.core", "remove_link"), { id: "ad" });
    await inPlace;
    expect(room.ended()).toBe(1);
    expect(shown.last().signal.aborted).toBe(true);
    s.stop();
  });

  test("ends it on an input as the input's block leaves the board, and not as a link comes to feed the input", async () => {
    const shown = form();
    const edit = asking("Edit form", ["input"], shown.module);
    const s = await stubbed([listing([edit])]);

    await s.core.commands.run(interned("blockr.core", "remove_link"), { id: "ac" });
    const opened = s.core.boardActions.trigger(ofTest(edit), { block: "c", input: "x" }, { el });
    await turn();
    expect(shown.last().target).toEqual({ block: "c", input: "x" });
    // The board still holds the block, so the advanced action stays open, as
    // a form says itself that a link feeds the input now.
    await s.core.commands.run(interned("blockr.core", "add_link"), { from: "a", to: "c", input: "x" });
    expect(shown.last().signal.aborted).toBe(false);
    await s.core.commands.run(interned("blockr.core", "remove_block"), { id: "c" });
    await opened;
    expect(s.advanced()).toBeUndefined();
    expect(shown.last().signal.aborted).toBe(true);
    s.stop();
  });

  test("ends it once, as done() ends it, if the batch of a done() removes its target", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);
    const room = place();

    const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "f" }, { el, advanced: room.advanced });
    room.last().mount(document.createElement("div"));
    await turn();
    await shown.last().done([{ id: interned("blockr.core", "remove_block"), args: { id: "f" } }]);
    await triggered;

    expect(s.core.store.board().blocks.f).toBeUndefined();
    expect(room.ended()).toBe(1);
    s.stop();
  });

  test("ends every advanced action as the next board opens, and core's dialog closes", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);

    const triggered = s.core.boardActions.trigger(ofTest(edit), { block: "b" }, { el });
    const dialog = s.advanced();
    await turn();
    const args = shown.last();
    await s.core.store.open(JSON.stringify(HELLO.board));
    await s.settled();
    await triggered;

    expect(dialog?.closed()).toBe(true);
    expect(args.signal.aborted).toBe(true);
    s.stop();
  });
});

describe("mountAdvanced()", () => {
  test("renders the advanced action in the plugin's room with picked, runs the batch of each done() as one step and renders it again, and renders it again for a done() without a batch", async () => {
    const shown = form();
    const add = asking("Add form", ["board"], shown.module);
    const s = await stubbed([listing([add])]);
    const room = document.createElement("div");

    const unmount = s.core.boardActions.mountAdvanced(room, ofTest(add), { board: true }, { class: "head" });
    // Core renders it once the work in which the plugin called
    // mountAdvanced() is done.
    expect(room.childNodes).toHaveLength(0);
    await turn();
    expect(room.textContent).toBe('The form of {"board":true}');
    expect(shown.last()).toMatchObject({ picked: { class: "head" }, target: { board: true } });
    expect(shown.last()).not.toHaveProperty("filter");

    const first = shown.last();
    await first.done([{ id: interned("blockr.core", "add_block"), args: { registry_id: { package: "blockr.core", id: "head_block" }, id: "n" } }]);
    expect(Object.hasOwn(s.core.store.board().blocks, "n")).toBe(true);
    expect(first.signal.aborted).toBe(true);
    expect(shown.renders).toHaveLength(2);
    expect(shown.last()).toMatchObject({ picked: { class: "head" } });

    await shown.last().done();
    expect(shown.renders).toHaveLength(3);
    expect(room.textContent).toBe('The form of {"board":true}');

    // The cleanup unmounts it once the work in which the plugin called the
    // cleanup is done.
    unmount();
    expect(shown.last().signal.aborted).toBe(false);
    await turn();
    expect(shown.last().signal.aborted).toBe(true);
    expect(shown.cleanups()).toBe(3);
    expect(room.childNodes).toHaveLength(0);
    s.stop();
  });

  test("leaves the advanced action as it is where the store refuses the batch, and its done() rejects with the refusal", async () => {
    const shown = form();
    const add = asking("Add form", ["board"], shown.module);
    const s = await stubbed([listing([add])]);
    const handed: (readonly Notification[])[] = [];

    s.core.boardActions.mountAdvanced(document.createElement("div"), ofTest(add), { board: true });
    await turn();
    const args = shown.last();
    await expect(
      args.done(refused, {
        notifier(notifications) {
          handed.push(notifications);
        },
      }),
    ).rejects.toThrow(REFUSAL);

    expect(args.signal.aborted).toBe(false);
    expect(shown.renders).toHaveLength(1);
    expect(handed.map((notifications) => notifications.map(notificationCode))).toEqual([["board_edit_failed"]]);
    s.stop();
  });

  test("unmounts it and renders it no more where a board object that its target names leaves the board, and as the next board opens", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module);
    const s = await stubbed([listing([edit])]);
    const room = document.createElement("div");

    s.core.boardActions.mountAdvanced(room, ofTest(edit), { block: "b" });
    await turn();
    await s.core.commands.run(interned("blockr.core", "remove_block"), { id: "b" });
    expect(shown.last().signal.aborted).toBe(true);
    expect(room.childNodes).toHaveLength(0);
    expect(shown.renders).toHaveLength(1);

    s.core.boardActions.mountAdvanced(room, ofTest(edit), { block: "c" });
    await turn();
    const args = shown.last();
    const before = s.core;
    await s.core.store.open(JSON.stringify(HELLO.board));
    await s.settled();
    expect(args.signal.aborted).toBe(true);
    expect(() => before.boardActions.mountAdvanced(room, ofTest(edit), { block: "c" })).toThrow(
      "Another board opened, so core mounts nothing more of the board before.",
    );
    s.stop();
  });

  test("renders nothing if core stops in the work in which the plugin called mountAdvanced()", async () => {
    const shown = form();
    const add = asking("Add form", ["board"], shown.module);
    const s = await stubbed([listing([add])]);
    const room = document.createElement("div");

    s.core.boardActions.mountAdvanced(room, ofTest(add), { board: true });
    s.stop();
    await turn();

    expect(shown.renders).toEqual([]);
    expect(room.childNodes).toHaveLength(0);
  });

  test("renders nothing where a menu of the target does not offer the board action, and throws for an id that no board action has, a board action without an advanced action, and what is no target or no element", async () => {
    const shown = form();
    const edit = asking("Edit form", ["block"], shown.module, { offers: () => false });
    const s = await stubbed([listing([edit])]);
    const room = document.createElement("div");
    const mount = (...args: unknown[]) => (s.core.boardActions.mountAdvanced as (...given: unknown[]) => () => void)(...args);

    const unmount = mount(room, ofTest(edit), { block: "b" });
    await turn();
    expect(shown.renders).toEqual([]);
    unmount();
    expect(() => mount(room, { package: "blockr.test", id: "nowhere_action" }, { block: "b" })).toThrow(
      'No board action "nowhere_action of blockr.test" is registered.',
    );
    expect(() => mount(room, { package: "blockr.core", id: "remove_block_action" }, { block: "b" })).toThrow(
      'The board action "remove_block_action of blockr.core" has no advanced action to mount.',
    );
    expect(() => mount(room, ofTest(edit), { blok: "b" })).toThrow(TypeError);
    expect(() => mount("room", ofTest(edit), { block: "b" })).toThrow(
      new TypeError("The `el` of mountAdvanced() is the element in which core renders the advanced action."),
    );
    s.stop();
  });

  test("renders the advanced action once in each element in which the plugin has mounted it and not yet called the cleanup, and leaves every other element empty once a turn has passed, and renders and unmounts nothing within the plugin's calls, through mounts and cleanups in random orders", async () => {
    const shown = form();
    const add = asking("Add form", ["board"], shown.module);
    const s = await stubbed([listing([add])]);

    for (let seed = 1; seed <= 100; seed++) {
      const draw = seeded(seed);
      const elements: [HTMLElement, ...HTMLElement[]] = [document.createElement("div"), document.createElement("div"), document.createElement("div")];
      // The cleanup of each mount that the plugin has not ended, by its
      // element.
      // A plugin mounts in an element only once it has ended the mount there
      // before, as the effects of a component that React draws do.
      const live = new Map<HTMLElement, () => void>();
      const steps: string[] = [];
      // The renders and cleanups of the module at the last turn.
      let settled = [shown.renders.length, shown.cleanups()];
      const check = (): void => {
        const where = `seed ${String(seed)}: ${steps.join(", ")}`;
        expect(
          elements.map((each) => each.textContent),
          where,
        ).toEqual(elements.map((each) => (live.has(each) ? 'The form of {"board":true}' : "")));
        expect(shown.renders.length - shown.cleanups(), where).toBe(live.size);
        settled = [shown.renders.length, shown.cleanups()];
      };

      for (let i = 0; i < 30; i++) {
        const op = pick(draw, ["mount", "cleanup", "turn"] as const);
        if (op === "turn") {
          await turn();
          steps.push("turn");
          check();
          continue;
        }
        const at = pick(draw, elements);
        if (op === "mount") {
          if (live.has(at)) continue;
          live.set(at, s.core.boardActions.mountAdvanced(at, ofTest(add), { board: true }));
          steps.push(`mount in ${String(elements.indexOf(at))}`);
        } else {
          const cleanup = live.get(at);
          if (cleanup === undefined) continue;
          live.delete(at);
          cleanup();
          steps.push(`cleanup in ${String(elements.indexOf(at))}`);
        }
        expect([shown.renders.length, shown.cleanups()], `seed ${String(seed)}: ${steps.join(", ")}`).toEqual(settled);
      }

      for (const cleanup of live.values()) cleanup();
      live.clear();
      steps.push("cleanup of every mount");
      await turn();
      check();
    }
    s.stop();
  });
});
