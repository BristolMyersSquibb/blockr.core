// How a frontend binds the shortcuts of undo, of redo and of the buttons that
// it draws through bindShortcuts() of core's React SDK, on key presses of every
// set of modifiers, on a CoreApi whose store records the steps that it takes.
// Core's basic frontend binds the buttons among the storage controls, which
// its page tests cover (../modules/basic/index.test.tsx).

import { afterEach, describe, expect, test } from "vitest";
import type { CoreApi } from "../types/core-api.ts";
import { asError } from "../internal/index.ts";
import { ariaShortcuts, shortcutLabel } from "../util/index.ts";
import { bindShortcuts, REDO_SHORTCUTS, UNDO_SHORTCUTS } from "./index.ts";
import type { StorageButton } from "./index.ts";

// Every set of the four modifiers that a key press holds.
const MODIFIER_SETS = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15].map((bits) => ({
  ctrlKey: (bits & 1) !== 0,
  metaKey: (bits & 2) !== 0,
  altKey: (bits & 4) !== 0,
  shiftKey: (bits & 8) !== 0,
}));

// What bindShortcuts() reads of CoreApi: the store, whose undo() and redo()
// record the step that they take and throw where the test has the store
// refuse it, and the log, which keeps the errors written to it.
function recording(refused = false) {
  const steps: string[] = [];
  const errors: Error[] = [];
  const take = (step: string) => (): void => {
    steps.push(step);
    if (refused) throw new Error(`The store refused the ${step}.`);
  };
  const log = {
    error: (message: string | Error) => {
      errors.push(asError(message));
    },
    warn: () => undefined,
    info: () => undefined,
    debug: () => undefined,
    trace: () => undefined,
  };
  // The store's other members and the log's are never read.
  const core = { store: { undo: take("undo"), redo: take("redo") }, log: () => log } as unknown as Pick<CoreApi, "store" | "log">;
  return { core, steps, errors };
}

// A button of the storage controls with the shortcut given, whose run()
// records its id among `runs`.
function button(id: string, shortcut: string, runs: string[], more: Partial<StorageButton> = {}): StorageButton {
  return {
    kind: "button",
    id,
    label: id,
    shortcut,
    run: () => {
      runs.push(id);
      return Promise.resolve();
    },
    ...more,
  };
}

// Presses the key on the element, and gives the key press.
function press(target: EventTarget, key: string, init: KeyboardEventInit = {}): KeyboardEvent {
  const event = new KeyboardEvent("keydown", { key, bubbles: true, cancelable: true, ...init });
  target.dispatchEvent(event);
  return event;
}

const unbinds: (() => void)[] = [];

function bound(...args: Parameters<typeof bindShortcuts>): void {
  unbinds.push(bindShortcuts(...args));
}

afterEach(() => {
  for (const unbind of unbinds.splice(0)) unbind();
  document.body.replaceChildren();
});

describe("bindShortcuts()", () => {
  test("runs undo on Mod+Z, redo on Mod+Shift+Z and on Mod+Y, with Mod either Ctrl or Cmd, and a button on its shortcut, but never on the keys of undo and redo", () => {
    // The store's steps and the buttons' runs, in the order taken.
    const { core, steps } = recording();
    // Buttons whose shortcuts are those of undo and redo never run.
    bound(document, core, () => [button("back", "Mod+Z", steps), button("again", "Mod+Y", steps), button("save", "Mod+S", steps)]);

    for (const key of ["z", "Z", "y", "Y", "s", "x"]) {
      for (const modifiers of MODIFIER_SETS) {
        const { ctrlKey, metaKey, altKey, shiftKey } = modifiers;
        const mod = (ctrlKey || metaKey) && !altKey;
        const named = key.toLowerCase();
        // What the notation has the key press run, if anything.
        const expected =
          mod && named === "z"
            ? shiftKey
              ? "redo"
              : "undo"
            : mod && !shiftKey && named === "y"
              ? "redo"
              : mod && !shiftKey && named === "s"
                ? "save"
                : undefined;
        const before = steps.length;
        const event = press(document.body, key, modifiers);
        const what = `${key} with ${JSON.stringify(modifiers)}`;
        expect(steps.slice(before), what).toEqual(expected === undefined ? [] : [expected]);
        // The page takes the key press from the browser only where it runs
        // something.
        expect(event.defaultPrevented, what).toBe(expected !== undefined);
      }
    }
  });

  test("takes the buttons as the user presses a key, and runs the first that matches it and is not disabled, once while the keys are held", () => {
    const { core } = recording();
    const runs: string[] = [];
    let buttons: readonly StorageButton[] = [
      button("locked", "Mod+S", runs, { disabled: true }),
      button("save", "Mod+S", runs),
      button("draft", "Mod+S", runs),
    ];
    bound(document, core, () => buttons);

    press(document.body, "s", { ctrlKey: true });
    // Holding the keys down runs the button once, and still keeps the key
    // press from the browser.
    const held = press(document.body, "s", { ctrlKey: true, repeat: true });
    expect(runs).toEqual(["save"]);
    expect(held.defaultPrevented).toBe(true);

    buttons = [button("publish", "Mod+Shift+P", runs)];
    press(document.body, "s", { metaKey: true });
    press(document.body, "P", { metaKey: true, shiftKey: true });
    expect(runs).toEqual(["save", "publish"]);
  });

  test("leaves the keys to a text field, a select and an element whose content the user edits, and leaves a key press that a handler took before it", () => {
    const { core, steps } = recording();
    const runs: string[] = [];
    bound(document, core, () => [button("save", "Mod+S", runs)]);

    const editing = document.createElement("div");
    editing.contentEditable = "true";
    const inside = document.createElement("span");
    editing.append(inside);
    const fields = [document.createElement("input"), document.createElement("textarea"), document.createElement("select"), editing];
    document.body.append(...fields);
    for (const field of [...fields, inside]) {
      const event = press(field, "z", { ctrlKey: true });
      press(field, "s", { ctrlKey: true });
      expect(event.defaultPrevented, field.tagName).toBe(false);
    }
    expect([steps, runs]).toEqual([[], []]);

    // A control that handles the key press itself, before it reaches the
    // document.
    const handling = document.createElement("button");
    document.body.append(handling);
    handling.addEventListener("keydown", (event) => {
      event.preventDefault();
    });
    press(handling, "z", { ctrlKey: true });
    expect(steps).toEqual([]);
    press(document.body, "z", { ctrlKey: true });
    expect(steps).toEqual(["undo"]);
  });

  test("keeps going where the store refuses an undo, of which core tells the user, and logs a button whose run() rejects", async () => {
    const { core, steps, errors } = recording(true);
    const failing = button("save", "Mod+S", [], { run: () => Promise.reject(new Error("Connect is down.")) });
    bound(document, core, () => [failing]);

    expect(press(document.body, "z", { ctrlKey: true }).defaultPrevented).toBe(true);
    press(document.body, "y", { ctrlKey: true });
    expect(steps).toEqual(["undo", "redo"]);

    press(document.body, "s", { ctrlKey: true });
    await new Promise((resolve) => setTimeout(resolve, 0));
    expect(errors.map((error) => error.message)).toEqual(["Connect is down."]);
  });

  test("stops listening once its cleanup runs", () => {
    const { core, steps } = recording();
    const unbind = bindShortcuts(document, core, () => []);
    unbind();
    press(document.body, "z", { ctrlKey: true });
    expect(steps).toEqual([]);
  });
});

describe("the shortcuts of undo and redo", () => {
  test("are the texts that a frontend names on its Undo and Redo buttons, Cmd+Y among them", () => {
    expect([ariaShortcuts(UNDO_SHORTCUTS), ariaShortcuts(REDO_SHORTCUTS)]).toEqual([
      "Control+Z Meta+Z",
      "Control+Shift+Z Meta+Shift+Z Control+Y Meta+Y",
    ]);
    expect([shortcutLabel(UNDO_SHORTCUTS[0], true), shortcutLabel(REDO_SHORTCUTS[0], false)]).toEqual(["⌘Z", "Ctrl+Shift+Z"]);
  });
});
