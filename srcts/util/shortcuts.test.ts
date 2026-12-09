// The helpers for keyboard shortcuts that core ships as `@blockr/core/util`,
// which read a shortcut as core writes one, such as "Mod+S", on key presses of
// every set of modifiers.

import { describe, expect, test } from "vitest";
import { ariaShortcuts, matchesShortcut, onMac, shortcutLabel } from "./index.ts";

// Every set of the four modifiers that a key press holds.
const MODIFIER_SETS = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15].map((bits) => ({
  ctrlKey: (bits & 1) !== 0,
  metaKey: (bits & 2) !== 0,
  altKey: (bits & 4) !== 0,
  shiftKey: (bits & 8) !== 0,
}));

type Modifiers = (typeof MODIFIER_SETS)[number];

// The key presses of each key given with each set of modifiers.
function presses(keys: readonly string[]): { key: string; modifiers: Modifiers; event: KeyboardEvent }[] {
  return keys.flatMap((key) => MODIFIER_SETS.map((modifiers) => ({ key, modifiers, event: new KeyboardEvent("keydown", { key, ...modifiers }) })));
}

describe("matchesShortcut()", () => {
  test("matches the key press that the shortcut names, Mod by Ctrl or Cmd, whatever the case of the key or of the names, and no key press with another set of modifiers", () => {
    // Each shortcut, with whether a key press of a key and a set of modifiers
    // is the one that it names, as the notation has it.
    const shortcuts: readonly (readonly [string, (key: string, m: Modifiers) => boolean])[] = [
      ["Mod+S", (key, m) => key.toLowerCase() === "s" && (m.ctrlKey || m.metaKey) && !m.altKey && !m.shiftKey],
      ["mod+shift+s", (key, m) => key.toLowerCase() === "s" && (m.ctrlKey || m.metaKey) && !m.altKey && m.shiftKey],
      ["Ctrl+S", (key, m) => key.toLowerCase() === "s" && m.ctrlKey && !m.metaKey && !m.altKey && !m.shiftKey],
      ["Meta+Alt+S", (key, m) => key.toLowerCase() === "s" && !m.ctrlKey && m.metaKey && m.altKey && !m.shiftKey],
      ["Ctrl+Meta+S", (key, m) => key.toLowerCase() === "s" && m.ctrlKey && m.metaKey && !m.altKey && !m.shiftKey],
      ["S", (key, m) => key.toLowerCase() === "s" && !m.ctrlKey && !m.metaKey && !m.altKey && !m.shiftKey],
      ["Mod++", (key, m) => key === "+" && (m.ctrlKey || m.metaKey) && !m.altKey && !m.shiftKey],
      ["Shift+Backspace", (key, m) => key === "Backspace" && !m.ctrlKey && !m.metaKey && !m.altKey && m.shiftKey],
    ];
    for (const [text, named] of shortcuts) {
      for (const { key, modifiers, event } of presses(["s", "S", "x", "+", "Backspace"])) {
        expect(matchesShortcut(text, event), `${text} on ${key} with ${JSON.stringify(modifiers)}`).toBe(named(key, modifiers));
      }
    }
  });

  test("matches no key press for a shortcut that breaks the notation, so that a UI binds none", () => {
    const unreadable = ["", "Mod+", "Hyper+S", "Mod+Ctrl+S", "Mod+Meta+S", "Shift+Shift+S", "Mod+S+"];
    for (const text of unreadable) {
      for (const { event } of presses(["s", "S", "+"])) {
        expect(matchesShortcut(text, event), text).toBe(false);
      }
    }
  });

  test("matches no key press that names no key, as one of the browser's autofill", () => {
    const autofill = new Event("keydown") as KeyboardEvent;
    expect(matchesShortcut("Mod+S", autofill)).toBe(false);
    expect(matchesShortcut("S", autofill)).toBe(false);
  });
});

describe("ariaShortcuts()", () => {
  test("writes each shortcut as aria-keyshortcuts does, Mod as Control and as Meta, of a list in its order", () => {
    expect(ariaShortcuts("Mod+S")).toBe("Control+S Meta+S");
    expect(ariaShortcuts("Ctrl+Alt+Shift+k")).toBe("Control+Alt+Shift+k");
    expect(ariaShortcuts("Meta+Enter")).toBe("Meta+Enter");
    expect(ariaShortcuts(["Mod+Shift+Z", "Mod+Y"])).toBe("Control+Shift+Z Meta+Shift+Z Control+Y Meta+Y");
  });

  test("leaves out a shortcut that breaks the notation, and gives nothing where none is left", () => {
    expect(ariaShortcuts(["Hyper+S", "Mod+S"])).toBe("Control+S Meta+S");
    expect(ariaShortcuts("Hyper+S")).toBeUndefined();
    expect(ariaShortcuts([])).toBeUndefined();
    expect(ariaShortcuts(undefined)).toBeUndefined();
  });
});

describe("shortcutLabel()", () => {
  test("names a shortcut in glyphs on a Mac, with Mod as Command, and in words elsewhere, with Mod as Ctrl", () => {
    expect(["Mod+Shift+Z", "Ctrl+Alt+k", "Meta+Enter"].map((text) => shortcutLabel(text, true))).toEqual(["⌘⇧Z", "⌃⌥K", "⌘Enter"]);
    expect(["Mod+Shift+Z", "Ctrl+Alt+k", "Meta+Enter"].map((text) => shortcutLabel(text, false))).toEqual([
      "Ctrl+Shift+Z",
      "Ctrl+Alt+K",
      "Meta+Enter",
    ]);
  });

  test("names no shortcut that breaks the notation, nor none", () => {
    expect(shortcutLabel("Hyper+S", true)).toBeUndefined();
    expect(shortcutLabel(undefined, false)).toBeUndefined();
  });
});

describe("onMac()", () => {
  test("reads the platform that the window's navigator names, from its user agent's data where it has them", () => {
    const at = (navigator: object): Window => ({ navigator }) as unknown as Window;
    expect(onMac(at({ platform: "MacIntel" }))).toBe(true);
    expect(onMac(at({ platform: "iPhone" }))).toBe(true);
    expect(onMac(at({ platform: "Win32" }))).toBe(false);
    expect(onMac(at({ platform: "Linux x86_64", userAgentData: { platform: "macOS" } }))).toBe(true);
    expect(onMac(at({ platform: "MacIntel", userAgentData: { platform: "Windows" } }))).toBe(false);
  });
});
