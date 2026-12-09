// Keyboard shortcuts as core writes them, which core ships to packages in
// `@blockr/core/util` (./index.ts), so that every UI reads a shortcut as core
// does.
// A shortcut is written as a command's is, such as "Mod+S": the names of the
// modifiers, then the name of the key, joined by "+". The modifiers are Mod,
// which is Ctrl or Cmd, Ctrl, Alt, Shift and Meta, which is Cmd on a Mac. The
// key is named as the `key` of a key press names it, as "S", "Backspace" or
// "+". Case does not matter in either. A shortcut names each modifier once,
// and names neither Ctrl nor Meta beside Mod.
// No helper here reads a shortcut that breaks these rules, so that a UI binds
// no such shortcut.
// A frontend binds the shortcuts of undo, of redo and of the buttons among the
// storage controls with bindShortcuts() of core's React SDK
// (../react/shortcuts.ts), and core's menu the key that opens an advanced
// action (../modules/board-action-menu).

/**
 * Whether the key press is the one that the shortcut names, as "Mod+S" names
 * Ctrl+S and Cmd+S.
 * A shortcut is written as a command's is: the names of its modifiers, then
 * the name of its key, joined by "+".
 * The modifiers are Mod, which is Ctrl or Cmd, Ctrl, Alt, Shift and Meta,
 * which is Cmd on a Mac.
 * The key is named as the `key` of a key press names it, as "S", "Backspace"
 * or "+".
 * Case does not matter in either.
 * A shortcut names each modifier once, and names neither Ctrl nor Meta beside
 * Mod.
 * It gives false for a shortcut that breaks these rules, so that a UI binds no
 * such shortcut, and for a key press that names no key, as one of the
 * browser's autofill.
 */
export function matchesShortcut(text: string, event: KeyboardEvent): boolean {
  const shortcut = readShortcut(text);
  // A key press of the browser's autofill names no key.
  const key: unknown = event.key;
  if (shortcut === undefined || typeof key !== "string" || key.toLowerCase() !== shortcut.key.toLowerCase()) {
    return false;
  }
  if (event.altKey !== shortcut.alt || event.shiftKey !== shortcut.shift) return false;
  if (shortcut.mod) return event.ctrlKey || event.metaKey;
  return event.ctrlKey === shortcut.ctrl && event.metaKey === shortcut.meta;
}

/**
 * The shortcuts as `aria-keyshortcuts` writes them, a shortcut or a list of
 * them, written as matchesShortcut() reads them.
 * It gives "Control+S Meta+S" for "Mod+S", and "Control+Shift+Z Meta+Shift+Z
 * Control+Y Meta+Y" for "Mod+Shift+Z" and "Mod+Y".
 * It leaves out a shortcut that matchesShortcut() cannot read, and gives
 * undefined where none is left, so that a button without a shortcut has no
 * `aria-keyshortcuts`.
 */
export function ariaShortcuts(texts: string | readonly string[] | undefined): string | undefined {
  const given = texts === undefined ? [] : typeof texts === "string" ? [texts] : texts;
  const written = given.flatMap((text) => {
    const shortcut = readShortcut(text);
    if (shortcut === undefined) return [];
    const rest = [...(shortcut.alt ? ["Alt"] : []), ...(shortcut.shift ? ["Shift"] : []), shortcut.key];
    const firsts = shortcut.mod
      ? [["Control"], ["Meta"]]
      : [[...(shortcut.ctrl ? ["Control"] : []), ...(shortcut.meta ? ["Meta"] : [])]];
    return firsts.map((first) => [...first, ...rest].join("+"));
  });
  return written.length === 0 ? undefined : written.join(" ");
}

/**
 * The shortcut as a menu or a tooltip shows it, in the notation of blockr.ui's
 * design system: glyphs run together on a Mac, as "⌘⇧Z", and words joined by
 * "+" elsewhere, as "Ctrl+Shift+Z", where Mod is Command on a Mac and Ctrl
 * elsewhere.
 * It gives undefined for no shortcut, and for one that matchesShortcut()
 * cannot read, since a UI binds no such shortcut.
 * Where the page runs, onMac() says.
 */
export function shortcutLabel(text: string | undefined, mac: boolean): string | undefined {
  const shortcut = text === undefined ? undefined : readShortcut(text);
  if (shortcut === undefined) return undefined;
  const key = shortcut.key.length === 1 ? shortcut.key.toUpperCase() : shortcut.key;
  if (mac) {
    const glyphs = [
      ...(shortcut.ctrl ? ["⌃"] : []),
      ...(shortcut.alt ? ["⌥"] : []),
      ...(shortcut.mod || shortcut.meta ? ["⌘"] : []),
      ...(shortcut.shift ? ["⇧"] : []),
    ];
    return [...glyphs, key].join("");
  }
  const words = [
    ...(shortcut.mod || shortcut.ctrl ? ["Ctrl"] : []),
    ...(shortcut.alt ? ["Alt"] : []),
    ...(shortcut.shift ? ["Shift"] : []),
    ...(shortcut.meta ? ["Meta"] : []),
  ];
  return [...words, key].join("+");
}

/**
 * Whether the page in the window runs on a Mac, where Mod is Command, as its
 * navigator's platform says.
 */
export function onMac(win: Window): boolean {
  const nav = win.navigator as Navigator & { readonly userAgentData?: { readonly platform?: string } };
  return /mac|iphone|ipad/i.test(nav.userAgentData?.platform ?? nav.platform);
}

interface Shortcut {
  readonly key: string;
  readonly mod: boolean;
  readonly ctrl: boolean;
  readonly alt: boolean;
  readonly shift: boolean;
  readonly meta: boolean;
}

const MODIFIERS: readonly string[] = ["mod", "ctrl", "alt", "shift", "meta"];

// The shortcut that the text names, or undefined where the text breaks the
// rules above.
function readShortcut(text: string): Shortcut | undefined {
  // The key follows the last "+" before the text's last character, so that
  // "Mod++" names the key "+".
  const at = text.length < 2 ? -1 : text.lastIndexOf("+", text.length - 2);
  const key = text.slice(at + 1);
  const names = at < 0 ? [] : text.slice(0, at).toLowerCase().split("+");
  if (key === "" || new Set(names).size < names.length || !names.every((name) => MODIFIERS.includes(name))) {
    return undefined;
  }
  const has = (name: string): boolean => names.includes(name);
  if (has("mod") && (has("ctrl") || has("meta"))) return undefined;
  return { key, mod: has("mod"), ctrl: has("ctrl"), alt: has("alt"), shift: has("shift"), meta: has("meta") };
}
