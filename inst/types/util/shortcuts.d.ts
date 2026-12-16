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
export declare function matchesShortcut(text: string, event: KeyboardEvent): boolean;
/**
 * The shortcuts as `aria-keyshortcuts` writes them, a shortcut or a list of
 * them, written as matchesShortcut() reads them.
 * It gives "Control+S Meta+S" for "Mod+S", and "Control+Shift+Z Meta+Shift+Z
 * Control+Y Meta+Y" for "Mod+Shift+Z" and "Mod+Y".
 * It leaves out a shortcut that matchesShortcut() cannot read, and gives
 * undefined where none is left, so that a button without a shortcut has no
 * `aria-keyshortcuts`.
 */
export declare function ariaShortcuts(texts: string | readonly string[] | undefined): string | undefined;
/**
 * The shortcut as a menu or a tooltip shows it, in the notation of blockr.ui's
 * design system: glyphs run together on a Mac, as "⌘⇧Z", and words joined by
 * "+" elsewhere, as "Ctrl+Shift+Z", where Mod is Command on a Mac and Ctrl
 * elsewhere.
 * It gives undefined for no shortcut, and for one that matchesShortcut()
 * cannot read, since a UI binds no such shortcut.
 * Where the page runs, onMac() says.
 */
export declare function shortcutLabel(text: string | undefined, mac: boolean): string | undefined;
/**
 * Whether the page in the window runs on a Mac, where Mod is Command, as its
 * navigator's platform says.
 */
export declare function onMac(win: Window): boolean;
