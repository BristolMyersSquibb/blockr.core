// The shortcuts that a frontend binds on the page's document, which core ships
// to packages in its React SDK (./index.ts), so that every frontend binds them
// in one way:
// - Undo and redo, as Board updates leaves them to a frontend
//   (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.2#undo):
//   Mod+Z takes back the board's last step, whoever took it, and Mod+Shift+Z
//   or Mod+Y applies again the step that the last undo took back, with Mod
//   either Ctrl or Cmd. A frontend names them on its Undo and Redo buttons
//   with ariaShortcuts() of the same texts.
// - The shortcut of each button that the frontend gives, such as the buttons
//   among the storage controls that it draws, those inside a menu too
//   (./storage.ts). A key press runs the first button that matches it and is
//   not disabled, in the order given. Holding the keys down runs the button
//   once. The keys of undo and redo run undo and redo, never a button.
// In a text field, the shortcuts stay the field's own, so that they undo
// typing there.
// A shortcut is written as core writes one, such as "Mod+S", and the helpers
// of `@blockr/core/util` read it (../util/shortcuts.ts). A frontend binds no
// shortcut that they cannot read.

import type { CoreApi } from "../types/core-api.ts";
import { matchesShortcut } from "../internal/index.ts";
import { runButton } from "./storage.ts";
import type { StorageButton } from "./storage.ts";

/**
 * The shortcut of undo, which takes back the board's last step, whoever took
 * it, as bindShortcuts() binds it.
 * A frontend names it on its Undo button with ariaShortcuts(), and in its
 * tooltip with shortcutLabel(), both of `@blockr/core/util`.
 */
export const UNDO_SHORTCUTS = ["Mod+Z"] as const;

/**
 * The shortcuts of redo, which applies again the step that the last undo took
 * back, as bindShortcuts() binds them, the first of which a tooltip names.
 */
export const REDO_SHORTCUTS = ["Mod+Shift+Z", "Mod+Y"] as const;

/**
 * Listens on the document for the shortcuts of undo, of redo and of the
 * buttons given, until the returned cleanup runs.
 * A key press runs undo, redo or a button as a click does: core tells the user
 * why the store refused an undo or a redo, and runButton() logs a button whose
 * run() rejects.
 * The keys of undo and redo, as UNDO_SHORTCUTS and REDO_SHORTCUTS write them,
 * run undo and redo, never a button.
 * Otherwise a key press runs the first button that matches it and is not
 * disabled, in the order that `buttons` gives them, and holding the keys down
 * runs the button once.
 * The function `buttons` gives the buttons as the user presses a key, so that
 * a key press runs what the frontend draws at that moment, as the buttons
 * among the storage controls that buttonsFromControls() gives of
 * storageControls().
 * In a text field, and in a control whose keys are its own, such as a select,
 * the shortcuts stay the field's own, so that they undo typing there.
 */
export function bindShortcuts(
  doc: Document,
  core: Pick<CoreApi, "store" | "log">,
  buttons: () => readonly StorageButton[],
): () => void {
  function onKey(event: KeyboardEvent): void {
    if (event.defaultPrevented || editable(event.target)) return;
    const undo = UNDO_SHORTCUTS.some((shortcut) => matchesShortcut(shortcut, event));
    if (undo || REDO_SHORTCUTS.some((shortcut) => matchesShortcut(shortcut, event))) {
      event.preventDefault();
      try {
        if (undo) core.store.undo();
        else core.store.redo();
      } catch {
        // Core has told the user why the store refused it.
      }
      return;
    }
    const button = buttons().find(
      (b) => b.disabled !== true && b.shortcut !== undefined && matchesShortcut(b.shortcut, event),
    );
    if (button === undefined) return;
    event.preventDefault();
    if (!event.repeat) void runButton(core, button);
  }
  doc.addEventListener("keydown", onKey);
  return () => {
    doc.removeEventListener("keydown", onKey);
  };
}

// Whether the element takes text, or is a control whose keys are its own.
function editable(target: EventTarget | null): boolean {
  if (!(target instanceof HTMLElement)) return false;
  return target.isContentEditable || ["INPUT", "TEXTAREA", "SELECT"].includes(target.tagName);
}
