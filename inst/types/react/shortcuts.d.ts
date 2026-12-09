import type { CoreApi } from "../types/core-api.ts";
import type { StorageButton } from "./storage.ts";
/**
 * The shortcut of undo, which takes back the board's last step, whoever took
 * it, as bindShortcuts() binds it.
 * A frontend names it on its Undo button with ariaShortcuts(), and in its
 * tooltip with shortcutLabel(), both of `@blockr/core/util`.
 */
export declare const UNDO_SHORTCUTS: readonly ["Mod+Z"];
/**
 * The shortcuts of redo, which applies again the step that the last undo took
 * back, as bindShortcuts() binds them, the first of which a tooltip names.
 */
export declare const REDO_SHORTCUTS: readonly ["Mod+Shift+Z", "Mod+Y"];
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
export declare function bindShortcuts(doc: Document, core: Pick<CoreApi, "store" | "log">, buttons: () => readonly StorageButton[]): () => void;
