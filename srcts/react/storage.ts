// The storage controls of the app's storage plugin, as a frontend reads them
// to draw them and to bind their shortcuts, which core ships to packages in
// its React SDK (./index.ts), so that every frontend reads them in one way
// (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.html).
// A frontend reads them afresh as it draws them and as the user presses a key,
// so that it draws and runs what controls() gives at that moment:
// 1. It calls controls() with its CoreApi and the id of the storage plugin's
//    class, which core.plugins.storage() gives beside the storage.
// 2. Of the controls of one list that share an id, it keeps the first, since
//    it keys each control by its id.
// 3. It leaves out a control of a kind that it does not know.
// 4. It draws the controls that are left in the order in which controls()
//    gives them.
// Where controls() throws, or gives what the frontend cannot read, no control
// draws, and the frontend shows a warning in their place. Core's basic
// frontend draws them in its toolbar (../modules/basic/toolbar.tsx), and the
// dock in its navbar
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.5#the-storage-plugins-controls).
// The storage plugin's controls() returns the controls at once, so where it
// throws, its code failed: the page's log gets the error with its stack, under
// an Error that names the plugin's class.

import { useEffect, useReducer, useRef } from "react";
import type { StorageControl } from "../store/index.ts";
import type { PluginClassId } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";
import { asError, errorMessage, idAttributes, idText, quoted } from "../internal/index.ts";
import { useBoard } from "./hooks.ts";

/** A button among the storage controls, those inside menus too. */
export type StorageButton = Extract<
  StorageControl,
  {
    /** That the control is a button. */
    readonly kind: "button";
  }
>;

/** The storage controls of the app's storage plugin, as a frontend draws them. */
export interface DrawnControls {
  /** The id of the storage plugin's class, which controls() was given. */
  readonly plugin: PluginClassId;
  /**
   * The controls, in the order in which controls() gave them: the first of
   * those of one list that share an id, of the kinds that a frontend knows,
   * and each menu with the same of its items.
   * It holds none where controls() failed.
   */
  readonly controls: readonly StorageControl[];
  /**
   * Why controls() failed, where it threw or gave what a frontend cannot
   * read, so that no control draws: an Error that names the storage plugin's
   * class, whose cause is what controls() threw.
   */
  readonly failure?: Error;
  /**
   * The ids that two controls of one list share, in the order in which they
   * came, of which a frontend draws only the first control.
   */
  readonly sharedIds: readonly string[];
}

const KINDS: ReadonlySet<string> = new Set(["button", "menu", "status"]);

/**
 * The storage controls of the app's storage plugin as a frontend draws them,
 * or undefined where the app runs no storage plugin.
 * It calls the storage's controls() with `core` and the id of the storage
 * plugin's class, and keeps of what it gives the controls that a frontend
 * draws, as `controls` says.
 * A frontend calls it afresh as it draws the controls and as the user presses
 * a key, so that it draws and runs what controls() gives at that moment.
 * The hook useStorageControls() calls it as a component draws.
 */
export function drawnControls(core: CoreApi): DrawnControls | undefined {
  const found = core.plugins.storage();
  if (found === undefined) return undefined;
  const { plugin, storage } = found;
  const shared = new Set<string>();
  try {
    const controls = distinct(storage.controls({ core, plugin }), shared);
    return { plugin, controls, sharedIds: [...shared] };
  } catch (error) {
    const failure = new Error(`The storage controls of the plugin "${idText(plugin)}" failed: ${errorMessage(error)}`, { cause: error });
    return { plugin, controls: [], failure, sharedIds: [] };
  }
}

/**
 * The storage controls of the app's storage plugin as drawnControls() gives
 * them, or undefined where the app runs no storage plugin, for a component
 * that draws them.
 * The component draws again whenever the storage's subscribe() calls back,
 * and as the board changes.
 * The page's log gets each problem that the hook finds once, rather than as
 * each drawing finds it again, as a line of blockr.core that names the storage
 * plugin's class: why controls() failed, with its stack, which ids two
 * controls of one list share, and why subscribe() failed.
 */
export function useStorageControls(core: CoreApi): DrawnControls | undefined {
  const storage = core.plugins.storage();
  const [, redraw] = useReducer((n: number) => n + 1, 0);
  useEffect(() => {
    if (storage?.storage.subscribe === undefined) return undefined;
    try {
      return storage.storage.subscribe(redraw);
    } catch (error) {
      core.log("blockr.core").error(asError(error), idAttributes("blockr.plugin.class_id", storage.plugin));
      return undefined;
    }
  }, [core, storage]);
  useBoard(core);
  const drawn = drawnControls(core);

  // The problems that the page's log got last, by their messages.
  const logged = useRef<{ failure?: string; shared?: string }>({});
  useEffect(() => {
    const failure = drawn?.failure;
    const shared = drawn === undefined || drawn.sharedIds.length === 0 ? undefined : sharedMessage(drawn);
    const last = logged.current;
    logged.current = { failure: failure?.message, shared };
    if (drawn === undefined) return;
    const attributes = idAttributes("blockr.plugin.class_id", drawn.plugin);
    if (failure !== undefined && failure.message !== last.failure) core.log("blockr.core").error(failure, attributes);
    if (shared !== undefined && shared !== last.shared) core.log("blockr.core").error(shared, attributes);
  });
  return drawn;
}

/**
 * The buttons among the storage controls, those inside menus too, in the
 * order in which a frontend draws them.
 */
export function buttonsFromControls(controls: readonly StorageControl[]): StorageButton[] {
  return controls.flatMap((control) => {
    if (control.kind === "button") return [control];
    if (control.kind === "menu") return buttonsFromControls(control.items);
    return [];
  });
}

/**
 * Runs the button, as a frontend does on a click and on its shortcut alike.
 * It calls run() before it awaits anything, so that run() still acts within
 * the user's click or key press, as a browser's file picker needs.
 * The storage plugin tells the user why one of its buttons failed, since it
 * alone knows its backend, and core tells the user why it refused what the
 * button asked of it, such as a board to open.
 * So the function writes a run() that rejects to the page's log, as a line of
 * blockr.core, and tells the user nothing.
 */
export async function runButton(core: Pick<CoreApi, "log">, button: StorageButton): Promise<void> {
  try {
    await button.run();
  } catch (error) {
    core.log("blockr.core").error(asError(error));
  }
}

// The line of the page's log that names the ids that two controls of one list
// share.
function sharedMessage({ plugin, sharedIds }: DrawnControls): string {
  return `Storage controls of one list of the plugin "${idText(plugin)}" share the ids ${quoted(sharedIds)}, so only the first of each draws.`;
}

// The controls of a list that a frontend draws: the first of those that share
// an id, of the kinds that it knows, and each menu with the same of its items.
// It adds to `shared` each id that it finds again.
function distinct(list: readonly StorageControl[], shared: Set<string>): StorageControl[] {
  const seen = new Set<string>();
  const kept: StorageControl[] = [];
  for (const control of list) {
    if (!KINDS.has(control.kind)) continue;
    if (seen.has(control.id)) {
      shared.add(control.id);
      continue;
    }
    seen.add(control.id);
    kept.push(control.kind === "menu" ? { ...control, items: distinct(control.items, shared) } : control);
  }
  return kept;
}
