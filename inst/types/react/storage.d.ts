import type { StorageControl } from "../store/index.ts";
import type { PluginClassId } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";
/** A button among the storage controls, those inside menus too. */
export type StorageButton = Extract<StorageControl, {
    /** That the control is a button. */
    readonly kind: "button";
}>;
/** The storage controls of the app's storage plugin, as a frontend draws them. */
export interface DrawnStorageControls {
    /** The id of the storage plugin's class, which controls() was given. */
    readonly plugin: PluginClassId;
    /**
     * The controls, in the order in which controls() gave them: the first of
     * those of one list that share an id, of the kinds that a frontend knows,
     * and each menu with the same of its items.
     * It holds none if the controls failed.
     */
    readonly controls: readonly StorageControl[];
    /**
     * Why the controls failed, so that no control draws: controls() threw or
     * gave what a frontend cannot read, or, as useStorageControls() gives it,
     * the storage's subscribe() threw.
     * It is an Error that names the storage plugin by its name among the app's
     * plugins, and whose cause is what the plugin's code threw.
     */
    readonly failure?: Error;
    /**
     * The ids that two controls of one list share, in the order in which they
     * came, of which a frontend draws only the first control.
     */
    readonly sharedIds: readonly string[];
}
/**
 * The storage controls of the app's storage plugin as a frontend draws them,
 * or undefined if the app runs no storage plugin.
 * It calls the storage's controls() with `core` and the id of the storage
 * plugin's class, and keeps of what it gives the controls that a frontend
 * draws, as `controls` says.
 * A frontend calls it afresh as it draws the controls and as the user presses
 * a key, so that it draws and runs what controls() gives at that moment.
 * The hook useStorageControls() calls it as a component draws.
 */
export declare function storageControls(core: CoreApi): DrawnStorageControls | undefined;
/**
 * The storage controls of the app's storage plugin as storageControls() gives
 * them, or undefined if the app runs no storage plugin, for a component that
 * draws them.
 * The component draws again whenever the storage's subscribe() calls back,
 * and as the board changes.
 * If subscribe() throws, the hook gives no control, and gives why as
 * `failure`, as for a controls() that throws, since the controls would no
 * longer follow the plugin.
 * The failure holds until the hook gets the CoreApi of the next board, for
 * which it calls subscribe() again.
 * The page's log gets each problem that the hook finds once, rather than as
 * each drawing finds it again, as a line of blockr.core whose attributes name
 * the storage plugin's class: why the controls failed, with the stack of what
 * the plugin's code threw, and which ids two controls of one list share.
 */
export declare function useStorageControls(core: CoreApi): DrawnStorageControls | undefined;
/**
 * The buttons among the storage controls, those inside menus too, in the
 * order in which a frontend draws them.
 */
export declare function buttonsFromControls(controls: readonly StorageControl[]): StorageButton[];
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
export declare function runButton(core: Pick<CoreApi, "log">, button: StorageButton): Promise<void>;
