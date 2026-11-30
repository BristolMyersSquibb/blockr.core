/**
 * Core's Edit board plugin, the module of the plugin class
 * edit_board_plugin of blockr.core, whose default export is the class without its
 * id, with the plugin's `ui`, as The Edit board plugin has it
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.15).
 * An app runs it unless its rows leave it out, and every frontend places it as
 * it places any plugin whose class has a `ui`, where core mounts it with
 * mountPlugin().
 * @module
 */
import type { CoreApi } from "../../types/core-api.ts";
/**
 * The major of core's JS API that the module was built against, which core
 * checks as it loads the module.
 */
export declare const api = 1;
/** The plugin class without its id, with its `ui`. */
declare const _default: {
    /**
     * The plugin's UI, which every frontend places as it places any plugin whose
     * class has a `ui`.
     */
    ui: {
        /** Draws the plugin in `el`, and returns the cleanup that unmounts it. */
        render({ el, core }: {
            el: HTMLElement;
            core: CoreApi;
            signal: AbortSignal;
        }): () => void;
    };
};
export default _default;
