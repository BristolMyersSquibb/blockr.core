/**
 * Core's basic frontend, the module of the plugin class
 * basic_frontend_plugin of blockr.core, whose default export is the class without
 * its id, with the `frontend` that draws the page, as Drawing the board has it
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#cores-basic-frontend).
 * An app runs it unless another of its plugins is a frontend, and it draws
 * every board that the app opens. Its class requires the theme that it draws
 * in.
 * The guide Plugins and the basic frontend follows how the frontend draws
 * the page, what it demands and has on screen, and where it shows each
 * notification
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html).
 * @module
 */
import type { PluginClassId } from "../../types/board.ts";
import type { CoreApi } from "../../types/core-api.ts";
import type { Watched } from "./demand.ts";
/**
 * The major of core's JS API that the module was built against, which core
 * checks as it loads the module.
 */
export declare const api = 1;
/** The plugin class without its id, with its `frontend`. */
declare const _default: {
    /** The frontend, which draws the page. */
    frontend: {
        /**
         * Draws the board that the store holds, and returns the cleanup that undoes
         * what it set up.
         */
        render: typeof render;
        /**
         * Opens the group of a block's stack, or a plugin's section, where the
         * user collapsed it, and scrolls the card or the section into view.
         */
        show: typeof show;
    };
};
export default _default;
declare function render({ el, core }: {
    el: HTMLElement;
    core: CoreApi;
    plugin: PluginClassId;
    signal: AbortSignal;
}): () => void;
declare function show({ object, el }: {
    object: Watched;
    el: HTMLElement;
}): void;
