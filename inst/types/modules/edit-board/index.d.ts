/**
 * Core's Edit board plugin, the module of the plugin class
 * edit_board_plugin of blockr.core, whose default export is the class without its
 * id, with the plugin's `ui`, as The Edit board plugin has it
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.15).
 * An app runs it unless its rows leave it out, and every frontend places it as
 * it places any plugin whose class has a `ui`, where core mounts it with
 * mountPlugin().
 * The guide Plugins and the basic frontend shows what the plugin draws, and
 * how it runs each edit and says why the store refused one
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html).
 * @module
 */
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
        render(args: {
            core: import("../../index.ts").CoreApi;
        } & {
            readonly el: HTMLElement;
        }): () => void;
    };
};
export default _default;
