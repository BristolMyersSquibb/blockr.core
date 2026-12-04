import type { Loader } from "../mount/index.ts";
import type { Json } from "../types/json.ts";
import type { ModuleId } from "../types/board.ts";
import type { ShowMenu } from "./actions.ts";
import type { OpenMenu } from "./quick.ts";
/**
 * What a module that draws the menus of board actions exports as its default,
 * beside the major of core's JS API that it was built against, as
 * `export const api = 1`.
 * The guide to board actions shows how core draws each menu with the module
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html#the-module-that-draws-menus).
 */
export interface MenuModule {
    /**
     * Draws the open menu at the anchor, and returns what core calls as the menu
     * closes.
     */
    render(args: {
        readonly menu: OpenMenu;
        readonly el: HTMLElement;
        readonly anchor: DOMRect;
    }): () => void;
}
export declare const MENU_OPTION = "board_action_menu";
export declare const CORE_MENU: ModuleId;
export declare const NO_MENUS: ShowMenu;
export declare function menuModule(loader: Pick<Loader, "module">, value: Json | undefined): Promise<ShowMenu>;
export declare function drawWith(module: MenuModule, id?: string): ShowMenu;
