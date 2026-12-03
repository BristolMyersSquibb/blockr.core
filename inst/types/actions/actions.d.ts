import type { CommandCall } from "../commands/index.ts";
import type { Store } from "../store/index.ts";
import type { BlockId, Board, PluginClassId } from "../types/board.ts";
import type { BoardObject, CoreApi, Notification, Notifier } from "../types/core-api.ts";
import type { Json } from "../types/json.ts";
import type { Lock } from "../protocol/index.ts";
import type { Refused } from "../internal/index.ts";
import type { AdvancedModule, Place, ShowDialog } from "./advanced.ts";
import type { CoreParts } from "./core.ts";
import type { DrivenMenu, QuickLevel } from "./quick.ts";
import type { Role } from "./roles.ts";
/**
 * What a board action acts on: the board, as the DAG's canvas offers it, one
 * board object, as a notification names one, an input of a block, as the
 * DAG's handle of an input offers it, or several board objects, as the DAG's
 * selection holds them.
 * An input is no board object, since the store holds no inputs: it is a slot
 * that the block's class declares. So its target names the block and the
 * input, as { block: "b", input: "y" }.
 * A variadic block's places are its links, which a target names as it names
 * any link. Its next place is the input "", as { block: "b", input: "" },
 * since a link with an empty input takes the next place of a variadic block.
 */
export type Target = {
    /** The board as a whole. */
    readonly board: true;
} | BoardObject | {
    /** The block whose input it is. */
    readonly block: BlockId;
    /** The input's name, or "" for the next place of a variadic block. */
    readonly input: string;
} | {
    /** Several board objects, as a selection holds them. */
    readonly selection: readonly BoardObject[];
};
export type { CommandCall };
/**
 * A board action: what a user triggers from a menu, a button or a gesture,
 * which may gather input and then runs commands of any package, as one undo
 * step of the user
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#a-board-action).
 * The guide to board actions follows how core offers a board action in a
 * menu and runs it
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html).
 */
export interface BoardAction {
    /**
     * Its id within its package, unique there, and ending in `_action` by
     * convention, so that it does not read as a command's id, as
     * "remove_block_action".
     */
    readonly id: string;
    /**
     * Its package: blockr.core for core's own, and the package of the plugin
     * class that lists it otherwise. Core sets it as it registers the board
     * action, as it sets the id of a plugin class, so that a definition leaves
     * it out, as Omit<BoardAction, "package">. A caller names the board action
     * by its id, of the two, as core.id("blockr.core", "remove_block_action").
     */
    readonly package: string;
    /** What a menu shows, as "Remove block". */
    readonly label: string;
    /**
     * SVG markup, as a block class's icon in the block registry, which a button
     * that offers the board action shows.
     */
    readonly icon?: string;
    /**
     * What its row in a menu shows beside the label for the target, as Copy
     * block ID shows the block's id.
     */
    detail?(board: Board, target: Target): string | undefined;
    /**
     * The kinds of target that it applies to, which name the menus that offer
     * it. Core hands it an input's target only where it names "input".
     */
    readonly on: readonly ("board" | "block" | "input" | "link" | "stack" | "option" | "plugin" | "selection")[];
    /**
     * What a menu may order and divide its rows by: core's "add", "edit",
     * "clipboard" or "remove", or one that packages name, as "export".
     */
    readonly category: string;
    /**
     * Whether a menu offers it for the target now, which core asks only for a
     * target of a kind that `on` names. A board action without it applies to
     * every such target.
     */
    offers?(board: Board, target: Target, lock: Lock): boolean;
    /**
     * What it does, where it asks the user nothing: the batch to run as one step
     * of the user, or a promise of it, as for reading the clipboard first. It
     * returns no batch where it does what it does without commands, as Copy
     * block ID puts the block's id on the clipboard.
     */
    run?(board: Board, target: Target, core: CoreApi): readonly CommandCall[] | undefined | Promise<readonly CommandCall[] | undefined>;
    /**
     * Its quick action, where it asks the user: the first level of rows that
     * shows at the trigger, which may wait, as for asking R for a block's
     * columns, or none for the target, where the edit takes more picks than two,
     * as Create link's on the board. It gives a level wherever the
     * board action has no advanced action, since nothing would open otherwise.
     */
    quick?(board: Board, target: Target, core: CoreApi): QuickLevel | undefined | Promise<QuickLevel | undefined>;
    /**
     * Its advanced action, which holds every option of the board action, and
     * which core shows in a place with enough room.
     */
    readonly advanced?: AdvancedModule;
    /**
     * The role that it plays, as "append_block_role": an edit that callers rely
     * on, as `Role` has it.
     * It plays the role only where the app picks it for the role, or where it is
     * the role's default and the app picks none.
     */
    readonly role?: string;
}
export interface BoardActions {
    register(plugin: PluginClassId, actions: readonly Omit<BoardAction, "package">[] | undefined, roles?: readonly Role[]): () => void;
    registered(): readonly BoardAction[];
    classOf(action: BoardAction): PluginClassId | undefined;
    role(id: string): Role | undefined;
    choosePlayers(picks: Json | undefined): void;
    player(role: string): BoardAction | undefined;
    offered(): readonly BoardAction[];
}
export declare function createBoardActions(parts: CoreParts): BoardActions;
export interface MenuPlace {
    readonly el: HTMLElement;
    readonly anchor: DOMRect;
}
export type ShowMenu = (menu: DrivenMenu, at: MenuPlace) => () => void;
export interface BoardActionsParts {
    readonly store: Pick<Store, "board" | "hasBoard" | "subscribe">;
    readonly lock: Lock;
    readonly core: () => CoreApi;
    readonly refused: Refused;
    readonly raiseAgain: (notification: Omit<Notification, "id">, notifier?: Notifier) => void;
    readonly show: ShowMenu;
    readonly frontend?: () => Place | undefined;
    readonly dialog: ShowDialog;
    readonly signal?: AbortSignal;
}
export declare function boardActionsApi(actions: BoardActions, parts: BoardActionsParts): CoreApi["boardActions"];
