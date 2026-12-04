import type { PluginClassId } from "../types/board.ts";
import type { BoardAction } from "./actions.ts";
/**
 * A role: an edit that callers rely on, which one board action plays in each
 * app, by default the board action that the role names, or one that the app
 * picks in the blockr option `board_actions`
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#roles).
 * The guide to board actions lists core's roles, and how core checks the
 * board action that plays each
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html#roles).
 */
export interface Role {
    /** Global, naming no package, as "append_block_role". */
    readonly id: string;
    /** The targets of the board action that plays it. */
    readonly on: BoardAction["on"];
    /**
     * The board action that plays it where the app picks none, one of the
     * board actions of the role's class, by its id within the class's package,
     * as "append_block_action".
     */
    readonly default: string;
    /**
     * Where a caller mounts the advanced action of the board action that plays
     * it, as the Edit board plugin mounts that of Add block.
     */
    readonly advanced?: true;
}
export declare const CORE_ROLES: readonly Role[];
export declare function checkedPlayer(role: Role, action: BoardAction | undefined): {
    readonly player: BoardAction;
} | {
    readonly why: string;
};
export declare function checkedRoles(plugin: PluginClassId, given: unknown, taken: ReadonlyMap<string, string>, actions: readonly BoardAction[]): readonly Role[];
