import type { HelloReply } from "../protocol/index.ts";
import type { BlockId, Board, JsonBoard, OptionId, PluginClassId, RegistryId } from "../types/board.ts";
import type { Json } from "../types/json.ts";
import type { Option, Registrations } from "./registrations.ts";
export declare const FORMAT = 1;
/**
 * What the store names of what it dropped as it opened a board, so that the
 * user learns what to install.
 */
export interface Dropped {
    /**
     * What the store dropped, as a notification's `about` names a board object,
     * such as `{ block: "a" }`, with what only its kind of record has.
     */
    readonly about: {
        /**
         * A package that R could not load and that something on the board
         * comes from.
         * A package that the JSON board lists for nothing on the board goes
         * unnamed.
         */
        readonly package: string;
        /** The version of the package that the JSON board records. */
        readonly version: string;
    } | {
        /** A block whose class the block registry lacks, by its id. */
        readonly block: BlockId;
        /** The block's name, by which the user knows it. */
        readonly name: string;
        /** The registry id of the block's class. */
        readonly registry_id: RegistryId;
    } | {
        /**
         * The state of a plugin, by the id of its class, which the store drops
         * since the app runs no plugin of the class or no package registers the
         * class.
         */
        readonly plugin: PluginClassId;
    } | {
        /**
         * The value of a board option that no package registers, or that keeps
         * its value with the user, by the board option's id.
         */
        readonly option: OptionId;
        /**
         * "user" where the board option keeps its value with the user, whose
         * value the store drops from every JSON board that it opens.
         */
        readonly scope?: "user";
    };
    /**
     * The package that what the store dropped comes from: the package itself,
     * the package of a block's class or of a plugin's class, which their ids
     * hold, or the package that the JSON board records beside a board option's
     * value.
     * It is null where nothing names one, as for a block class that an app
     * script defines, whose id holds no package, or for a board option that no
     * package listed where the board was written.
     */
    readonly package: string | null;
}
export declare function parse(text: string): unknown;
export declare function checkJsonBoard(json: unknown): JsonBoard;
export declare function isVersion(value: unknown): value is number;
export declare function migratedOption(def: Option, value: Json, from: number): Json;
export declare function openJsonBoard(json: JsonBoard, reply: Pick<HelloReply, "packages" | "block_registry" | "plugins" | "options">, registrations: Registrations): {
    board: Board;
    dropped: Dropped[];
};
