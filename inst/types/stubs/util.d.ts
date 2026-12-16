import type { BlockStatus } from "../scheduler/index.ts";
import type { Board, OptionId } from "../types/board.ts";
import type { CoreApi, Raised } from "../types/core-api.ts";
import type { BlockContext } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import type { Log, LogLine } from "../types/log.ts";
/**
 * The status of a block that R evaluated at its first revision, with no
 * conditions.
 */
export declare const READY: BlockStatus;
/**
 * What a test gives a stub's block context: the block's name, status, linked
 * inputs and whether a demand keeps it evaluated, and in `options` the values of the board options that the
 * block's class reads, by the package of each and then by its id, as the board
 * holds them, as `{ "blockr.core": { n_rows: 5 } }`.
 */
export interface StubContext {
    /** The block's name, "Block" unless given. */
    readonly name?: string;
    /** The block's status, that of a ready block unless given. */
    readonly status?: BlockStatus;
    /** The block's linked inputs, none unless given. */
    readonly inputs?: BlockContext["inputs"];
    /** Whether a demand keeps the block evaluated, true unless given. */
    readonly demanded?: boolean;
    /**
     * The values of the board options that the block's class reads, by the
     * package of each and then by its id, none unless given.
     */
    readonly options?: Board["options"];
}
export declare function stubBlockContext(given?: StubContext): BlockContext;
export declare function optionValue(values: Board["options"], id: OptionId, where: string): Json;
export declare function holdsValues(values: Board["options"], recorded: Board["options"]): boolean;
export declare function withCore<H extends object>(host: H, core: CoreApi | undefined): H & {
    readonly core: CoreApi;
};
export declare function announcer<E extends string>(events: readonly E[]): {
    listen: (event: E, fn: () => void) => () => void;
    announce: (event: E) => void;
};
export declare function raisedHolder(): {
    notified: readonly Raised[];
    notify: (notification: Raised) => () => void;
};
export declare function lineHolder(pkg?: string | null): {
    logged: readonly LogLine[];
    log: Log;
};
export declare function acting<T>(fn: () => T | Promise<T>): Promise<T>;
export declare function actingNow(fn: () => void): void;
