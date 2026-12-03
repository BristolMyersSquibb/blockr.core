import type { Bound } from "@blockr/ui";
import type { Change, Read } from "../binding/index.ts";
import type { Condition } from "../protocol/index.ts";
import type { BlockStatus, Scheduler } from "../scheduler/index.ts";
import type { BlockId, Board } from "../types/board.ts";
import type { BoardObject, CoreApi, CoreFailure, Notification } from "../types/core-api.ts";
import type { BlockHost, OptionHost, OutputHost, State } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
/**
 * What an output host holds at one moment. A renderer reads the board options
 * of its output family through the host's option(), whose values change only
 * with the output.
 */
export interface OutputSnapshot {
    /** The output that the host holds, as its output() gives it. */
    readonly output: Json;
    /** The output's binary body, as the host's body() gives it. */
    readonly body: Blob | null;
    /**
     * The parameters that the output was asked with, as the host's params() gives
     * them.
     */
    readonly params: Json;
    /**
     * Whether core is asking R for a newer output, as the host's loading() says.
     */
    readonly loading: boolean;
    /** Why the latest ask failed, as the host's error() gives it. */
    readonly error: Condition | CoreFailure | null;
}
/**
 * What the output host holds, for a renderer written in React, which draws
 * again as the host announces "output".
 */
export declare function useOutput(host: OutputHost): OutputSnapshot;
/**
 * Binds a block's state arg by its name, or a board option's value,
 * for as long as the component is mounted.
 * It gives the input that shows the value a Bound, the interface that
 * blockr.ui defines.
 * Given two functions in place of the name, it binds the value that the
 * first reads from the block's state, and submits the change that the
 * second builds, as bind() does with them, for an input that sets several
 * state args or edits part of one.
 * The binding takes the notification of each submit that the host refuses,
 * so that core raises none, since the component shows why as `error`.
 */
export declare function useValue<S extends State>(host: BlockHost<S>, key: Extract<keyof S, string>): Bound;
export declare function useValue<S extends State>(host: BlockHost<S>, read: Read<S>, change: Change<S>): Bound;
export declare function useValue<V extends Json>(host: OptionHost<V>): Bound;
/**
 * The last answer of a request, which stays while the request is asked
 * again, why the latest request failed, if it did,
 * and whether the request is being asked.
 * The answer is for older data while the request is being asked,
 * and once an ask failed,
 * such as for the block's inputs before their revisions changed.
 */
export interface Answered {
    /** The last answer, or undefined before the first. */
    readonly answer: Json | Blob | undefined;
    /** Why the latest ask failed, or null where it did not. */
    readonly error: string | null;
    /**
     * True from each ask until its answer or its failure,
     * as an output host's loading() is while core asks R for a newer output.
     */
    readonly loading: boolean;
}
/** What useRequest() takes beside the host and the request's name. */
export interface RequestOptions {
    /** The args that the request passes. */
    readonly args?: Readonly<Record<string, Json>>;
    /**
     * What else the request reads, such as a state arg that its function names,
     * so that the request is asked again as it changes.
     */
    readonly reads?: Json;
}
/**
 * Follows a request of the block's class or of the board option,
 * asked again whenever its parameters, what it reads
 * or the revisions of the block's linked data inputs change.
 */
export declare function useRequest<S extends State>(host: BlockHost<S>, name: string, options?: RequestOptions): Answered;
export declare function useRequest<V extends Json>(host: OptionHost<V>, name: string, options?: RequestOptions): Answered;
/**
 * The board, which the store keeps the same object until it announces a
 * change.
 * Given `select`, the hook gives what `select` takes from the board instead,
 * such as each block's name. The component then draws again only where that
 * changes, and not for a change of another part of the board, such as a
 * block's state.
 * What `select` takes is plain data: objects, arrays and values of JSON. The
 * hook compares it by value with jsonEqual(), and gives the object that it
 * gave before where the new data is equal to it. A Map or a Set does not do,
 * since jsonEqual() finds any two of them equal.
 * The function may also read what follows the board, such as the board
 * actions that core.boardActions.on() offers.
 * The hook calls an inline `select` again on each render, since it is a new
 * function each time.
 */
export declare function useBoard(core: Pick<CoreApi, "store">): Board;
export declare function useBoard<T>(core: Pick<CoreApi, "store">, select: (board: Board) => T): T;
/**
 * Whether the store's history holds a step to undo and a step to redo,
 * whoever took them, as a frontend's Undo and Redo buttons show it.
 */
export declare function useHistory(core: Pick<CoreApi, "store">): {
    /** Whether the history holds a step to undo. */
    readonly canUndo: boolean;
    /** Whether the history holds a step to redo. */
    readonly canRedo: boolean;
};
/**
 * The block's status, which the scheduler keeps the same object until it
 * announces that it changed.
 */
export declare function useStatus(core: {
    readonly scheduler: Pick<Scheduler, "status" | "subscribe">;
}, block: BlockId): BlockStatus | undefined;
/**
 * The notifications about the board object given, or every notification of
 * the board given null, in the order they came: those about a block for its
 * card, or those about a plugin for the plugin's UI and for the section that a
 * frontend draws for it.
 * CoreApi keeps the same array of them until one comes or goes, so the
 * component draws them again only then.
 * The board object goes by its kind and its id, so that a component may give
 * a new object on each render, as `{ plugin: id }`.
 */
export declare function useNotified(core: {
    readonly notifications: Pick<CoreApi["notifications"], "get" | "subscribe">;
}, about: BoardObject | null): readonly Notification[];
