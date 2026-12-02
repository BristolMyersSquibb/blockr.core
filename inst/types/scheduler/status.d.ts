import type { Graph } from "../graph/index.ts";
import type { Condition, Reply } from "../protocol/index.ts";
import type { BlockId } from "../types/board.ts";
import type { Inputs } from "./recipes.ts";
/**
 * A block's status is the first of these that holds:
 * - It reads `waiting` while an input or a block upstream keeps it from
 *   running, as its `keptWaiting` says.
 * - It reads `failed` while the transport could not send the evaluation of
 *   its revision, and `stale` once the revision moves on, until R replies.
 * - It reads `unevaluated` before its first reply.
 * - It reads `stale` while its revision is newer than its latest reply's.
 * - Otherwise it reads what that reply says: `ready` for ok, `failed` for
 *   error, `invalid` for invalid and `waiting` for waiting, which R replies for
 *   a block that runs only once asked, such as by its save button.
 */
export type Status = "unevaluated" | "stale" | "waiting" | "invalid" | "ready" | "failed";
/**
 * What keeps a block from running: the inputs that no link feeds, or else the
 * blocks upstream that read failed, invalid or waiting.
 */
export type KeptWaiting = {
    /** The data inputs that no link feeds. */
    readonly unlinked: readonly string[];
} | {
    /** The blocks upstream that read failed, invalid or waiting. */
    readonly upstream: readonly BlockId[];
};
/** A block's status, as the scheduler keeps it for whatever draws the block. */
export interface BlockStatus {
    /** What the block reads, as `Status` has it. */
    readonly status: Status;
    /** The block's current revision. */
    readonly revision: number;
    /**
     * The revision that R's latest reply for it was for, null before its first.
     */
    readonly evaluated: number | null;
    /** Whether an evaluation of it is sent and not yet answered. */
    readonly running: boolean;
    /**
     * From the latest reply, which replaces those of the reply before. A block
     * that an input or a block upstream keeps waiting has none, and so has a
     * block whose latest evaluation the transport could not send.
     */
    readonly conditions: readonly Condition[];
    /** Its standard output, from the latest reply. */
    readonly stdout: string;
    /** Its standard error, from the latest reply. */
    readonly stderr: string;
    /** The result's summary from that reply, as "<data.frame> [150 × 7]". */
    readonly summary: string | null;
    /**
     * Why the block is invalid or waiting, from that reply, as R sends it.
     * Where an input or a block upstream keeps the block waiting, the scheduler
     * writes it, naming what the block waits for.
     */
    readonly reason: string | null;
    /**
     * What keeps the block waiting, where an input or a block upstream does, as
     * { unlinked: ["data"] } or { upstream: ["u"] }. No result is in sight then,
     * so the block's evaluation with parameters is not sent. It is null for any
     * other block. That includes a block for which R replied `waiting`, which
     * runs once an evaluation with parameters asks, as its save button does.
     */
    readonly keptWaiting: KeptWaiting | null;
    /**
     * Why the transport could not send the block's latest evaluation, as "The
     * evaluation could not be sent to R: The transport is closed.". It holds
     * until R next replies for the block. R never got that evaluation, so this
     * is no condition.
     */
    readonly unsent: string | null;
}
export interface Outcome {
    readonly status: "ok" | "error" | "invalid" | "waiting";
    readonly revision: number;
    readonly summary: string | null;
    readonly reason: string | null;
    readonly conditions: readonly Condition[];
    readonly stdout: string;
    readonly stderr: string;
}
export interface Unsent {
    readonly revision: number;
    readonly message: string;
}
export declare function replyOutcome(reply: Reply, revision: number): Outcome | undefined;
export declare function unsent(revision: number, error: string): Unsent;
export declare function unevaluated(revision: number, running: boolean): BlockStatus;
export declare function failedToSend(failure: Unsent, revision: number, evaluated: number | null, running: boolean): BlockStatus;
export declare function replied(outcome: Outcome, revision: number, running: boolean): BlockStatus;
export declare function waiting(kept: KeptWaiting, revision: number, evaluated: number | null, running: boolean): BlockStatus;
export declare function waitingFor(what: KeptWaiting): string;
export declare function sameStatus(a: BlockStatus, b: BlockStatus): boolean;
export declare function blockStatuses(input: {
    readonly graph: Graph;
    readonly revisions: ReadonlyMap<BlockId, number>;
    readonly outcomes: ReadonlyMap<BlockId, Outcome>;
    readonly unsent: ReadonlyMap<BlockId, Unsent>;
    readonly inputs: ReadonlyMap<BlockId, Inputs>;
    readonly running: ReadonlySet<BlockId>;
    readonly before: ReadonlyMap<BlockId, BlockStatus>;
}): {
    statuses: Map<BlockId, BlockStatus>;
    changed: BlockId[];
};
export declare function waitingError(id: BlockId, kept: KeptWaiting): Error;
