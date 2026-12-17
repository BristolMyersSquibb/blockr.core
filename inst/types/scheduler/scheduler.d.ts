import type { Client, Reply, RequestOptions } from "../protocol/index.ts";
import type { Store } from "../store/index.ts";
import type { BlockId, Board } from "../types/board.ts";
import type { Json } from "../types/json.ts";
import type { Inputs } from "./recipes.ts";
import type { BlockStatus } from "./status.ts";
/**
 * The scheduler, which tracks what the client knows about evaluation, and
 * which frontends, plugins and packages ask for evaluations, as Evaluation in
 * the client has it
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10).
 * It does three things:
 * - It keeps a revision for each block. The revision goes up whenever the
 *   block's recipe changes or something invalidates the block.
 * - It has R evaluate what is demanded, with everything upstream of it.
 *   Evaluations go by the evaluation priority each demand gives, and in
 *   topological order within one priority.
 * - It keeps each block's status from R's replies, and from the evaluations
 *   that the transport could not send.
 * There is one scheduler per board. Core creates it beside the store and hands
 * it to frontends and plugins through `CoreApi`, which gives them some of its
 * methods, and ends it as another board opens.
 * The guide Evaluating a block follows a demand through the scheduler until
 * core mounts the block's output, and explains how the scheduler decides what
 * to send
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html).
 */
export interface Scheduler {
    /**
     * Keeps the blocks evaluated, with everything upstream of them, until the
     * returned demand is released. The blocks are a set, such as what a view
     * shows, or a function of the board. The scheduler calls such a function
     * again after every change to the board. The evaluation priority is 0 unless
     * given. The owner, such as "blockr.dock", says whose demand it is. The
     * scheduler names the owner where needed, as when a function of the board
     * throws.
     */
    demand(owner: string, blocks: Iterable<BlockId> | ((board: Board) => Iterable<BlockId>), options?: {
        priority?: number;
    }): Demand;
    /**
     * A one-time evaluation. It brings the blocks and their upstream up to date
     * without keeping them so. It resolves with each block's status by id once
     * none of the blocks reads stale or unevaluated, at whatever revision each
     * has by then. A block that leaves the board meanwhile is left out. The
     * evaluation rejects once it is left with no block, or when the scheduler
     * ends as another board opens. It stops once the signal aborts.
     *
     * With parameters, it evaluates each block once, whether the block is stale
     * or not. R passes the parameters to the block's block_eval() method. Each
     * evaluation goes once R holds what the block reads, at the revision the
     * block has then. Once sent, it is never cancelled. The evaluation resolves
     * with the statuses R's replies give. It rejects where an input or a block
     * upstream keeps a block waiting, as the block's status says in
     * `keptWaiting`, since no result is in sight. A block that R says waits goes
     * to R, as for its save button.
     */
    evaluate(blocks: Iterable<BlockId>, params?: Record<string, Json>, options?: {
        priority?: number;
        signal?: AbortSignal;
    }): Promise<Record<BlockId, BlockStatus>>;
    /**
     * Gives the block and every block downstream of it a new revision. They
     * evaluate again where something demands them, and turn stale where nothing
     * does. A block that the board lacks is passed over.
     */
    invalidate(id: BlockId): void;
    /**
     * The block's status now, or undefined for a block that the board lacks. It
     * is the same object until subscribe() announces that it changed.
     */
    status(id: BlockId): BlockStatus | undefined;
    /**
     * Whether a demand keeps the block evaluated: whether the block, or a block
     * downstream of it, is among the blocks of a demand, such as those of the
     * view a frontend shows. A one-time evaluation does not count. subscribe()
     * announces the block when this changes.
     */
    demanded(id: BlockId): boolean;
    /**
     * Calls `fn` after statuses change, or whether blocks are demanded, with the
     * blocks whose status or demand changed.
     */
    subscribe(fn: (changed: readonly BlockId[]) => void): () => void;
    /**
     * Sends an output or a request to R through the client, as the client's own
     * request() does. This way the scheduler sees everything R is asked to run.
     * When the session ends before R replies, it sends an output, an output
     * class's request and a block class's request to the next session again. It
     * rejects an action, a board option's request and a plugin's with the
     * SessionEndedError, since they may have run. Once the scheduler has ended,
     * it rejects every request. A reply of `missing` goes back to the caller.
     * The caller asks again once the blocks are evaluated at their current
     * revisions. Only a fault in R makes R lack a result that reads ready at the
     * block's current revision. The scheduler then invalidates that block first.
     */
    request(request: Extract<Parameters<Client["request"]>[0], {
        kind: "request" | "output";
    }>, options?: RequestOptions): Promise<{
        /** R's reply. */
        reply: Reply;
        /** The binary body that came with the reply, or null for none. */
        body: Blob | null;
    }>;
    /**
     * The inputs of the block's recipe, in the order of its class's inputs, each
     * with the upstream block that feeds it, or none where R binds it, and the
     * inputs that no link feeds. It is undefined for a block that the board
     * lacks. A block's UI module reads its inputs and has its requests read them
     * through this.
     */
    inputs(id: BlockId): Inputs | undefined;
    /**
     * Lets the scheduler send evaluations. It holds them from its creation until
     * then. Core calls it once the frontend's render() has returned.
     */
    start(): void;
    /**
     * Hears that R answered the hello of a new session. That session holds no
     * results, so every block gets a new revision. Every block then reads stale
     * until it is evaluated again.
     */
    session(): void;
}
/** A demand that demand() returns. Only its holder replaces or releases it. */
export interface Demand {
    /**
     * Replaces the blocks it demands, and its evaluation priority where given.
     */
    set(blocks: Iterable<BlockId> | ((board: Board) => Iterable<BlockId>), options?: {
        priority?: number;
    }): void;
    /**
     * Ends the demand, after which the scheduler keeps none of its blocks
     * evaluated for it.
     */
    release(): void;
}
export interface SchedulerOptions {
    readonly store: Pick<Store, "board" | "hasBoard" | "subscribe" | "blockRegistry">;
    readonly client: Pick<Client, "request" | "forget" | "capabilities">;
    readonly evaluationQueue?: Json | undefined;
    readonly backgroundEvaluationDelay?: Json | undefined;
    readonly gateVisibility?: Json | undefined;
    readonly bound?: readonly string[];
    readonly nextRevision?: () => number;
    readonly signal?: AbortSignal;
}
export declare function createScheduler(options: SchedulerOptions): Scheduler;
