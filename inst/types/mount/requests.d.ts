import type { Condition, ReplyStatus } from "../protocol/index.ts";
import type { BlockStatus, Scheduler } from "../scheduler/index.ts";
import type { Store } from "../store/index.ts";
import type { BlockId } from "../types/board.ts";
import type { HostRequestOpts } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import type { RegistryEntry } from "../types/registry.ts";
import type { Replied } from "../internal/index.ts";
import type { Answers } from "./answers.ts";
/**
 * Why a request rejects. Where R replied, the error holds the status and the
 * conditions of R's reply. Where the request did not go to R, it holds what
 * kept the request from R, in `notReady` and `unlinked`.
 */
export declare class RequestError extends Error {
    /** The status of R's reply, or null where the request did not go to R. */
    readonly status: Exclude<ReplyStatus, "ok"> | null;
    /** The conditions of R's reply, none where the request did not go to R. */
    readonly conditions: readonly Condition[];
    /**
     * Each block that the request reads and that is not ready, with its status,
     * whatever the type of the request.
     * The request of an output reads the block of the output, which is not
     * ready where no result of it is in sight.
     */
    readonly notReady: readonly {
        /** The block's id. */
        readonly block: BlockId;
        /** The block's status. */
        readonly status: BlockStatus;
        /**
         * The input that the block feeds, for a block class's request, which reads
         * by input.
         */
        readonly input?: string;
    }[];
    /**
     * Each input that the request reads and that no link feeds.
     * Only a block class's request reads inputs, so only it fills `unlinked`.
     */
    readonly unlinked: readonly string[];
    constructor(message: string, fields?: {
        status?: Exclude<ReplyStatus, "ok">;
        conditions?: readonly Condition[];
        notReady?: readonly {
            readonly block: BlockId;
            readonly status: BlockStatus;
            readonly input?: string;
        }[];
        unlinked?: readonly string[];
    });
}
export interface RequestDeps {
    readonly store: Pick<Store, "board">;
    readonly scheduler: Pick<Scheduler, "evaluate" | "inputs">;
    readonly answers: Answers;
    readonly replied: Replied;
    readonly bound: () => boolean;
    readonly unboundError: () => Error;
}
export declare function blockRequest(deps: RequestDeps, block: BlockId, entry: RegistryEntry, name: string, given: Readonly<Record<string, Json | undefined>>, opts: HostRequestOpts): Promise<Json | Blob>;
