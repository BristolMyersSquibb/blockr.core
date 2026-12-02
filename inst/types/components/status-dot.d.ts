import type { ReactElement } from "react";
import type { BlockStatus, Scheduler, Status } from "../scheduler/index.ts";
import type { BlockId } from "../types/board.ts";
import type { CoreApi, Notification } from "../types/core-api.ts";
/** What StatusDot takes. */
export interface StatusDotProps {
    /**
     * What the dot reads of CoreApi: the status of the block, and the
     * notifications about it.
     */
    readonly core: {
        /** The scheduler, which holds the block's status. */
        readonly scheduler: Pick<Scheduler, "status" | "subscribe">;
        /** The notifications, of which the dot reads those about the block. */
        readonly notifications: Pick<CoreApi["notifications"], "get" | "subscribe">;
    };
    /** The block whose status the dot shows. */
    readonly block: BlockId;
    /** Classes of the plugin's, such as those that place the dot. */
    readonly className?: string;
}
/**
 * The status dot of a block, which core offers every plugin that draws a block,
 * so that each draws a block's status alike, as core's basic frontend, the
 * dock's cards and the DAG's nodes do
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#the-block-icon-and-the-status-dot).
 * The plugin places the dot, as the dock's card puts it on the lower right
 * corner of the block icon.
 * - The dot reads the block's status from the scheduler, except that it reads
 *   failed while an error about the block's output concerns the block: R's,
 *   of the request output, or core's, of the code output_unanswered.
 *   So the dot of a block whose output R could not make reads failed, though
 *   the block's status is ready.
 * - A stale block is the exception, since its errors were raised for inputs
 *   that it no longer has.
 * - The dot is 8px across, filled, or a ring of 1.5px for a block that is
 *   waiting or unevaluated. So the two grey dots differ by shape, as the two
 *   amber ones do.
 * - It draws in the theme variable that core maps the status onto, as ready
 *   onto success. The statuses have no colours of their own, so an app's
 *   theme restyles the dot through those variables.
 * - An edge of 2px in the colour of a card sets the dot off from what it sits
 *   on, such as the block icon.
 * - A tooltip of blockr.ui says what the status means, and a screen reader
 *   reads the same as the dot's name.
 *   The dot takes the focus, as blockr.ui's Tooltip asks of the element that it
 *   names, so that the user reaches the tooltip with the keyboard too.
 * - The dot shows no evaluation that is running.
 * - While the scheduler holds no status of the block, the dot draws nothing.
 */
export declare function StatusDot({ core, block, className }: StatusDotProps): ReactElement | null;
export declare function statusDot(status: BlockStatus | undefined, notifications: readonly Notification[]): Dot | null;
export interface Dot {
    readonly status: Status;
    readonly ring: boolean;
    readonly tone: string;
    readonly tooltip: string;
}
