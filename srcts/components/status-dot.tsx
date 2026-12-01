// The status dot of a block that core offers a plugin.

import type { ReactElement } from "react";
import { Focusable, Tooltip, TooltipTrigger } from "@blockr/ui";
import { useNotified, useStatus } from "../react/index.ts";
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
 * The plugin places the dot, as the dock's card puts it on the upper right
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
export function StatusDot({ core, block, className = "" }: StatusDotProps): ReactElement | null {
  const status = useStatus(core, block);
  const notified = useNotified(core, { block });
  const dot = statusDot(status, notified);
  if (dot === null) return null;
  return (
    <TooltipTrigger>
      <Focusable>
        <span
          role="img"
          aria-label={dot.tooltip}
          data-status={dot.status}
          data-ring={dot.ring ? "" : undefined}
          className={`${DOT} ${dot.ring ? RING : FILLED} ${dot.tone} ${className}`}
        />
      </Focusable>
      <Tooltip>{dot.tooltip}</Tooltip>
    </TooltipTrigger>
  );
}

// The dot of a block, from its status and the notifications about it, or no
// dot while the scheduler holds no status of the block.
export function statusDot(status: BlockStatus | undefined, notifications: readonly Notification[]): Dot | null {
  if (status === undefined) return null;
  const reads = status.status !== "stale" && notifications.some(isOutputError) ? "failed" : status.status;
  return { status: reads, ...DOTS[reads] };
}

export interface Dot {
  // The status that the dot reads.
  readonly status: Status;
  // Whether the dot is a ring, rather than filled.
  readonly ring: boolean;
  // The class that gives the dot the colour of the theme variable that core
  // maps the status onto.
  readonly tone: string;
  readonly tooltip: string;
}

const DOTS: Readonly<Record<Status, Omit<Dot, "status">>> = {
  stale: { ring: false, tone: "bc:text-muted-foreground", tooltip: "Inputs changed since this block last ran" },
  waiting: { ring: true, tone: "bc:text-warning", tooltip: "Waiting for a data input" },
  invalid: { ring: false, tone: "bc:text-warning", tooltip: "Set this block's inputs" },
  failed: { ring: false, tone: "bc:text-destructive", tooltip: "Evaluation failed" },
  ready: { ring: false, tone: "bc:text-success", tooltip: "Up to date" },
  unevaluated: { ring: true, tone: "bc:text-muted-foreground", tooltip: "Not evaluated yet" },
};

// Whether the notification is an error about the block's output: R's, of the
// request output, or core's, of the code output_unanswered.
function isOutputError({ severity, source }: Notification): boolean {
  if (severity !== "error") return false;
  if (source.kind === "r") return source.request.type === "output";
  return source.kind === "core" && source.code === "output_unanswered";
}

// What every dot takes: 8px across, round, with an edge of 2px in the colour of
// a card, and the outline that shows while the focus is on the dot from the
// keyboard.
const DOT =
  "bc:inline-block bc:size-[8px] bc:shrink-0 bc:rounded-full bc:ring-2 bc:ring-card bc:outline-none bc:focus-visible:outline-2 bc:focus-visible:outline-offset-2 bc:focus-visible:outline-ring";

// A filled dot, in the status's colour.
const FILLED = "bc:bg-current";

// A ring of 1.5px in the status's colour, inside the dot, on the colour of a
// card.
const RING = "bc:bg-card bc:inset-ring-[1.5px] bc:inset-ring-current";
