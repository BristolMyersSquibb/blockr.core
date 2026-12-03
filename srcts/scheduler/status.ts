// A block's status, as the scheduler keeps it for whatever draws the block. The
// statuses keep today's names, but `invalid` takes the place of `unset`
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10#statuses).

import type { Graph } from "../graph/index.ts";
import type {
  Condition,
  EvaluateReply,
  Reply,
} from "../protocol/index.ts";
import type { BlockId } from "../types/board.ts";
import { jsonEqual, quoted } from "../internal/index.ts";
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
export type Status =
  | "unevaluated"
  | "stale"
  | "waiting"
  | "invalid"
  | "ready"
  | "failed";

/**
 * What keeps a block from running: the inputs that no link feeds, or else the
 * blocks upstream that read failed, invalid or waiting.
 */
export type KeptWaiting =
  | {
      /** The data inputs that no link feeds. */
      readonly unlinked: readonly string[];
    }
  | {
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

// What a reply to an evaluation says about the block. An error that R raised
// before it read the request, such as a refusal by the lock, comes without a
// summary or an output.
export interface Outcome {
  readonly status: "ok" | "error" | "invalid" | "waiting";
  readonly revision: number;
  readonly summary: string | null;
  readonly reason: string | null;
  readonly conditions: readonly Condition[];
  readonly stdout: string;
  readonly stderr: string;
}

const NO_CONDITIONS: readonly Condition[] = Object.freeze([]);

// An evaluation that the transport could not send, which the scheduler keeps
// apart from R's replies: the revision that it was of, and why, as the block's
// status gives it.
export interface Unsent {
  readonly revision: number;
  readonly message: string;
}

// The outcome of an evaluation of a revision, from R's reply to it. A reply of
// `cancelled` or `missing` counts as none and gives undefined.
export function replyOutcome(reply: Reply, revision: number): Outcome | undefined {
  if (reply.status === "cancelled" || reply.status === "missing") return undefined;
  const evaluated = reply as Partial<EvaluateReply> & Pick<EvaluateReply, "status">;
  return {
    status: reply.status,
    revision,
    summary: evaluated.summary ?? null,
    reason: evaluated.reason ?? null,
    conditions: evaluated.conditions ?? NO_CONDITIONS,
    stdout: evaluated.stdout ?? "",
    stderr: evaluated.stderr ?? "",
  };
}

// The evaluation of a revision that the transport could not send, with the
// transport's error.
export function unsent(revision: number, error: string): Unsent {
  return { revision, message: `The evaluation could not be sent to R: ${error}` };
}

// What a block reads with no reply to show.
export function unevaluated(revision: number, running: boolean): BlockStatus {
  return {
    status: "unevaluated",
    revision,
    evaluated: null,
    running,
    conditions: NO_CONDITIONS,
    stdout: "",
    stderr: "",
    summary: null,
    reason: null,
    keptWaiting: null,
    unsent: null,
  };
}

// What a block reads once the transport could not send its latest
// evaluation: failed while that evaluation is of its revision now, and stale
// once the revision moves on. It has no conditions, summary or reason, since R
// never got that evaluation. Its `evaluated` names the revision of R's latest
// reply.
export function failedToSend(
  failure: Unsent,
  revision: number,
  evaluated: number | null,
  running: boolean,
): BlockStatus {
  return {
    status: failure.revision === revision ? "failed" : "stale",
    revision,
    evaluated,
    running,
    conditions: NO_CONDITIONS,
    stdout: "",
    stderr: "",
    summary: null,
    reason: null,
    keptWaiting: null,
    unsent: failure.message,
  };
}

// The status that a reply for the block's current revision gives it.
const REPLIED: Readonly<Record<Outcome["status"], Status>> = {
  ok: "ready",
  error: "failed",
  invalid: "invalid",
  waiting: "waiting",
};

// What a block reads with a reply, for its revision now. Where the reply is for
// an older revision, the block reads stale but keeps the reply's conditions and
// reason. A block that failed before it went stale then shows why.
export function replied(
  outcome: Outcome,
  revision: number,
  running: boolean,
): BlockStatus {
  return {
    status: outcome.revision !== revision ? "stale" : REPLIED[outcome.status],
    revision,
    evaluated: outcome.revision,
    running,
    conditions: outcome.conditions,
    stdout: outcome.stdout,
    stderr: outcome.stderr,
    summary: outcome.summary,
    reason: outcome.reason,
    keptWaiting: null,
    unsent: null,
  };
}

// What a block reads while an input or a block upstream keeps it from running.
// It has no summary and no conditions, and its reason names what it waits for.
export function waiting(
  kept: KeptWaiting,
  revision: number,
  evaluated: number | null,
  running: boolean,
): BlockStatus {
  return {
    status: "waiting",
    revision,
    evaluated,
    running,
    conditions: NO_CONDITIONS,
    stdout: "",
    stderr: "",
    summary: null,
    reason: waitingFor(kept),
    keptWaiting: kept,
    unsent: null,
  };
}

// The reason of a block that an input or a block upstream keeps waiting. It
// names the inputs that no link feeds, or else the blocks upstream that keep
// the block waiting.
export function waitingFor(what: KeptWaiting): string {
  if ("upstream" in what) {
    const blocks = what.upstream.length === 1 ? "block" : "blocks";
    return `This block is waiting for ${blocks} ${quoted(what.upstream)}.`;
  }
  if (what.unlinked.includes("...")) {
    return "This block is waiting for a block to be linked to it.";
  }
  const inputs = what.unlinked.length === 1 ? "input" : "inputs";
  return `This block is waiting for its ${inputs} ${quoted(what.unlinked)} to be linked.`;
}

// Whether two statuses read the same. The scheduler then keeps handing out the
// status it has, as a getter must for React's useSyncExternalStore.
export function sameStatus(a: BlockStatus, b: BlockStatus): boolean {
  return (
    a.status === b.status &&
    a.revision === b.revision &&
    a.evaluated === b.evaluated &&
    a.running === b.running &&
    a.stdout === b.stdout &&
    a.stderr === b.stderr &&
    a.summary === b.summary &&
    a.reason === b.reason &&
    jsonEqual(a.keptWaiting, b.keptWaiting) &&
    a.unsent === b.unsent &&
    a.conditions.length === b.conditions.length &&
    a.conditions.every((condition, i) => condition === b.conditions[i])
  );
}

// Every block's status, upstream first. Each comes from the block's revision,
// R's latest reply, the evaluation that the transport could not send since,
// if any, and the block's inputs, and from the statuses of the blocks it
// reads. A status that reads as before keeps its object. The blocks whose
// status changed include those that left the board.
export function blockStatuses(input: {
  readonly graph: Graph;
  readonly revisions: ReadonlyMap<BlockId, number>;
  readonly outcomes: ReadonlyMap<BlockId, Outcome>;
  // The latest evaluation of each block that the transport could not send,
  // where R has not replied for the block since.
  readonly unsent: ReadonlyMap<BlockId, Unsent>;
  readonly inputs: ReadonlyMap<BlockId, Inputs>;
  // The blocks with an evaluation sent and not yet answered.
  readonly running: ReadonlySet<BlockId>;
  readonly before: ReadonlyMap<BlockId, BlockStatus>;
}): { statuses: Map<BlockId, BlockStatus>; changed: BlockId[] } {
  const statuses = new Map<BlockId, BlockStatus>();
  const changed: BlockId[] = [];

  for (const id of input.graph.order) {
    const revision = input.revisions.get(id);
    if (revision === undefined) continue;
    const outcome = input.outcomes.get(id);
    const failure = input.unsent.get(id);
    const running = input.running.has(id);
    const kept = keptWaiting(input.inputs.get(id), statuses);
    const now =
      kept !== null
        ? waiting(kept, revision, outcome?.revision ?? null, running)
        : failure !== undefined
          ? failedToSend(failure, revision, outcome?.revision ?? null, running)
          : outcome === undefined
            ? unevaluated(revision, running)
            : replied(outcome, revision, running);
    const before = input.before.get(id);
    if (before !== undefined && sameStatus(before, now)) {
      statuses.set(id, before);
    } else {
      statuses.set(id, Object.freeze(now));
      changed.push(id);
    }
  }

  for (const id of input.before.keys()) {
    if (!statuses.has(id)) changed.push(id);
  }
  return { statuses, changed };
}

// What keeps a block from running, if anything does, from the block's inputs
// and the statuses of the blocks it reads. That is so in three cases:
// - An input has no link, and R does not bind it.
// - A variadic block has no link.
// - A block that it reads has the status failed, invalid or waiting.
// A block that R says waits is not kept waiting so, since it runs once a
// one-time evaluation asks, as a save button does.
function keptWaiting(
  inputs: Inputs | undefined,
  statuses: ReadonlyMap<BlockId, BlockStatus>,
): KeptWaiting | null {
  const unlinked = inputs?.unlinked ?? [];
  if (unlinked.length > 0) return { unlinked };
  const reads = (inputs?.recipe ?? []).flatMap((read) => read.block ?? []);
  const blocked = [...new Set(reads)].filter((up) => {
    const status = statuses.get(up)?.status;
    return status === "failed" || status === "invalid" || status === "waiting";
  });
  return blocked.length > 0 ? { upstream: blocked } : null;
}

// Why an evaluation with parameters is not sent: an input or a block upstream
// keeps the block waiting, as its status says in `keptWaiting`.
export function waitingError(id: BlockId, kept: KeptWaiting): Error {
  const why = waitingFor(kept);
  return new Error(
    `${why.replace(/^This block/, `Block "${id}"`)} Its evaluation with parameters is not sent.`,
  );
}
