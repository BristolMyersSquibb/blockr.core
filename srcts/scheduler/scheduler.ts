// The scheduler tracks what the client knows about evaluation. Frontends,
// plugins and packages ask it for evaluations, as Evaluation in the client
// has it (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10). It
// does three things:
// - It keeps a revision for each block. The revision goes up whenever the
//   block's recipe changes or something invalidates the block.
// - It has R evaluate what is demanded, with everything upstream of it.
//   Evaluations go by the evaluation priority each demand gives, and in
//   topological order within one priority.
// - It keeps each block's status from R's replies, and from the evaluations
//   that the transport could not send.
//
// There is one scheduler per board. Core creates it beside the store and hands
// it to frontends and plugins through `CoreApi`, and ends it as another
// board opens, which core opens with a scheduler of its own.
//
// What the scheduler knows sits in signals. They change only in its passes and
// in its handlers of what happens, such as a change to the board, a reply from
// R or a call of one of its methods. Everything else follows from them with
// computed(): the graph, each block's inputs and status, and what is needed.
// One effect tells the subscribers which statuses changed, and has a pass work
// out what to send. The parts that decide are plain functions in the files
// beside this one.
//
// The span of each evaluation, which the protocol's client records, starts a
// trace of its own, and links to the span that was active as the block got its
// revision, where one was, as Tracing has it
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#tracing).
// That is the span of the command whose delta changed the block's recipe, or
// the recipe of a block upstream of it, since the store announces the delta
// while the command's span is active. So a trace leads from an edit to every
// evaluation that it caused.

import { ROOT_CONTEXT } from "@opentelemetry/api";
import type { SpanContext } from "@opentelemetry/api";
import { action, batch, computed, effect, signal, untracked } from "@preact/signals-core";
import type { ReadonlySignal } from "@preact/signals-core";
import { createGraph } from "../graph/index.ts";
import { SessionEndedError } from "../protocol/index.ts";
import type {
  BlockRevision,
  Client,
  Recipe,
  Reply,
  RequestOptions,
} from "../protocol/index.ts";
import type { Delta, Store } from "../store/index.ts";
import type { BlockId, Board, RegistryId } from "../types/board.ts";
import type { Json } from "../types/json.ts";
import type { RegistryEntry } from "../types/registry.ts";
import { log } from "../log/index.ts";
import { activeSpanContext, keepContext } from "../trace/index.ts";
import { asError, asLogical, asNumber, errorMessage, idAttributes, own } from "../internal/index.ts";
import * as evaluations from "./evaluations.ts";
import type { OneTime, Settled } from "./evaluations.ts";
import { neededBlocks } from "./needs.ts";
import { evaluationPlan } from "./plan.ts";
import type { Asked, Plan, Sent } from "./plan.ts";
import { inputsByBlock } from "./recipes.ts";
import type { Inputs } from "./recipes.ts";
import { bump, counter, opening, revise } from "./revisions.ts";
import { blockStatuses, replyOutcome, unsent } from "./status.ts";
import type { BlockStatus, Outcome, Unsent } from "./status.ts";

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
  demand(
    owner: string,
    blocks: Iterable<BlockId> | ((board: Board) => Iterable<BlockId>),
    options?: { priority?: number },
  ): Demand;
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
  evaluate(
    blocks: Iterable<BlockId>,
    params?: Record<string, Json>,
    options?: { priority?: number; signal?: AbortSignal },
  ): Promise<Record<BlockId, BlockStatus>>;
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

  // Core alone calls the methods below. Frontends and plugins get only
  // those above.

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
  request(
    request: Extract<Parameters<Client["request"]>[0], { kind: "request" | "output" }>,
    options?: RequestOptions,
  ): Promise<{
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
  set(
    blocks: Iterable<BlockId> | ((board: Board) => Iterable<BlockId>),
    options?: { priority?: number },
  ): void;
  /**
   * Ends the demand, after which the scheduler keeps none of its blocks
   * evaluated for it.
   */
  release(): void;
}

export interface SchedulerOptions {
  // The store of the board, whose changes the scheduler follows.
  readonly store: Pick<Store, "board" | "hasBoard" | "subscribe" | "blockRegistry">;
  // The client of the wire protocol, which the store sends through too.
  readonly client: Pick<Client, "request" | "forget" | "capabilities">;
  // The blockr options that the scheduler reads, as R sent them. Core asks R
  // for them as soon as R has answered its hello. One that an environment
  // variable sets is a string, which the scheduler reads as the number or the
  // logical that it holds. A value that it does not take fails, so that the
  // scheduler never starts with another in its place. Where a blockr option
  // has no limit, -1 stands for it, since JSON holds no infinite number.
  //
  // The `evaluation_queue` blockr option says how many evaluations the
  // scheduler keeps waiting in R, behind the one R runs, a whole number of 0
  // or more. It is 2 unless given.
  // With 0, the scheduler sends the next evaluation only once the last reply is
  // back. With -1, it sends every evaluation at once.
  readonly evaluationQueue?: Json | undefined;
  // The `background_evaluation_delay` blockr option, a number of 0 or more,
  // or -1, which it is unless given.
  // Once R has had nothing else to run for that many seconds, the scheduler
  // evaluates the stale and unevaluated blocks that nothing demands. With -1,
  // it evaluates nothing in the background.
  readonly backgroundEvaluationDelay?: Json | undefined;
  // The `gate_visibility` blockr option, TRUE or FALSE, TRUE unless given. Set
  // to FALSE, it has the scheduler demand every block.
  readonly gateVisibility?: Json | undefined;
  // The inputs that R binds itself, for a block that `serve()` serves alone,
  // from R's reply to hello. They count as linked on the board R sent.
  readonly bound?: readonly string[];
  // Gives the next revision, from one count for the page, so that the
  // scheduler that core starts as another board opens gives a block id a
  // revision above any it had. A count of the scheduler's own unless given.
  readonly nextRevision?: () => number;
  // Ends the scheduler as it aborts, as another board opens: it sends R
  // nothing more, rejects every one-time evaluation and every request, and
  // tells its subscribers nothing more, while the replies to what it sent
  // count for nothing.
  readonly signal?: AbortSignal;
}

// The client's request() of an output or a request.
type Asking = Parameters<Scheduler["request"]>[0];

// A demand as the scheduler keeps it.
interface Demanding {
  readonly owner: string;
  readonly priority: number;
  // The blocks it demands of the board as it is.
  readonly blocks: ReadonlySignal<ReadonlySet<BlockId>>;
}

const NO_BOARD: Pick<Board, "blocks" | "links"> = { blocks: {}, links: {} };

export function createScheduler(options: SchedulerOptions): Scheduler {
  const { store, client } = options;
  const queue = setting(options.evaluationQueue, 2, "evaluation_queue", true);
  const delay = setting(options.backgroundEvaluationDelay, Infinity, "background_evaluation_delay");
  const gated = flag(options.gateVisibility, true, "gate_visibility");

  // What the scheduler knows:
  // - The board as it last saw it, the block registry the board opened with,
  //   and the inputs that R binds itself.
  // - Each block's revision, what R's latest reply for it said, and the
  //   evaluation of it that the transport could not send since, if any.
  // - The evaluations sent to R and not yet answered, and the outputs and
  //   requests.
  // - The demands and the one-time evaluations.
  // - Whether it holds evaluations back.
  const board = signal<Board | undefined>(undefined);
  const registry = signal<ReadonlyMap<RegistryId, RegistryEntry>>(new Map());
  const bound = signal<ReadonlySet<string>>(new Set(options.bound ?? []));
  const revisions = signal<ReadonlyMap<BlockId, number>>(new Map());
  const outcomes = signal<ReadonlyMap<BlockId, Outcome>>(new Map());
  const unsentEvaluations = signal<ReadonlyMap<BlockId, Unsent>>(new Map());
  const sent = signal<ReadonlyMap<number, Sent>>(new Map());
  const asked = signal<ReadonlyMap<number, Asked>>(new Map());
  const demands = signal<ReadonlyMap<number, Demanding>>(new Map());
  const oneTimes = signal<ReadonlyMap<number, OneTime>>(new Map());
  const holding = signal(true);

  // What follows from what the scheduler knows.
  const graph = computed(() => createGraph(board.value ?? NO_BOARD));
  const inputs = computed(() =>
    inputsByBlock(board.value ?? NO_BOARD, graph.value, registry.value, bound.value),
  );
  // A status that reads as before keeps its object, so each computation
  // starts from the last.
  let last: ReadonlyMap<BlockId, BlockStatus> = new Map();
  const statuses = computed(() => {
    last = blockStatuses({
      graph: graph.value,
      revisions: revisions.value,
      outcomes: outcomes.value,
      unsent: unsentEvaluations.value,
      inputs: inputs.value,
      running: running(sent.value),
      before: last,
    }).statuses;
    return last;
  });
  // The blocks needed, each at its evaluation priority: what the demands and
  // the one-time evaluations need, with everything upstream. Only a pass
  // reads it, so a demand's function of the board runs once a pass needs it,
  // and once for each board.
  const needs = computed(() =>
    neededBlocks(graph.value, [
      ...[...demands.value.values()].map((demand) => ({
        blocks: demand.blocks.value,
        priority: demand.priority,
      })),
      ...evaluations.neededBy(oneTimes.value, graph.value),
    ]),
  );

  // The blocks that the demands keep evaluated, with everything upstream of
  // them. A pass reads it, beside `needs`, so that a demand's function of the
  // board still runs once for each board.
  const demandedBlocks = computed(
    () =>
      new Set(
        neededBlocks(
          graph.value,
          [...demands.value.values()].map((demand) => ({ blocks: demand.blocks.value, priority: demand.priority })),
        ).keys(),
      ),
  );

  // All that the scheduler knows, as one value that changes whenever any part
  // of it does.
  const state = computed(() => [
    board.value,
    registry.value,
    bound.value,
    revisions.value,
    outcomes.value,
    unsentEvaluations.value,
    sent.value,
    asked.value,
    demands.value,
    oneTimes.value,
    holding.value,
  ]);

  // What the scheduler holds beside what it knows: what stops each evaluation
  // sent, what settles the promise of each one-time evaluation, and the
  // context of the span that was active as each block got its revision, to
  // which the span of the block's evaluation links.
  const controllers = new Map<number, AbortController>();
  const settles = new Map<number, (result: Settled) => void>();
  const subscribers = new Set<(changed: readonly BlockId[]) => void>();
  const causes = new Map<BlockId, SpanContext>();

  // One count gives ids to demands, one-time evaluations, and what the
  // scheduler sends. So the ids of what it sends go up in the order it sends
  // them.
  let ids = 0;
  const count = options.nextRevision ?? counter();
  // What stopped the scheduler, such as running out of revisions, or its end
  // as another board opens.
  let stopped: unknown;
  const ended = (): boolean => options.signal?.aborted === true;
  const endedError = (): Error => new Error("Another board opened.");
  // Since when R has had nothing else to run than evaluations below 0, as the
  // last pass found.
  let idleSince: number | undefined;
  // All that the scheduler knew as the last pass ended.
  let planned: unknown;
  // The blocks that the demands kept evaluated as the last pass ended, which
  // demanded() gives.
  let demanded: ReadonlySet<BlockId> = new Set();
  let passTimer: ReturnType<typeof setTimeout> | undefined;
  let wakeTimer: ReturnType<typeof setTimeout> | undefined;

  function revision(): number {
    try {
      return count();
    } catch (error) {
      stopped = error;
      throw error;
    }
  }

  // Gives the blocks their revisions, and keeps for each block that gets a new
  // one the context of the span that is active now, or none, where none is.
  function setRevisions(next: ReadonlyMap<BlockId, number>): void {
    const before = revisions.peek();
    revisions.value = next;
    const cause = activeSpanContext();
    for (const [id, at] of next) {
      if (before.get(id) === at) continue;
      if (cause === undefined) causes.delete(id);
      else causes.set(id, cause);
    }
    for (const id of [...causes.keys()]) {
      if (!next.has(id)) causes.delete(id);
    }
  }

  // Following the board

  // The board that the store opens holds no result in R, since R's session
  // starts afresh with the `hello` with which core starts for that board. So
  // every block of it reads unevaluated, with a revision above any its id had
  // on the page.
  const opened = action((next: Board) => {
    registry.value = store.blockRegistry();
    board.value = next;
    setRevisions(opening(graph.value, revision));
  });

  // A change to the board moves the revisions of the blocks whose recipe it
  // changed. The blocks that left the board go, as R forgets them.
  const applied = action((delta: Delta, next: Board) => {
    const before = { board: board.value ?? next, inputs: inputs.value };
    board.value = next;
    const revised = revise(
      revisions.value,
      before,
      { board: next, inputs: inputs.value, graph: graph.value },
      new Set(delta.blocks?.rm ?? []),
      revision,
    );
    setRevisions(revised.revisions);
    if (revised.gone.length === 0) return;

    const gone = new Set(revised.gone);
    outcomes.value = new Map([...outcomes.value].filter(([id]) => !gone.has(id)));
    unsentEvaluations.value = new Map([...unsentEvaluations.value].filter(([id]) => !gone.has(id)));
    update(evaluations.left(oneTimes.value, gone));
    client.forget(revised.gone);
  });

  // Invalidates each block that R says it lacks while the block reads ready at
  // that revision. Only a fault in R causes that. The block is then evaluated
  // again where something needs it.
  const lacking = action((missing: readonly BlockRevision[]) => {
    const lost = new Set<BlockId>();
    for (const { block, revision: at } of missing) {
      if (revisions.value.get(block) === at && statuses.value.get(block)?.status === "ready") {
        lost.add(block);
      }
    }
    if (lost.size > 0) setRevisions(bump(graph.value, revisions.value, lost, revision));
  });

  // One-time evaluations

  // Takes the one-time evaluations after a change, and settles the promises of
  // those that it settled.
  function update(next: evaluations.Next): void {
    oneTimes.value = next.oneTimes;
    for (const [id, result] of next.settled) {
      const settle = settles.get(id);
      settles.delete(id);
      settle?.(result);
    }
  }

  // Settles one one-time evaluation, such as one whose signal aborted.
  // Stopping one with parameters drops the evaluations of its blocks that are
  // not sent yet. R runs those already sent, since the scheduler never cancels
  // one with parameters.
  const end = action((id: number, result: Settled) => {
    if (!oneTimes.value.has(id)) return;
    const rest = new Map(oneTimes.value);
    rest.delete(id);
    update({ oneTimes: rest, settled: [[id, result]] });
  });

  // Sending

  function blockRecipe(id: BlockId): Recipe | undefined {
    const block = board.value === undefined ? undefined : own(board.value.blocks, id);
    const recipe = inputs.value.get(id)?.recipe;
    if (block === undefined || recipe === undefined) return undefined;
    return {
      registry_id: block.registry_id,
      state: { ...block.state },
      inputs: recipe.map((input) =>
        input.block === undefined
          ? { input: input.input }
          : { input: input.input, block: input.block, revision: revisions.value.get(input.block) ?? 0 },
      ),
    };
  }

  function send(item: Plan["send"][number]): void {
    const recipe = blockRecipe(item.block);
    const at = revisions.value.get(item.block);
    const block = board.value === undefined ? undefined : own(board.value.blocks, item.block);
    if (recipe === undefined || at === undefined || block === undefined) return;

    // The one-time evaluation with parameters that the block is evaluated for,
    // if any.
    let oneTime: { id: number; priority: number; params: Record<string, Json> } | undefined;
    if (item.oneTime !== undefined) {
      const found = oneTimes.value.get(item.oneTime);
      if (found === undefined || !("params" in found)) return;
      oneTime = { id: item.oneTime, priority: found.priority, params: found.params };
    }

    const id = ++ids;
    sent.value = new Map(sent.value).set(id, {
      id,
      at: Date.now(),
      block: item.block,
      revision: at,
      oneTime: oneTime === undefined ? undefined : { id: oneTime.id, priority: oneTime.priority },
      background: item.background === true,
      cancelled: false,
    });
    if (oneTime !== undefined) {
      oneTimes.value = evaluations.sent(oneTimes.value, oneTime.id, item.block, { id, recipe });
    }

    const controller = new AbortController();
    controllers.set(id, controller);
    const cause = causes.get(item.block);
    client
      .request(
        {
          kind: "evaluate",
          block: item.block,
          revision: at,
          locked: block.locked,
          recipe,
          ...(oneTime === undefined ? {} : { params: oneTime.params }),
        },
        {
          signal: controller.signal,
          span: { parent: ROOT_CONTEXT, ...(cause === undefined ? {} : { links: [{ context: cause }] }) },
        },
      )
      .then(
        ({ reply }) => {
          answered(id, reply);
        },
        (error: unknown) => {
          unanswered(id, error);
        },
      );
  }

  function cancel(id: number): void {
    const evaluation = sent.value.get(id);
    if (evaluation === undefined) return;
    sent.value = new Map(sent.value).set(id, { ...evaluation, cancelled: true });
    controllers.get(id)?.abort();
  }

  // The evaluation of the id, now that R answered it or it got no answer. It
  // leaves what is sent.
  function done(id: number): Sent | undefined {
    const evaluation = sent.value.get(id);
    if (evaluation === undefined) return undefined;
    const rest = new Map(sent.value);
    rest.delete(id);
    sent.value = rest;
    controllers.delete(id);
    return evaluation;
  }

  // A reply's outcome becomes the block's where it is for the block's current
  // revision, and no input or block upstream keeps the block waiting, as the
  // block's status says in `keptWaiting`. A block that R said waits takes it,
  // as from its save button. It replaces the evaluation that the transport
  // could not send, if any. A reply of `cancelled` or `missing` has no outcome.
  // A reply to an evaluation for a one-time evaluation with parameters goes to
  // that one-time evaluation too.
  const answered = action((id: number, reply: Reply) => {
    const evaluation = done(id);
    if (evaluation === undefined || ended()) return;
    if (reply.status === "missing") lacking(reply.missing);

    const outcome = replyOutcome(reply, evaluation.revision);
    if (
      outcome !== undefined &&
      evaluation.revision === revisions.value.get(evaluation.block) &&
      statuses.value.get(evaluation.block)?.keptWaiting === null
    ) {
      outcomes.value = new Map(outcomes.value).set(evaluation.block, outcome);
      if (unsentEvaluations.value.has(evaluation.block)) {
        const rest = new Map(unsentEvaluations.value);
        rest.delete(evaluation.block);
        unsentEvaluations.value = rest;
      }
    }
    if (evaluation.oneTime !== undefined) {
      update(
        evaluations.answered(
          oneTimes.value,
          evaluation.oneTime.id,
          evaluation.block,
          reply,
          outcome,
          evaluation.revision,
        ),
      );
    }
  });

  // An evaluation that got no answer, since the transport could not send it or
  // the session ended first. The one-time evaluation with parameters that it
  // was for rejects with why. Otherwise, where the transport could not send
  // it, the block fails with why, rather than being sent again and again. The
  // scheduler keeps why beside R's latest reply, until R's next reply for the
  // block drops it.
  const unanswered = action((id: number, error: unknown) => {
    const evaluation = done(id);
    if (evaluation === undefined || ended()) return;
    if (evaluation.oneTime !== undefined) {
      end(evaluation.oneTime.id, { error });
    } else if (
      !(error instanceof SessionEndedError) &&
      revisions.value.get(evaluation.block) === evaluation.revision
    ) {
      unsentEvaluations.value = new Map(unsentEvaluations.value).set(
        evaluation.block,
        unsent(evaluation.revision, errorMessage(error)),
      );
    }
  });

  // Tells each subscriber which blocks changed, logging what one throws.
  function tell(changed: readonly BlockId[]): void {
    for (const fn of [...subscribers]) {
      try {
        fn(changed);
      } catch (error) {
        log.error(asError(error));
      }
    }
  }

  // The pass

  // A pass works out what to send once the task in which something changed
  // has ended. By then every subscriber of the store has heard of the change.
  // A frontend that changes its demand from its own subscription is then
  // heard first.
  function schedule(): void {
    passTimer ??= setTimeout(pass, 0);
  }

  function wake(at: number | undefined): void {
    if (wakeTimer !== undefined) clearTimeout(wakeTimer);
    wakeTimer = undefined;
    if (at === undefined) return;
    wakeTimer = setTimeout(
      () => {
        wakeTimer = undefined;
        pass();
      },
      Math.max(0, at - Date.now()),
    );
  }

  function pass(): void {
    passTimer = undefined;
    let flips: BlockId[] = [];
    batch(() => {
      if (stopped === undefined && board.value !== undefined) {
        const plan = evaluationPlan({
          graph: graph.value,
          revisions: revisions.value,
          statuses: statuses.value,
          needs: needs.value,
          sent: sent.value.values(),
          asked: asked.value.values(),
          pending: evaluations.pendingEvaluations(oneTimes.value),
          queue,
          interrupt: client.capabilities().has("interrupt"),
          holding: holding.value,
          now: Date.now(),
          idleSince,
          delay,
        });
        idleSince = plan.idleSince;
        for (const id of plan.cancel) cancel(id);
        for (const { oneTime, error } of plan.reject) end(oneTime, { error });
        for (const item of plan.send) send(item);
        wake(plan.wakeAt);
      }
      // The blocks that a demand came to need or stopped needing, which the
      // subscribers hear of once the pass is done.
      const now = board.value === undefined ? new Set<BlockId>() : demandedBlocks.value;
      flips = flipped(demanded, now);
      demanded = now;
      // What the pass did itself needs no pass of its own.
      planned = state.value;
    });
    if (flips.length > 0) {
      untracked(() => {
        tell(flips);
      });
    }
  }

  function resendable(request: Asking): boolean {
    if (request.kind === "output" || request.output !== undefined) return true;
    if (request.registry_id === undefined) return false;
    const entry = store.blockRegistry().get(request.registry_id);
    return entry === undefined || own(entry.requests, request.name)?.action !== true;
  }

  // Demands

  // Keeps a demand under its id. Its blocks are a set, or what its function
  // returns for the board as it is. The function runs again only for a board
  // it has not run for. One that throws demands nothing until it returns.
  function demanding(
    id: number,
    owner: string,
    blocks: Iterable<BlockId> | ((board: Board) => Iterable<BlockId>),
    priority: number,
  ): void {
    let demanded: ReadonlySignal<ReadonlySet<BlockId>>;
    if (typeof blocks === "function") {
      demanded = computed(() => {
        const of = board.value;
        if (of === undefined) return new Set<BlockId>();
        return untracked(() => {
          try {
            return new Set(blocks(of));
          } catch (error) {
            log.error(
              new Error(
                `The demand of ${owner} threw, so it demands nothing until it returns: ${errorMessage(error)}`,
                { cause: error },
              ),
            );
            return new Set<BlockId>();
          }
        });
      });
    } else {
      demanded = signal<ReadonlySet<BlockId>>(new Set(blocks));
    }
    demands.value = new Map(demands.value).set(id, { owner, priority, blocks: demanded });
  }

  // Start

  if (!gated) {
    demanding(++ids, "blockr.core", (all) => Object.keys(all.blocks), 0);
  }

  if (store.hasBoard()) opened(store.board());

  // The statuses that the subscribers last heard of.
  let heard: ReadonlyMap<BlockId, BlockStatus> = new Map();

  // Whenever what the scheduler knows changes, the one-time evaluations
  // without parameters whose blocks are current settle, and the subscribers
  // hear which statuses changed. A pass is due, unless what the scheduler
  // knows is what the last pass left.
  const dispose = effect(() => {
    const now = statuses.value;
    const settled = evaluations.settle(oneTimes.value, now);
    if (settled.settled.length > 0) {
      untracked(() => {
        update(settled);
      });
    }

    const changed = changedSince(heard, now);
    heard = now;
    if (changed.length > 0) {
      untracked(() => {
        tell(changed);
      });
    }

    if (state.value !== planned) schedule();
  });

  const offStore = store.subscribe((change, next) => {
    if ("opened" in change || board.peek() === undefined) opened(next);
    else applied(change.delta, next);
  });

  // The end, as another board opens: the scheduler stops following the board
  // and planning, tells its subscribers nothing more, and rejects every
  // one-time evaluation.
  function stop(): void {
    stopped = endedError();
    if (passTimer !== undefined) clearTimeout(passTimer);
    passTimer = undefined;
    wake(undefined);
    dispose();
    offStore();
    subscribers.clear();
    const error = endedError();
    update({ oneTimes: new Map(), settled: [...oneTimes.peek().keys()].map((id) => [id, { error }]) });
  }
  if (ended()) stop();
  else options.signal?.addEventListener("abort", stop, { once: true });

  return {
    demand: action((owner, blocks, { priority } = {}) => {
      const id = ++ids;
      demanding(id, owner, blocks, checked(priority));
      return {
        set: action((next, { priority: given } = {}) => {
          const demand = demands.value.get(id);
          if (demand === undefined) {
            throw new Error(`The demand of ${owner} was released, so it can no longer be set.`);
          }
          demanding(id, owner, next, given === undefined ? demand.priority : checked(given));
        }),
        release: action(() => {
          if (!demands.value.has(id)) return;
          const rest = new Map(demands.value);
          rest.delete(id);
          demands.value = rest;
        }),
      };
    }),

    evaluate: action((blocks, params, { priority, signal: abort } = {}) => {
      if (ended()) return Promise.reject(endedError());
      const at = priority ?? 0;
      const invalid = priorityError(at);
      if (invalid !== undefined) return Promise.reject(invalid);
      if (abort?.aborted === true) return Promise.reject(asError(abort.reason));

      return new Promise<Record<BlockId, BlockStatus>>((resolve, reject) => {
        const id = ++ids;
        const onAbort = () => {
          end(id, { error: abort?.reason });
        };
        abort?.addEventListener("abort", onAbort, { once: true });
        settles.set(id, (result) => {
          abort?.removeEventListener("abort", onAbort);
          if ("error" in result) reject(asError(result.error));
          else resolve(result.statuses);
        });

        const oneTime = evaluations.createOneTime([...new Set(blocks)], params, at, statuses.value);
        if (oneTime instanceof Error) {
          update({ oneTimes: oneTimes.value, settled: [[id, { error: oneTime }]] });
        } else {
          oneTimes.value = new Map(oneTimes.value).set(id, oneTime);
        }
      });
    }),

    invalidate: action((id) => {
      if (!revisions.value.has(id)) return;
      setRevisions(bump(graph.value, revisions.value, new Set([id]), revision));
    }),

    status: (id) => statuses.peek().get(id),

    demanded: (id) => demanded.has(id),

    subscribe(fn) {
      const wrapped = (changed: readonly BlockId[]) => {
        fn(changed);
      };
      subscribers.add(wrapped);
      return () => {
        subscribers.delete(wrapped);
      };
    },

    async request(request, requestOptions = {}) {
      // The request's span goes under the span that was active as the caller
      // called, in every session that the request goes to. The span of an
      // output names the registry id of its block's class too.
      const inCaller = keepContext();
      const block = request.kind === "output" ? own(board.peek()?.blocks ?? {}, request.block) : undefined;
      const span = {
        ...requestOptions.span,
        attributes: {
          ...(block === undefined ? {} : idAttributes("blockr.block.registry_id", block.registry_id)),
          ...requestOptions.span?.attributes,
        },
      };
      for (;;) {
        if (ended()) throw endedError();
        const id = ++ids;
        asked.value = new Map(asked.peek()).set(id, { id, at: Date.now() });
        try {
          const result = await inCaller(() => client.request(request, { ...requestOptions, span }));
          if (result.reply.status === "missing") lacking(result.reply.missing);
          return result;
        } catch (error) {
          if (error instanceof SessionEndedError && resendable(request) && !ended()) continue;
          throw error;
        } finally {
          const rest = new Map(asked.peek());
          rest.delete(id);
          asked.value = rest;
        }
      }
    },

    inputs: (id) => inputs.peek().get(id),

    start: action(() => {
      holding.value = false;
    }),

    session: action(() => {
      setRevisions(bump(graph.value, revisions.value, new Set(revisions.value.keys()), revision));
    }),
  };
}

// The blocks that R is evaluating: those of the evaluations sent and not yet
// answered.
function running(sent: ReadonlyMap<number, Sent>): Set<BlockId> {
  return new Set([...sent.values()].map((evaluation) => evaluation.block));
}

// The blocks in one of the two sets and not in the other.
function flipped(before: ReadonlySet<BlockId>, now: ReadonlySet<BlockId>): BlockId[] {
  return [...[...now].filter((id) => !before.has(id)), ...[...before].filter((id) => !now.has(id))];
}

// The blocks whose status is another object than before, in the order of the
// statuses now, and then those that left.
function changedSince(
  before: ReadonlyMap<BlockId, BlockStatus>,
  now: ReadonlyMap<BlockId, BlockStatus>,
): BlockId[] {
  const changed: BlockId[] = [];
  for (const [id, status] of now) {
    if (before.get(id) !== status) changed.push(id);
  }
  for (const id of before.keys()) {
    if (!now.has(id)) changed.push(id);
  }
  return changed;
}

// A blockr option's number, or its fallback where it is not given. A string,
// as an environment variable gives, reads as the number that it holds, so
// that "3" is 3. The value -1 stands for no limit, which the scheduler holds
// as Infinity. Any other value that is no number of 0 or more fails, and so
// does one that is no whole number where the blockr option counts.
function setting(value: Json | undefined, fallback: number, name: string, counts = false): number {
  if (value === undefined) return fallback;
  const number = typeof value === "string" ? asNumber(value) : value;
  if (number === -1) return Infinity;
  if (typeof number === "number" && Number.isFinite(number) && number >= 0 && (!counts || Number.isInteger(number))) {
    return number;
  }
  throw new RangeError(
    `The blockr option ${name} is ${shown(value)}, where it takes ${counts ? "a whole number" : "a number"} of 0 or more, or -1.`,
  );
}

// A blockr option that is TRUE or FALSE, or its fallback where it is not
// given. A string, as an environment variable gives, reads as R's
// as.logical() reads it, so that "FALSE" is false, and any other value fails.
function flag(value: Json | undefined, fallback: boolean, name: string): boolean {
  if (value === undefined) return fallback;
  const logical = typeof value === "string" ? asLogical(value) : value;
  if (typeof logical === "boolean") return logical;
  throw new TypeError(`The blockr option ${name} is ${shown(value)}, where it takes TRUE or FALSE.`);
}

// A blockr option's value as a message shows it: a number as JavaScript writes
// it, so that NaN shows, and any other value as JSON, so that a string shows
// in quotes.
function shown(value: Json): string {
  return typeof value === "number" ? String(value) : JSON.stringify(value);
}

function checked(priority: number | undefined): number {
  const at = priority ?? 0;
  const invalid = priorityError(at);
  if (invalid !== undefined) throw invalid;
  return at;
}

function priorityError(priority: number): TypeError | undefined {
  return typeof priority !== "number" || Number.isNaN(priority)
    ? new TypeError(`An evaluation priority is a number, not ${String(priority)}.`)
    : undefined;
}
