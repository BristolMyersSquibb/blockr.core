// The scheduler. It tracks revisions, demand and statuses, and has R evaluate
// what is demanded. Both `CoreApi` and the hosts build on it.
// The guide Evaluating a block explains how it works, from a frontend's demand
// until core mounts the block's output
// (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html).

export { createScheduler } from "./scheduler.ts";
export type { Demand, Scheduler, SchedulerOptions } from "./scheduler.ts";
export { unevaluated } from "./status.ts";
export type { BlockStatus, KeptWaiting, Status } from "./status.ts";
export type { Input, Inputs } from "./recipes.ts";
export { counter } from "./revisions.ts";
