// Mounting a block's output, on the sample board of the wire protocol's
// fixtures, with the store, the command registry and the scheduler that core
// creates, and R played over the protocol's own client. The head block b reads
// the dataset a, and both draw table outputs, which core's plain table renders
// with the board option n_rows.

import { afterEach, beforeEach, describe, expect, test, vi } from "vitest";
import { createCommands } from "../commands/index.ts";
import type { Condition, HelloReply, OutputInfo, OutputRequest, Request } from "../protocol/index.ts";
import { counter, createScheduler } from "../scheduler/index.ts";
import type { Scheduler } from "../scheduler/index.ts";
import { createStore } from "../store/index.ts";
import type { Option, Store } from "../store/index.ts";
import { playR } from "../testing/r.ts";
import type { PlayedR } from "../testing/r.ts";
import { logged } from "../testing/logged.ts";
import { handedOn } from "../testing/notifications.ts";
import { coreOptions, hello, noCore, noUi } from "../testing/store.ts";
import type { BlockId, OptionId } from "../types/board.ts";
import type { Notification, Raised, SourceModule } from "../types/core-api.ts";
import type { OutputHost, OutputModule } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import type { OutputRenderer } from "../types/outputs.ts";
import type { RegistryEntry } from "../types/registry.ts";
import { idText, interned, nestedValue } from "../internal/index.ts";
import type { Notify, Raise, Replied } from "../internal/index.ts";
import { createLoader, createMounts, ModuleError, RequestError } from "./index.ts";
import type { Measure, Mounts, OnScreenOf, OutputEvent } from "./index.ts";

const TABLE: OutputRenderer = { package: "blockr.core", id: "table_output", module: "blockr.core/basic-table.js?v=b7e2a915" };
const PREVIEW: OutputRenderer = {
  package: "mypkg",
  id: "labelled_table",
  module: "mypkg/labelled-table.js?v=1",
  css: "mypkg/labelled-table.css?v=2",
};
const TEXT: OutputRenderer = { package: "blockr.core", id: "text_output", module: "blockr.core/basic-text.js?v=3c8f61d0" };
// The id of core's plain table renderer, as core's table holds it.
const TABLE_ID = interned("blockr.core", "table_output");

// Core's board option n_rows, and those of a package blockr.test that the
// tests define, as core's table holds their ids.
const N_ROWS = interned("blockr.core", "n_rows");
const ZOOM = interned("blockr.test", "zoom");
const NOWHERE = interned("blockr.test", "nowhere");
const BROKEN = interned("blockr.test", "broken");
const ONCE = interned("blockr.test", "once");

const INFO: OutputInfo = {
  width: 640,
  height: 400,
  pixel_ratio: 2,
  bg: "#ffffff",
  fg: "#212529",
  accent: "#0d6efd",
  font: "Inter",
};

// The reply to hello, with a board that holds no board option, so that the
// mounts bring theirs.
const bare: HelloReply = { ...hello, board: { ...hello.board, board: { ...hello.board.board, options: {} } } };

// The board options given, each as a record of its package and its id, as
// JSON holds it.
function records(ids: readonly OptionId[]): { package: string; id: string }[] {
  return ids.map((id) => ({ package: id.package, id: id.id }));
}

// The reply bare, whose block classes' entries name the board options given
// for their outputs, as R names those that the output family of a class
// holds.
function outputsRead(ids: readonly OptionId[]): HelloReply {
  return {
    ...bare,
    block_registry: bare.block_registry.map((entry) => ({ ...entry, output_options: records(ids) })),
  };
}

// The reply bare, whose block classes' entries name the fields of the info
// given for their outputs, or none, as from an older R, given undefined.
function infoRead(fields: readonly string[] | undefined): HelloReply {
  return {
    ...bare,
    block_registry: bare.block_registry.map((entry) => {
      const rest = { ...entry };
      delete rest.output_info;
      return fields === undefined ? rest : { ...rest, output_info: fields };
    }),
  };
}

// How what core says names the class of the block given on the store's board,
// as "head_block of blockr.core".
function className(store: Store, block: BlockId): string {
  const id = store.board().blocks[block]?.registry_id;
  if (id === undefined) throw new Error(`The board holds no block "${block}".`);
  return idText(id);
}

// A board option of blockr.test that a renderer of table outputs may name
// besides n_rows.
const zoom: Option = { id: ZOOM, label: "Zoom", category: "View options", schema: { type: "number" }, default: 1, ui: noUi };

// A renderer that keeps each host it is mounted with, and each output that
// its host held as it announced one.
function renderer() {
  const mounts: { host: OutputHost; el: HTMLElement; signal: AbortSignal; seen: Json[] }[] = [];
  let cleanups = 0;
  const mod: OutputModule = {
    render({ el, host, signal }) {
      const mount = { host, el, signal, seen: [host.output()] };
      mounts.push(mount);
      el.textContent = JSON.stringify(host.output());
      const off = host.on("output", () => {
        mount.seen.push(host.output());
        el.textContent = JSON.stringify(host.output());
      });
      return () => {
        cleanups++;
        off();
      };
    },
  };
  return {
    exports: { api: 1, default: mod },
    mounts,
    cleanups: () => cleanups,
    host(i = 0): OutputHost {
      const mount = mounts[i];
      if (mount === undefined) throw new Error(`The renderer has no mount ${String(i)}.`);
      return mount.host;
    },
  };
}

// What an element measures, which a test changes, and whose watchers it calls.
function measuring(start: OutputInfo | null = INFO) {
  let info = start;
  const watchers = new Set<() => void>();
  const measure: Measure = {
    info: () => info,
    watch: (_el, fn) => {
      watchers.add(fn);
      return () => {
        watchers.delete(fn);
      };
    },
  };
  return {
    measure,
    set(next: OutputInfo | null) {
      info = next;
      for (const fn of [...watchers]) fn();
    },
  };
}

// What onScreen says of each output, by the elements that a test puts on
// screen, and whose subscribers it calls as it changes.
function screen(...shown: HTMLElement[]) {
  const on = new Set(shown);
  const listeners = new Set<() => void>();
  const onScreen: OnScreenOf = {
    holds: (el) => on.has(el),
    subscribe(fn) {
      listeners.add(fn);
      return () => {
        listeners.delete(fn);
      };
    },
  };
  return {
    onScreen,
    show(el: HTMLElement, shows = true) {
      if (shows) on.add(el);
      else on.delete(el);
      for (const fn of [...listeners]) fn();
    },
  };
}

interface Setup {
  r: PlayedR;
  store: Store;
  scheduler: Scheduler;
  mounts: Mounts;
  imported: string[];
  events: OutputEvent[];
  size: ReturnType<typeof measuring>;
  // The notifications that the mounts raised, while they hold.
  raised: Omit<Notification, "id">[];
  // What the mounts handed on of each of R's replies to a request.
  replies: Parameters<Replied>[];
  // The notifications that renderers raised through their hosts, while they
  // hold.
  notified: { module: SourceModule; notification: Raised }[];
  // Ends what core runs for the board, as core does as another board opens,
  // and opens the board of the reply given in a new store with new mounts, on
  // the same R and the same loader, as core starts again.
  readonly next: (reply?: HelloReply) => Promise<Setup>;
}

async function setup(
  modules: Readonly<Record<string, unknown>> = {},
  {
    reply = bare,
    info = INFO,
    options = [],
    onScreen,
  }: { reply?: HelloReply; info?: OutputInfo | null; options?: readonly Option[]; onScreen?: OnScreenOf } = {},
): Promise<Setup> {
  const r = playR();
  r.connect();
  const imported: string[] = [];
  const loader = createLoader({
    importer(url) {
      imported.push(url);
      return Object.hasOwn(modules, url)
        ? Promise.resolve(modules[url])
        : Promise.reject(new TypeError(`Failed to fetch dynamically imported module: ${url}`));
    },
    stylesheet: () => Promise.resolve(),
  });
  const events: OutputEvent[] = [];
  const size = measuring(info);
  const page = counter();
  const raised: Omit<Notification, "id">[] = [];
  const raise: Raise = (notification) => {
    raised.push(notification);
    let holds = true;
    return () => {
      const at = raised.indexOf(notification);
      if (holds && at >= 0) raised.splice(at, 1);
      holds = false;
    };
  };
  const replies: Parameters<Replied>[] = [];
  const replied: Replied = (...args) => {
    replies.push(handedOn(...args));
  };
  const notified: { module: SourceModule; notification: Raised }[] = [];
  const notify: Notify = (module, notification) => {
    const given = { module, notification };
    notified.push(given);
    return () => {
      const at = notified.indexOf(given);
      if (at >= 0) notified.splice(at, 1);
    };
  };

  async function open(given: HelloReply): Promise<Setup> {
    const controller = new AbortController();
    const { signal } = controller;
    const store = createStore({ hello: given, signal });
    for (const option of [...coreOptions, zoom, ...options]) store.options.register(option);
    await store.open();
    const commands = createCommands(store, { signal });
    const scheduler = createScheduler({ store, client: r.client, nextRevision: page, signal });
    scheduler.start();
    const mounts = createMounts({ core: noCore,
      store,
      commands,
      scheduler,
      loader,
      measure: size.measure,
      emit: (event) => {
        events.push(event);
      },
      raise,
      replied,
      notify,
      signal,
      ...(onScreen === undefined ? {} : { onScreen }),
    });
    return {
      r,
      store,
      scheduler,
      mounts,
      imported,
      events,
      size,
      raised,
      replies,
      notified,
      next: (after = bare) => {
        controller.abort();
        return open(after);
      },
    };
  }

  return open(reply);
}

async function tick(ms = 0): Promise<void> {
  await vi.advanceTimersByTimeAsync(ms);
}

async function evaluateAll(r: PlayedR): Promise<void> {
  await tick();
  for (let i = 0; i < 20 && r.pending().length > 0; i++) {
    for (const request of r.pending()) r.evaluated(request);
    await tick();
  }
}

// Mounts b's output with its block demanded and evaluated.
async function ready(s: Setup, block = "b"): Promise<HTMLElement> {
  s.scheduler.demand("test", [block]);
  await evaluateAll(s.r);
  const el = document.createElement("div");
  s.mounts.mountOutput(el, block);
  await tick();
  return el;
}

function outputs(r: PlayedR): OutputRequest[] {
  return r.asked("output") as OutputRequest[];
}

function lastOutput(r: PlayedR): OutputRequest {
  const request = outputs(r).at(-1);
  if (request === undefined) throw new Error("R has been sent no output request.");
  return request;
}

// Replies to an output request with a table output of `total` rows, drawn by
// the renderer given.
function replyTable(r: PlayedR, request: OutputRequest, total = 150, drawn: OutputRenderer = TABLE): void {
  r.reply({ id: request.id, status: "ok", output: { renderer: drawn, columns: [], rows: [], total }, conditions: [] });
}

function requests(r: PlayedR): Request[] {
  return r.asked("request");
}

beforeEach(() => {
  vi.useFakeTimers();
});

afterEach(() => {
  vi.useRealTimers();
});

describe("asking", () => {
  test("loads the renderer that the entry names and adds the board options of the class's outputs before it asks R", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports }, { reply: outputsRead([N_ROWS, ZOOM]) });
    const el = await ready(s);

    expect(s.imported).toEqual([TABLE.module]);
    expect(s.store.board().options).toEqual({ "blockr.core": { n_rows: 50 }, "blockr.test": { zoom: 1 } });
    expect(outputs(s.r)).toHaveLength(1);
    expect(lastOutput(s.r)).toMatchObject({
      kind: "output",
      block: "b",
      revision: s.scheduler.status("b")?.revision,
      options: { "blockr.core": { n_rows: 50 }, "blockr.test": { zoom: 1 } },
      // A table output reads no field of the info.
      info: {},
      params: {},
    });
    // Nothing draws until the output comes.
    expect(table.mounts).toHaveLength(0);
    expect(el.textContent).toBe("");

    replyTable(s.r, lastOutput(s.r));
    await tick();

    expect(table.mounts).toHaveLength(1);
    expect(table.host().output()).toMatchObject({ renderer: TABLE, total: 150 });
    expect([table.host().option(N_ROWS), table.host().option(ZOOM)]).toEqual([50, 1]);
    // The renderer names a board option by the id that its host gives, which
    // is core's.
    expect(table.host().id("blockr.core", "n_rows")).toBe(N_ROWS);
    expect(table.host().params()).toEqual({});
    expect(table.host().loading()).toBe(false);
    expect(el.textContent).toContain('"total":150');
  });

  test("asks for nothing while the block is not ready or the element measures nothing", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports }, { info: null });
    const el = document.createElement("div");
    s.mounts.mountOutput(el, "b");
    await tick();
    expect(outputs(s.r)).toHaveLength(0);

    s.scheduler.demand("test", ["b"]);
    await evaluateAll(s.r);
    expect(outputs(s.r)).toHaveLength(0);

    // It asks at once as the element first measures a size.
    s.size.set(INFO);
    await tick();
    expect(outputs(s.r)).toHaveLength(1);
  });

  test("asks again once the revision, a board option it names, a field of the info it reads or the parameters change, while the block is ready", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports }, { reply: infoRead(["width", "height"]) });
    await ready(s);
    replyTable(s.r, lastOutput(s.r));
    await tick();

    // A new revision: nothing is asked until the block is ready again, and the
    // last output stays drawn meanwhile.
    s.scheduler.invalidate("b");
    await tick();
    expect(outputs(s.r)).toHaveLength(1);
    expect(table.host().output()).toMatchObject({ total: 150 });
    await evaluateAll(s.r);
    expect(outputs(s.r)).toHaveLength(2);
    expect(table.host().loading()).toBe(true);
    replyTable(s.r, lastOutput(s.r), 149);
    await tick();
    expect(table.host().loading()).toBe(false);

    // A board option that the renderer names, but not one it does not.
    s.store.apply({ options: { set: [{ id: interned("blockr.core", "dark_mode"), value: "dark" }] } });
    await tick();
    expect(outputs(s.r)).toHaveLength(2);
    s.store.apply({ options: { set: [{ id: N_ROWS, value: 10 }] } });
    await tick();
    expect(lastOutput(s.r).options).toEqual({ "blockr.core": { n_rows: 10 } });
    replyTable(s.r, lastOutput(s.r));
    await tick();

    // The info, once the element has settled on its new size.
    s.size.set({ ...INFO, width: 600 });
    s.size.set({ ...INFO, width: 500 });
    await tick(100);
    expect(outputs(s.r)).toHaveLength(3);
    await tick(100);
    expect(outputs(s.r)).toHaveLength(4);
    expect(lastOutput(s.r).info.width).toBe(500);
    replyTable(s.r, lastOutput(s.r));
    await tick();

    // The parameters, which params() gives once the output asked with them
    // arrives.
    table.host().setParams({ page: 2 });
    await tick();
    expect(lastOutput(s.r).params).toEqual({ page: 2 });
    expect(table.host().params()).toEqual({});
    replyTable(s.r, lastOutput(s.r));
    await tick();
    expect(table.host().params()).toEqual({ page: 2 });
    expect(outputs(s.r)).toHaveLength(5);
  });

  test("asks with the fields of the info that the class's outputs read, and not again when the others change", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports }, { reply: infoRead([]) });
    await ready(s);
    expect(lastOutput(s.r).info).toEqual({});
    replyTable(s.r, lastOutput(s.r));
    await tick();

    s.size.set({ ...INFO, width: 500, bg: "#000000" });
    await tick(200);
    expect(outputs(s.r)).toHaveLength(1);

    // An entry that names none, as from an older R, reads every field.
    const old = await setup({ [TABLE.module]: renderer().exports }, { reply: infoRead(undefined) });
    await ready(old);
    expect(lastOutput(old.r).info).toEqual(INFO);
  });

  test("gives up an ask that nothing waits on any more, and R gets a cancel", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    await ready(s);
    replyTable(s.r, lastOutput(s.r));
    await tick();

    table.host().setParams({ page: 2 });
    await tick();
    const first = lastOutput(s.r);
    table.host().setParams({ page: 3 });
    await tick();

    expect(s.r.cancels()).toEqual([first.id]);
    expect(lastOutput(s.r).params).toEqual({ page: 3 });
  });

  test("keeps an error from R, which error() gives while the renderer keeps what it holds, and draws nothing of it in the element", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    const el = await ready(s);
    const failure = { severity: "error" as const, class: ["simpleError", "error", "condition"], phase: "output" as const, message: "no page 9" };

    // No output came before, so no renderer draws.
    s.r.reply({ id: lastOutput(s.r).id, status: "error", conditions: [failure] });
    await tick();
    expect(el.textContent).toBe("");

    s.scheduler.invalidate("b");
    await evaluateAll(s.r);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    expect(table.host().error()).toBeNull();
    expect(el.querySelector("[role=alert]")).toBeNull();

    table.host().setParams({ page: 9 });
    await tick();
    s.r.reply({ id: lastOutput(s.r).id, status: "error", conditions: [failure] });
    await tick();
    expect(table.host().error()).toEqual(failure);
    expect(table.host().output()).toMatchObject({ total: 150 });
  });

  test("raises a notification with the condition that error() gives, which concerns the block, in place of the one before, until the block's next output arrives", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    const el = await ready(s);
    s.mounts.mountOutput(document.createElement("div"), "b");
    await tick();
    const failure = { severity: "error" as const, class: ["simpleError", "error", "condition"], phase: "output" as const, message: "no page 9" };

    s.r.reply({ id: lastOutput(s.r).id, status: "error", conditions: [failure] });
    await tick();
    // One ask for both mounts, so one notification.
    expect(s.raised).toEqual([
      {
        severity: "error",
        message: "no page 9",
        source: { kind: "r", class: failure.class, request: { type: "output" } },
        about: { block: "b" },
      },
    ]);

    // Where R gives no condition, core raises its own failure, which error()
    // gives.
    s.scheduler.invalidate("b");
    await evaluateAll(s.r);
    s.r.reply({ id: lastOutput(s.r).id, status: "error", conditions: [] });
    await tick();
    expect(el.textContent).toBe("");
    expect(s.raised).toEqual([
      {
        severity: "error",
        message: 'R failed to make the output of block "b".',
        source: { kind: "core", code: "output_unanswered" },
        about: { block: "b" },
      },
    ]);

    s.scheduler.invalidate("b");
    await evaluateAll(s.r);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    expect(s.raised).toEqual([]);
  });

  test("takes why an output failed from the error of R's reply, not from a warning that came before it, and raises a notification for each condition of the reply", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    await ready(s);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    // R's reply where the coercion turns a column of text into integers before
    // it makes a table output, and the ask lacks the board option n_rows.
    const warning: Condition = {
      severity: "warning",
      class: ["simpleWarning", "warning", "condition"],
      phase: "output",
      message: "NAs introduced by coercion",
    };
    const failure: Condition = {
      severity: "error",
      class: ["table_output_params_invalid", "blockr_error", "rlang_error", "error", "condition"],
      phase: "output",
      message: "A table output takes its page size from the parameter `page_size` or the board option `n_rows`, but neither is given.",
    };
    const fromR = (condition: Condition) => ({
      severity: condition.severity,
      message: condition.message,
      source: { kind: "r", class: condition.class, request: { type: "output" } },
      about: { block: "b" },
    });

    s.scheduler.invalidate("b");
    await evaluateAll(s.r);
    s.r.reply({ id: lastOutput(s.r).id, status: "error", conditions: [warning, failure] });
    await tick();
    expect(table.host().error()).toEqual(failure);
    expect(table.host().output()).toMatchObject({ total: 150 });
    expect(s.raised).toEqual([fromR(warning), fromR(failure)]);

    // Where the reply holds no error, error() gives core's failure, as where it
    // holds no condition, and core raises it beside the reply's.
    s.scheduler.invalidate("b");
    await evaluateAll(s.r);
    s.r.reply({ id: lastOutput(s.r).id, status: "error", conditions: [warning] });
    await tick();
    const written = 'R failed to make the output of block "b".';
    expect(table.host().error()).toEqual({ kind: "core", code: "output_unanswered", message: written });
    expect(s.raised).toEqual([
      fromR(warning),
      { severity: "error", message: written, source: { kind: "core", code: "output_unanswered" }, about: { block: "b" } },
    ]);
  });

  test("gives core's failure through error() where an ask gets no reply, and raises it as a notification that concerns the block", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    await ready(s);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    expect(table.host().error()).toBeNull();

    s.r.refuse.add("output");
    table.host().setParams({ page: 2 });
    await tick();
    // The refusal comes back during that tick. Fake timers put a timer that is
    // set during a tick 1 ms later.
    await tick(1);
    const why = "The transport is closed.";
    expect(table.host().error()).toEqual({ kind: "core", code: "output_unanswered", message: why });
    expect(table.host().output()).toMatchObject({ total: 150 });
    expect(s.raised).toEqual([
      { severity: "error", message: why, source: { kind: "core", code: "output_unanswered" }, about: { block: "b" } },
    ]);

    // The next output clears both.
    s.r.refuse.clear();
    table.host().setParams({ page: 3 });
    await tick();
    replyTable(s.r, lastOutput(s.r));
    await tick();
    expect(table.host().error()).toBeNull();
    expect(s.raised).toEqual([]);
  });

  test("raises a notification for each condition of an output, which concerns the block, in place of those before", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    await ready(s);
    const condition = (severity: "message" | "warning", message: string): Condition => ({
      severity,
      class: severity === "warning" ? ["simpleWarning", "warning", "condition"] : ["simpleMessage", "message", "condition"],
      phase: "output",
      message,
    });
    const output = { renderer: TABLE, columns: [], rows: [], total: 150 };
    const fromR = (given: Condition) => ({
      severity: given.severity,
      message: given.message,
      source: { kind: "r", class: given.class, request: { type: "output" } },
      about: { block: "b" },
    });

    const paging = condition("message", "Paging by 50 rows");
    const coercion = condition("warning", "NAs introduced by coercion");
    s.r.reply({ id: lastOutput(s.r).id, status: "ok", output, conditions: [paging, coercion] });
    await tick();
    expect(table.host().error()).toBeNull();
    expect(s.raised).toEqual([fromR(paging), fromR(coercion)]);

    s.scheduler.invalidate("b");
    await evaluateAll(s.r);
    const dropped = condition("warning", "Dropped 2 rows");
    s.r.reply({ id: lastOutput(s.r).id, status: "ok", output, conditions: [dropped] });
    await tick();
    expect(s.raised).toEqual([fromR(dropped)]);

    // An output with no condition withdraws them.
    s.scheduler.invalidate("b");
    await evaluateAll(s.r);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    expect(s.raised).toEqual([]);
  });
});

describe("what core keeps", () => {
  test("of an output draws a mount that asks with the same, without asking R, and two mounts at once ask once", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    await ready(s);
    s.mounts.mountOutput(document.createElement("div"), "b");
    await tick();
    expect(outputs(s.r)).toHaveLength(1);

    replyTable(s.r, lastOutput(s.r));
    await tick();
    expect(table.mounts.map(({ host }) => host.output())).toEqual([table.host(0).output(), table.host(0).output()]);

    // A panel that opens again draws at once.
    const again = document.createElement("div");
    const unmount = s.mounts.mountOutput(again, "b");
    await tick();
    expect(outputs(s.r)).toHaveLength(1);
    expect(again.textContent).toContain('"total":150');
    unmount();
  });

  test("are the parameters, which every mount of the block shares", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    await ready(s);
    s.mounts.mountOutput(document.createElement("div"), "b");
    await tick();
    replyTable(s.r, lastOutput(s.r));
    await tick();

    table.host(1).setParams({ page: 2, sort: { column: "Sepal.Length" } });
    await tick();
    expect(outputs(s.r)).toHaveLength(2);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    expect(table.host(0).params()).toEqual({ page: 2, sort: { column: "Sepal.Length" } });
    expect(table.host(1).params()).toBe(table.host(0).params());
  });

  test("lasts for one opening of a board", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    await ready(s);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    table.host().setParams({ page: 2 });

    const next = await s.next();
    next.scheduler.demand("again", ["b"]);
    await evaluateAll(s.r);
    const el = document.createElement("div");
    next.mounts.mountOutput(el, "b");
    await tick();

    expect(el.textContent).toBe("");
    expect(lastOutput(s.r).params).toEqual({});
  });
});

describe("board options", () => {
  test("that the class's outputs read go onto the board and with every output request, beside the renderer's", async () => {
    const text = renderer();
    const themed: HelloReply = {
      ...bare,
      block_registry: bare.block_registry.map((entry) => ({ ...entry, output_options: records([ZOOM]), renderers: [TEXT] })),
    };
    const s = await setup({ [TEXT.module]: text.exports }, { reply: themed });
    await ready(s);
    expect(s.store.board().options).toEqual({ "blockr.test": { zoom: 1 } });
    expect(lastOutput(s.r).options).toEqual({ "blockr.test": { zoom: 1 } });

    s.r.reply({ id: lastOutput(s.r).id, status: "ok", output: { renderer: TEXT, text: "a" }, conditions: [] });
    await tick();
    s.store.apply({ options: { set: [{ id: ZOOM, value: 2 }] } });
    await tick();
    expect(outputs(s.r)).toHaveLength(2);
    expect(lastOutput(s.r).options).toEqual({ "blockr.test": { zoom: 2 } });
  });

  test("that the class's outputs read and that do not go onto the board leave the output unasked, with why", async () => {
    const reported = logged();
    const text = renderer();
    const lacking: HelloReply = {
      ...bare,
      block_registry: bare.block_registry.map((entry) => ({ ...entry, output_options: records([NOWHERE]), renderers: [TEXT] })),
    };
    const s = await setup({ [TEXT.module]: text.exports }, { reply: lacking });
    await ready(s);
    reported.restore();

    const cls = className(s.store, "b");
    const why = `The board option "nowhere of blockr.test", which the outputs of block class "${cls}" requires, is defined by no package loaded.`;
    expect(reported.errors().map((line) => line.message)).toEqual([why]);
    expect(outputs(s.r)).toHaveLength(0);
    expect(s.raised.map((n) => [n.source, n.about, n.message])).toEqual([
      [{ kind: "core", code: "board_option_failed" }, { option: NOWHERE }, why],
    ]);
  });

  test("whose default fails leave the element empty, and core asks R for no output", async () => {
    const reported = logged();
    const table = renderer();
    const broken: Option = { ...zoom, id: BROKEN, default: () => Promise.reject(new Error("No value today.")) };
    const s = await setup({ [TABLE.module]: table.exports }, { reply: outputsRead([N_ROWS, BROKEN]), options: [broken] });
    const el = await ready(s);
    reported.restore();

    const cls = className(s.store, "b");
    const why = `The default of the board option "broken of blockr.test", which the outputs of block class "${cls}" requires, failed: No value today.`;
    expect(el.textContent).toBe("");
    expect(reported.errors().map((line) => line.message)).toEqual([why]);
    expect(outputs(s.r)).toHaveLength(0);
    expect(table.mounts).toHaveLength(0);
  });

  test("that do not go onto the board again reach the renderer through error(), until the board holds a value", async () => {
    const reported = logged();
    const table = renderer();
    let calls = 0;
    const once: Option = {
      ...zoom,
      id: ONCE,
      default: () => (++calls === 1 ? Promise.resolve(1) : Promise.reject(new Error("No value any more."))),
    };
    const s = await setup({ [TABLE.module]: table.exports }, { reply: outputsRead([N_ROWS, ONCE]), options: [once] });
    await ready(s);
    expect(lastOutput(s.r).options).toEqual({ "blockr.core": { n_rows: 50 }, "blockr.test": { once: 1 } });
    replyTable(s.r, lastOutput(s.r));
    await tick();
    expect(table.host().error()).toBeNull();

    // The renderer keeps its output and gets why, while core asks R for
    // nothing as long as the board lacks the value.
    s.store.apply({ options: { unset: [ONCE] } });
    await tick();
    reported.restore();
    const cls = className(s.store, "b");
    const why = `The default of the board option "once of blockr.test", which the outputs of block class "${cls}" requires, failed: No value any more.`;
    const lacking = `Without the board option "once of blockr.test", the outputs of block class "${cls}" cannot draw.`;
    expect(table.host().error()).toEqual({ kind: "core", code: "board_option_failed", message: lacking });
    expect(table.host().output()).toMatchObject({ total: 150 });
    expect(outputs(s.r)).toHaveLength(1);
    expect(reported.errors().map((line) => line.message)).toEqual([why]);
    expect(s.raised.map((n) => [n.source, n.about, n.message])).toEqual([
      [{ kind: "core", code: "board_option_failed", module: { object: { option: ONCE }, package: "blockr.test" } }, { option: ONCE }, why],
    ]);

    // Once the board holds a value, core asks again, and the next output
    // clears the error.
    s.store.apply({ options: { set: [{ id: ONCE, value: 2 }] } });
    await tick();
    expect(outputs(s.r)).toHaveLength(2);
    expect(lastOutput(s.r).options).toEqual({ "blockr.core": { n_rows: 50 }, "blockr.test": { once: 2 } });
    replyTable(s.r, lastOutput(s.r));
    await tick();
    expect(table.host().error()).toBeNull();
    expect(s.raised.map((n) => n.about)).toEqual([{ option: ONCE }]);
  });

  test("that the output family does not name, a misspelled one among them, the renderer cannot read, which throws naming the class, the renderer and the board option", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    await ready(s);
    replyTable(s.r, lastOutput(s.r));
    await tick();

    const cls = className(s.store, "b");
    const unnamed = (id: string): string =>
      `The output family of block class "${cls}" names no board option "${id}" in R, so the renderer "${idText(TABLE)}" cannot read it.`;
    expect(table.host().option(N_ROWS)).toBe(50);
    expect(() => table.host().option(ZOOM)).toThrow(unnamed("zoom of blockr.test"));
    expect(() => table.host().option(interned("blockr.core", "n_row"))).toThrow(unnamed("n_row of blockr.core"));
    // A board option of another package of the same id is another board
    // option.
    expect(() => table.host().option(interned("blockr.test", "n_rows"))).toThrow(unnamed("n_rows of blockr.test"));
  });

  test("come onto the board again once a delta removes them, while the output is mounted", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    s.store.apply({ options: { set: [{ id: N_ROWS, value: 25 }] } });
    await ready(s);
    expect(lastOutput(s.r).options).toEqual({ "blockr.core": { n_rows: 25 } });
    replyTable(s.r, lastOutput(s.r));
    await tick();

    s.store.apply({ options: { unset: [N_ROWS] } });
    await tick();
    expect(nestedValue(s.store.board().options, N_ROWS)).toBe(50);
    expect(lastOutput(s.r).options).toEqual({ "blockr.core": { n_rows: 50 } });
  });
});

describe("the renderer", () => {
  test("that an output names in place of the entry's draws it, with the board options of the class's outputs", async () => {
    const table = renderer();
    const preview = renderer();
    const s = await setup({ [TABLE.module]: table.exports, [PREVIEW.module]: preview.exports });
    await ready(s);
    replyTable(s.r, lastOutput(s.r), 150, PREVIEW);
    await tick();

    expect(table.mounts).toHaveLength(0);
    expect(preview.mounts).toHaveLength(1);
    expect(preview.host().option(N_ROWS)).toBe(50);
    // Every renderer reads the board options of the class's outputs, which
    // the output was asked with, so core asks nothing more.
    expect(outputs(s.r)).toHaveLength(1);
  });

  test("that the entry names, one for each family, all load before the first output", async () => {
    const table = renderer();
    const preview = renderer();
    const both: HelloReply = {
      ...bare,
      block_registry: bare.block_registry.map((entry) => ({ ...entry, renderers: [TABLE, PREVIEW] })),
    };
    const s = await setup({ [TABLE.module]: table.exports, [PREVIEW.module]: preview.exports }, { reply: both });
    await ready(s);
    expect(s.imported).toEqual([TABLE.module, PREVIEW.module]);
    expect(lastOutput(s.r).options).toEqual({ "blockr.core": { n_rows: 50 } });

    replyTable(s.r, lastOutput(s.r), 150, PREVIEW);
    await tick();
    expect(preview.mounts).toHaveLength(1);
    expect(table.mounts).toHaveLength(0);
    expect(outputs(s.r)).toHaveLength(1);
  });

  test("is learned from the first output where the entry names none, which goes with the board options of the class's outputs", async () => {
    const text = renderer();
    const plain: HelloReply = {
      ...bare,
      board: { ...bare.board, board: { ...bare.board.board, options: { "blockr.test": { zoom: { value: 2, version: 1 } } } } },
      block_registry: bare.block_registry.map(
        (entry) => Object.fromEntries(Object.entries(entry).filter(([key]) => key !== "renderers")) as unknown as RegistryEntry,
      ),
    };
    const s = await setup({ [TEXT.module]: text.exports }, { reply: plain });
    await ready(s);
    // The board options that the class's output family reads, which core put
    // on the board, and no other.
    expect(lastOutput(s.r).options).toEqual({ "blockr.core": { n_rows: 50 } });
    expect(s.store.board().options).toEqual({ "blockr.test": { zoom: 2 }, "blockr.core": { n_rows: 50 } });

    s.r.reply({ id: lastOutput(s.r).id, status: "ok", output: { renderer: TEXT, text: "a" }, conditions: [] });
    await tick();
    expect(text.host().output()).toEqual({ renderer: TEXT, text: "a" });
    // The renderer names no board option, so what the output was asked with
    // fits, and nothing more is asked.
    expect(outputs(s.r)).toHaveLength(1);
  });

  test("that fails to load, declares another major or throws leaves the element empty, and raises a notification that concerns the block, with the renderer and its package", async () => {
    const reported = logged();
    const s = await setup({ [TABLE.module]: { api: 2, default: renderer().exports.default } });
    const el = await ready(s);
    s.mounts.mountOutput(document.createElement("div"), "b");
    await tick();
    reported.restore();

    expect(el.textContent).toBe("");
    expect(reported.errors().filter((line) => line.error instanceof ModuleError)).toHaveLength(2);
    expect(outputs(s.r)).toHaveLength(0);
    // Each mount raises the same, which core holds once.
    const raised = s.raised.map((n) => JSON.stringify(n));
    expect(raised).toHaveLength(2);
    expect(new Set(raised)).toEqual(
      new Set([
        JSON.stringify({
          severity: "error",
          message:
            "The module blockr.core/basic-table.js of blockr.core was built against major 2 of core's JS API, where core's is 1.",
          source: { kind: "core", code: "module_failed", module: { object: { block: "b" }, renderer: TABLE_ID, package: "blockr.core" } },
          about: { block: "b" },
        }),
      ]),
    );
  });

  test("that throws in render() leaves the element empty, and raises a notification that concerns the block, with the renderer and its package", async () => {
    const reported = logged();
    const s = await setup({
      [TABLE.module]: {
        api: 1,
        default: {
          render: ({ el }: { el: HTMLElement }) => {
            el.textContent = "half drawn";
            throw new Error("boom");
          },
        },
      },
    });
    const el = await ready(s);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    reported.restore();

    expect(el.textContent).toBe("");
    expect(s.raised).toEqual([
      {
        severity: "error",
        message: "The module blockr.core/basic-table.js of blockr.core failed in render(): boom",
        source: { kind: "core", code: "module_failed", module: { object: { block: "b" }, renderer: TABLE_ID, package: "blockr.core" } },
        about: { block: "b" },
      },
    ]);
    expect(reported.errors().filter((line) => line.error instanceof ModuleError)).toHaveLength(1);
  });

  test("hears a new output in place, and is mounted again by a mount after its cleanup ran", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    const el = document.createElement("div");
    s.scheduler.demand("test", ["b"]);
    await evaluateAll(s.r);
    const unmount = s.mounts.mountOutput(el, "b");
    await tick();
    replyTable(s.r, lastOutput(s.r));
    await tick();
    s.scheduler.invalidate("b");
    await evaluateAll(s.r);
    replyTable(s.r, lastOutput(s.r), 3);
    await tick();

    // The renderer stays mounted, and hears each output, and each change of
    // whether core asks R, in place.
    expect(table.mounts).toHaveLength(1);
    expect([...new Set(table.mounts[0]?.seen.map((output) => (output as { total: number }).total))]).toEqual([150, 3]);

    unmount();
    expect(table.cleanups()).toBe(1);
    expect(table.mounts[0]?.signal.aborted).toBe(true);
    expect(el.textContent).toBe("");
  });
});

describe("a request", () => {
  // The output of b, drawn by core's plain table.
  async function drawn() {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    await ready(s);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    return { s, table };
  }

  test("of the output class or of the renderer goes for the output it holds, with what that was asked with", async () => {
    const { s, table } = await drawn();
    table.host().setParams({ page: 2 });
    await tick();
    replyTable(s.r, lastOutput(s.r));
    await tick();

    const download = table.host().request("download", { format: "csv" });
    const labels = table.host().request("labels", {}, { scope: "renderer" });
    await tick();
    const revision = s.scheduler.status("b")?.revision ?? 0;
    expect(requests(s.r)).toMatchObject([
      {
        kind: "request",
        type: "output_class",
        output: { block: "b", revision },
        name: "download",
        args: { format: "csv" },
        options: { "blockr.core": { n_rows: 50 } },
        params: { page: 2 },
      },
      {
        kind: "request",
        type: "renderer",
        renderer: TABLE_ID,
        output: { block: "b", revision },
        name: "labels",
        args: {},
        options: { "blockr.core": { n_rows: 50 } },
        params: { page: 2 },
      },
    ]);
    const [first, second] = requests(s.r);
    s.r.reply({ id: first?.id ?? "", status: "ok", value: ["a,b"], conditions: [] });
    s.r.reply({ id: second?.id ?? "", status: "ok", value: { x: ["X"] }, conditions: [] });
    await expect(download).resolves.toEqual(["a,b"]);
    await expect(labels).resolves.toEqual({ x: ["X"] });

    // Core keeps an answer as it keeps the output.
    await expect(table.host().request("labels", {}, { scope: "renderer" })).resolves.toEqual({ x: ["X"] });
    expect(requests(s.r)).toHaveLength(2);
  });

  test("waits while the block is stale and goes for the output of the current revision", async () => {
    const { s, table } = await drawn();
    s.scheduler.invalidate("b");
    await tick();
    const download = table.host().request("download");
    await tick();
    expect(requests(s.r)).toHaveLength(0);

    await evaluateAll(s.r);
    expect(requests(s.r)).toHaveLength(0);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    const revision = s.scheduler.status("b")?.revision;
    expect(requests(s.r)[0]).toMatchObject({ output: { block: "b", revision } });
    s.r.reply({ id: requests(s.r)[0]?.id ?? "", status: "ok", value: [1], conditions: [] });
    await expect(download).resolves.toEqual([1]);
  });

  test("rejects at once with the block's status where it reads failed", async () => {
    const { s, table } = await drawn();
    s.scheduler.invalidate("b");
    await tick();
    for (const request of s.r.pending()) s.r.evaluated(request, "error");
    await tick();

    const failed = table.host().request("download");
    await expect(failed).rejects.toBeInstanceOf(RequestError);
    await expect(failed).rejects.toMatchObject({ status: null, notReady: [{ block: "b", status: { status: "failed" } }], unlinked: [] });
    expect(requests(s.r)).toHaveLength(0);
  });

  test("asks again where R replies missing", async () => {
    const { s, table } = await drawn();
    const download = table.host().request("download");
    await tick();
    const first = requests(s.r)[0];
    // R lacks b's result at the revision that reads ready, as only a fault in
    // R makes it, so the scheduler has b evaluated again.
    s.r.reply({ id: first?.id ?? "", status: "missing", missing: [{ block: "b", revision: s.scheduler.status("b")?.revision ?? 0 }] });
    await tick();
    expect(requests(s.r)).toHaveLength(1);
    expect(s.scheduler.status("b")?.status).not.toBe("ready");

    // The scheduler had b evaluated again, and the request goes for the new
    // output.
    await evaluateAll(s.r);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    expect(requests(s.r)).toHaveLength(2);
    s.r.reply({ id: requests(s.r)[1]?.id ?? "", status: "ok", value: [2], conditions: [] });
    await expect(download).resolves.toEqual([2]);
  });

  test("rejects with the reply's status and conditions, which it hands on as R's latest reply to a request of its name, as it does an ok reply's", async () => {
    const { s, table } = await drawn();
    const failure = { severity: "error" as const, class: ["simpleError", "error", "condition"], phase: "request" as const, message: "no xlsx" };
    const warning = { severity: "warning" as const, class: ["simpleWarning", "warning", "condition"], phase: "request" as const, message: "NAs introduced by coercion" };
    const download = table.host().request("download", { format: "xlsx" });
    await tick();
    s.r.reply({ id: requests(s.r)[0]?.id ?? "", status: "error", conditions: [failure] });
    await expect(download).rejects.toMatchObject({ status: "error", conditions: [failure] });

    const sorted = table.host().request("sort", {}, { scope: "renderer" });
    await tick();
    s.r.reply({ id: requests(s.r)[1]?.id ?? "", status: "ok", value: [], conditions: [warning] });
    await sorted;
    expect(s.replies).toEqual([
      [{ object: { block: "b" }, renderer: TABLE_ID, package: "blockr.core" }, { type: "output_class", name: "download" }, [failure]],
      [{ object: { block: "b" }, renderer: TABLE_ID, package: "blockr.core" }, { type: "renderer", name: "sort" }, [warning]],
    ]);
  });
});

describe("on screen", () => {
  test("asks for nothing while onScreen does not hold what the element sits in, and asks once it does", async () => {
    const table = renderer();
    const el = document.createElement("div");
    const shown = screen();
    const s = await setup({ [TABLE.module]: table.exports }, { onScreen: shown.onScreen });
    s.scheduler.demand("test", ["b"]);
    await evaluateAll(s.r);
    s.mounts.mountOutput(el, "b");
    await tick();
    expect(outputs(s.r)).toHaveLength(0);

    shown.show(el);
    await tick();
    expect(outputs(s.r)).toHaveLength(1);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    expect(el.textContent).toContain('"total":150');
  });

  test("keeps drawing what it drew as the output leaves the screen, and asks for a newer output only once the output is back", async () => {
    const table = renderer();
    const el = document.createElement("div");
    const shown = screen(el);
    const s = await setup({ [TABLE.module]: table.exports }, { onScreen: shown.onScreen });
    s.scheduler.demand("test", ["b"]);
    await evaluateAll(s.r);
    s.mounts.mountOutput(el, "b");
    await tick();
    replyTable(s.r, lastOutput(s.r));
    await tick();

    shown.show(el, false);
    s.scheduler.invalidate("b");
    await evaluateAll(s.r);
    expect(s.scheduler.status("b")?.status).toBe("ready");
    expect(outputs(s.r)).toHaveLength(1);
    expect(table.cleanups()).toBe(0);
    expect(el.textContent).toContain('"total":150');

    shown.show(el);
    await tick();
    expect(outputs(s.r)).toHaveLength(2);
    expect(lastOutput(s.r).revision).toBe(s.scheduler.status("b")?.revision);
    replyTable(s.r, lastOutput(s.r), 149);
    await tick();
    expect(table.mounts).toHaveLength(1);
    expect(el.textContent).toContain('"total":149');
  });

  test("lands an ask that is on its way as the output leaves the screen", async () => {
    const table = renderer();
    const el = document.createElement("div");
    const shown = screen(el);
    const s = await setup({ [TABLE.module]: table.exports }, { onScreen: shown.onScreen });
    s.scheduler.demand("test", ["b"]);
    await evaluateAll(s.r);
    s.mounts.mountOutput(el, "b");
    await tick();
    replyTable(s.r, lastOutput(s.r));
    await tick();
    s.scheduler.invalidate("b");
    await evaluateAll(s.r);
    expect(outputs(s.r)).toHaveLength(2);

    shown.show(el, false);
    replyTable(s.r, lastOutput(s.r), 149);
    await tick();
    expect(s.r.cancels()).toEqual([]);
    expect(el.textContent).toContain('"total":149');
  });

  test("mounts no renderer while the output is off screen, though core keeps an output, and draws that one once the output is on screen", async () => {
    const table = renderer();
    const first = document.createElement("div");
    const second = document.createElement("div");
    const shown = screen(first);
    const s = await setup({ [TABLE.module]: table.exports }, { onScreen: shown.onScreen });
    s.scheduler.demand("test", ["b"]);
    await evaluateAll(s.r);
    s.mounts.mountOutput(first, "b");
    await tick();
    replyTable(s.r, lastOutput(s.r));
    await tick();

    s.mounts.mountOutput(second, "b");
    await tick();
    expect(table.mounts).toHaveLength(1);
    expect(second.textContent).toBe("");

    shown.show(second);
    await tick();
    expect(table.mounts).toHaveLength(2);
    expect(second.textContent).toContain('"total":150');
    expect(outputs(s.r)).toHaveLength(1);
  });

  test("mounts no renderer in an element that measures nothing, though core keeps an output, and draws that one once the element measures a size", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    await ready(s);
    replyTable(s.r, lastOutput(s.r));
    await tick();

    s.size.set(null);
    const hidden = document.createElement("div");
    s.mounts.mountOutput(hidden, "b");
    await tick();
    expect(table.mounts).toHaveLength(1);
    expect(hidden.textContent).toBe("");

    s.size.set(INFO);
    await tick();
    expect(table.mounts).toHaveLength(2);
    expect(hidden.textContent).toContain('"total":150');
    expect(outputs(s.r)).toHaveLength(1);
  });

  test("asks for the output of the block's revision while a request of the output waits, though the output is off screen", async () => {
    const table = renderer();
    const el = document.createElement("div");
    const shown = screen(el);
    const s = await setup({ [TABLE.module]: table.exports }, { onScreen: shown.onScreen });
    s.scheduler.demand("test", ["b"]);
    await evaluateAll(s.r);
    s.mounts.mountOutput(el, "b");
    await tick();
    replyTable(s.r, lastOutput(s.r));
    await tick();

    shown.show(el, false);
    s.scheduler.invalidate("b");
    await evaluateAll(s.r);
    expect(outputs(s.r)).toHaveLength(1);

    const download = table.host().request("download");
    await tick();
    expect(outputs(s.r)).toHaveLength(2);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    const revision = s.scheduler.status("b")?.revision;
    expect(requests(s.r)[0]).toMatchObject({ output: { block: "b", revision } });
    s.r.reply({ id: requests(s.r)[0]?.id ?? "", status: "ok", value: [1], conditions: [] });
    await expect(download).resolves.toEqual([1]);
  });
});

describe("a mount", () => {
  test("raises what the renderer gives its host's notify(), naming the renderer, with its package, until the renderer is unmounted", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    const el = await ready(s);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    const given: Raised = { severity: "warning", code: "truncated", message: "Only the first 150 rows show." };
    const withdraw = table.host().notify(given);
    table.host().notify({ ...given, code: "sorted", message: "Sorted." });
    const module = { object: { block: "b" }, renderer: TABLE_ID, package: "blockr.core" };
    expect(s.notified).toEqual([
      { module, notification: given },
      { module, notification: { ...given, code: "sorted", message: "Sorted." } },
    ]);
    withdraw();
    expect(s.notified.map((n) => n.notification.code)).toEqual(["sorted"]);
    expect(() => table.host().notify({ ...given, code: "" })).toThrow("The code of a notification is a non-empty string");

    s.store.apply({ blocks: { rm: ["b"] } });
    expect(el.textContent).toBe("");
    expect(s.notified).toEqual([]);
    table.host().notify(given);
    expect(s.notified).toEqual([]);
  });

  test("gives the renderer the CoreApi of the board through its host's core", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    await ready(s);
    replyTable(s.r, lastOutput(s.r));
    await tick();

    expect(table.host().core).toBe(noCore());
  });

  test("logs what the renderer gives its host's log, naming the renderer's package", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    await ready(s);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    const reported = logged();
    const failure = new Error("No column.");
    table.host().log.error(failure, { column: "x" });
    reported.restore();
    expect(reported.lines().map(({ level, package: pkg, message, attributes }) => ({ level, package: pkg, message, attributes }))).toEqual([
      { level: "error", package: "blockr.core", message: "No column.", attributes: { column: "x" } },
    ]);
    expect(reported.errors()[0]?.error).toBe(failure);
  });

  test("reports what the renderer emits, by its block", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    await ready(s);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    table.host().emit("select", { rows: [1] });
    expect(s.events).toEqual([{ block: "b", name: "select", payload: { rows: [1] } }]);
  });

  test("ends once another board opens or its block leaves the board", async () => {
    const table = renderer();
    const s = await setup({ [TABLE.module]: table.exports });
    const el = await ready(s);
    replyTable(s.r, lastOutput(s.r));
    await tick();
    s.store.apply({ blocks: { rm: ["b"] } });
    expect(table.cleanups()).toBe(1);
    expect(el.textContent).toBe("");
    await expect(table.host().request("download")).rejects.toThrow("left the board");

    s.store.undo();
    const other = await ready(s, "a");
    s.r.reply({ id: lastOutput(s.r).id, status: "ok", output: { renderer: TABLE, columns: [], rows: [], total: 150 }, conditions: [] });
    await tick();
    expect(other.textContent).toContain("150");
    await s.next();
    expect(table.cleanups()).toBe(2);
    expect(other.textContent).toBe("");
    expect(() => s.mounts.mountOutput(document.createElement("div"), "a")).toThrow(
      "Another board opened, so core mounts nothing more of the board before.",
    );
  });

  test("throws for a block that the board lacks", async () => {
    const s = await setup();
    expect(() => s.mounts.mountOutput(document.createElement("div"), "z")).toThrow('The board holds no block "z" whose output to mount.');
  });
});
