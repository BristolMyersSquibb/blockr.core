// Mounting a block's UI module, on the sample board of the wire protocol's
// fixtures, with the store, the command registry and the scheduler that core
// creates, and R played over the protocol's own client:
// - The dataset a feeds the head b, the subset d and the scatter f.
// - The merge c takes a as x and b as y.
// - The variadic rbind e binds b and d, in that order.

import { context, trace } from "@opentelemetry/api";
import { afterEach, beforeEach, describe, expect, test, vi } from "vitest";
import { CommandError, createCommands } from "../commands/index.ts";
import type { BlockClassRequest, Condition, HelloReply } from "../protocol/index.ts";
import { counter, createScheduler } from "../scheduler/index.ts";
import type { Scheduler } from "../scheduler/index.ts";
import { createStore } from "../store/index.ts";
import type { Option, Store } from "../store/index.ts";
import { playR } from "../testing/r.ts";
import type { PlayedR } from "../testing/r.ts";
import { logged } from "../testing/logged.ts";
import { handedOn } from "../testing/notifications.ts";
import { recordSpans } from "../testing/spans.ts";
import { coreOptions, hello, noCore, noUi } from "../testing/store.ts";
import type { BlockId, OptionId } from "../types/board.ts";
import type { Notification, Raised, SourceModule } from "../types/core-api.ts";
import type { BlockContext, BlockHost, BlockModule } from "../types/hosts.ts";
import type { RegistryEntry } from "../types/registry.ts";
import { interned, nestedValue } from "../internal/index.ts";
import type { Replied } from "../internal/index.ts";
import { createLoader, createMounts, ModuleError, RequestError } from "./index.ts";
import type { Mounts, Source } from "./index.ts";

const HEAD = "blockr.core/head-block.js?v=9a41f2c7";
const HEAD_CSS = "blockr.core/head-block.css?v=c03e7b58";
const MERGE = "blockr.core/merge-block.js?v=77d0a9e3";
const UPLOAD = "blockr.core/upload-block.js?v=d5932c60";

const head = registryEntry("blockr.core", "head_block");
// The registry id of the head block's class, as core's table holds it.
const HEAD_ID = interned("blockr.core", "head_block");

// Core's board options n_rows and dark_mode, and those of a package
// blockr.test that the tests define, as core's table holds their ids.
const N_ROWS = interned("blockr.core", "n_rows");
const ZOOM = interned("blockr.test", "zoom");
const BROKEN = interned("blockr.test", "broken");
const UNFIT = interned("blockr.test", "unfit");
const NOWHERE = interned("blockr.test", "nowhere");

function registryEntry(pkg: string, id: string): RegistryEntry {
  const entry = hello.block_registry.find((found) => found.package === pkg && found.id === id);
  if (entry === undefined) throw new Error(`The block registry has no class "${id}" of ${pkg}.`);
  return entry;
}

// The block registry's entries, with the entry given in place of the one of
// its class.
function replacing(registry: readonly RegistryEntry[], entry: RegistryEntry): RegistryEntry[] {
  return registry.map((held) => (held.package === entry.package && held.id === entry.id ? entry : held));
}

// The reply to hello, with requests of the head block's class beside n_max: one
// that reads its data, its state arg direction and the board option n_rows,
// and a volatile one.
const withRequests: HelloReply = {
  ...hello,
  block_registry: replacing(hello.block_registry, {
    ...head,
    requests: {
      ...head.requests,
      columns: { inputs: ["data"], state_args: ["direction"], options: [{ package: "blockr.core", id: "n_rows" }] },
      listing: { inputs: [], state_args: [], options: [], volatile: true },
    },
  }),
};

// A board option of blockr.test that no board of the fixtures holds.
const zoom: Option = {
  id: ZOOM,
  label: "Zoom",
  category: "View options",
  schema: { type: "number" },
  default: 1,
  ui: noUi,
};

// The reply given, hello unless given, whose head block's class names the board
// options given for its UI module, as R names those that `new_block_class()`
// takes in `options`: each as a record of its package and its id, as JSON
// holds it.
function headReading(ids: readonly OptionId[], reply: HelloReply = hello): HelloReply {
  const entry = reply.block_registry.find((found) => found.package === head.package && found.id === head.id) ?? head;
  const options = ids.map((id) => ({ package: id.package, id: id.id }));
  return { ...reply, block_registry: replacing(reply.block_registry, { ...entry, options }) };
}

// A UI module that keeps each host it is mounted with and its element and
// signal, draws the block's n, and counts its cleanups.
function recorder() {
  const mounts: { host: BlockHost; el: HTMLElement; signal: AbortSignal; context: BlockContext }[] = [];
  let cleanups = 0;
  const mod: BlockModule = {
    render({ el, host, signal }) {
      mounts.push({ host, el, signal, context: host.context() });
      el.textContent = `n = ${JSON.stringify(host.state().n)}`;
      return () => {
        cleanups++;
      };
    },
  };
  return {
    exports: { api: 1, default: mod },
    mounts,
    cleanups: () => cleanups,
    host(i = 0): BlockHost {
      const mounted = mounts[i];
      if (mounted === undefined) throw new Error(`The module has no mount ${String(i)}.`);
      return mounted.host;
    },
  };
}

interface Setup {
  r: PlayedR;
  store: Store;
  scheduler: Scheduler;
  mounts: Mounts;
  imported: string[];
  sheets: string[];
  // What the mounts handed on of each of R's replies to a request.
  replies: Parameters<Replied>[];
  // The notifications that modules raised through their hosts, while they
  // hold.
  notified: { module: SourceModule; notification: Raised }[];
  // Each of core's notifications that the mounts raised, while it holds.
  raised: Omit<Notification, "id">[];
  // Ends what core runs for the board, as core does as another board opens,
  // and opens the board of the reply given in a new store with new mounts, on
  // the same R and the same loader, as core starts again.
  readonly next: (reply?: HelloReply) => Promise<Setup>;
}

async function setup(
  modules: Readonly<Record<string, unknown>> = {},
  {
    reply = hello,
    options = [],
    offered = {},
  }: {
    reply?: HelloReply;
    options?: readonly Option[];
    offered?: Readonly<Record<string, Readonly<Record<string, Source>>>>;
  } = {},
): Promise<Setup> {
  const r = playR();
  r.connect();
  const imported: string[] = [];
  const sheets: string[] = [];
  const loader = createLoader({
    importer(url) {
      imported.push(url);
      return Object.hasOwn(modules, url)
        ? Promise.resolve(modules[url])
        : Promise.reject(new TypeError(`Failed to fetch dynamically imported module: ${url}`));
    },
    stylesheet(url) {
      sheets.push(url);
      return Promise.resolve();
    },
    modules: () => offered,
  });
  const page = counter();

  async function open(given: HelloReply): Promise<Setup> {
    const controller = new AbortController();
    const { signal } = controller;
    const store = createStore({ hello: given, signal });
    for (const option of [...coreOptions, ...options]) store.options.register(option);
    await store.open();
    const commands = createCommands(store, { signal });
    const scheduler = createScheduler({ store, client: r.client, nextRevision: page, signal });
    scheduler.start();
    const replies: Parameters<Replied>[] = [];
    const notified: { module: SourceModule; notification: Raised }[] = [];
    const raised: Omit<Notification, "id">[] = [];
    const mounts = createMounts({
      core: noCore,
      store,
      commands,
      scheduler,
      loader,
      signal,
      raise: (notification) => {
        raised.push(notification);
        return () => {
          const at = raised.indexOf(notification);
          if (at >= 0) raised.splice(at, 1);
        };
      },
      replied: (...args) => {
        replies.push(handedOn(...args));
      },
      notify: (module, notification) => {
        const given = { module, notification };
        notified.push(given);
        return () => {
          const at = notified.indexOf(given);
          if (at >= 0) notified.splice(at, 1);
        };
      },
    });
    return {
      r,
      store,
      scheduler,
      mounts,
      imported,
      sheets,
      replies,
      notified,
      raised,
      next: (after = hello) => {
        controller.abort();
        return open(after);
      },
    };
  }

  return open(reply);
}

// Core's notification that a module of block b's class cannot draw.
function cannotDraw(message: string): Omit<Notification, "id"> {
  return {
    severity: "error",
    message,
    source: { kind: "core", code: "module_failed", module: { object: { block: "b" }, package: "blockr.core" } },
    about: { block: "b" },
  };
}

// The codes of core's notifications that the mounts raised, in order, each
// with the board object that it concerns.
function raisedCodes(raised: readonly Omit<Notification, "id">[]): [string, unknown][] {
  return raised.map((notification) => [notification.source.kind === "core" ? notification.source.code : "", notification.about]);
}

// Lets the time pass, running the scheduler's passes, the replies that are due
// and whatever waits on them.
async function tick(ms = 0): Promise<void> {
  await vi.advanceTimersByTimeAsync(ms);
}

// Answers every evaluation that waits on R with ok, until none waits.
async function evaluateAll(r: PlayedR): Promise<void> {
  await tick();
  for (let i = 0; i < 20 && r.pending().length > 0; i++) {
    for (const request of r.pending()) r.evaluated(request);
    await tick();
  }
}

// The requests of block classes that R has been sent.
function requests(r: PlayedR): BlockClassRequest[] {
  return r.asked("request") as BlockClassRequest[];
}

function lastRequest(r: PlayedR): BlockClassRequest {
  const request = requests(r).at(-1);
  if (request === undefined) throw new Error("R has been sent no request.");
  return request;
}

function blockRevision(scheduler: Scheduler, id: BlockId): number {
  const status = scheduler.status(id);
  if (status === undefined) throw new Error(`Block "${id}" has no status.`);
  return status.revision;
}

const failure: Condition = {
  severity: "error",
  class: ["simpleError", "error", "condition"],
  phase: "request",
  message: "object 'Species' not found",
};

beforeEach(() => {
  vi.useFakeTimers();
});

afterEach(() => {
  vi.useRealTimers();
});

describe("loading", () => {
  test("imports a module and its stylesheet once, however many blocks and mounts use it", async () => {
    const ui = recorder();
    const { store, mounts, imported, sheets } = await setup({ [HEAD]: ui.exports });
    store.apply({ blocks: { add: { g: { registry_id: HEAD_ID, state: { n: 3, direction: "head" }, name: "Head", locked: null } } } });

    const els = [document.createElement("div"), document.createElement("div"), document.createElement("div")];
    mounts.mountBlock(els[0] as HTMLElement, "b");
    mounts.mountBlock(els[1] as HTMLElement, "b");
    mounts.mountBlock(els[2] as HTMLElement, "g");
    await tick();

    expect(imported).toEqual([HEAD]);
    expect(sheets).toEqual([HEAD_CSS]);
    expect(els.map((el) => el.textContent)).toEqual(["n = 6", "n = 6", "n = 3"]);
    expect(ui.mounts.map(({ host }) => [host.block, host.class])).toEqual([
      ["b", HEAD_ID],
      ["b", HEAD_ID],
      ["g", HEAD_ID],
    ]);
  });

  test.each([
    ["declares another major", { api: 2, default: recorder().exports.default }, "of blockr.core was built against major 2 of core's JS API, where core's is 1."],
    ["declares no major", { default: recorder().exports.default }, "of blockr.core declares no major of core's JS API"],
    ["has no render()", { api: 1, default: {} }, "of blockr.core has no default export with a render() function."],
    ["throws in render()", { api: 1, default: { render: () => { throw new Error("boom"); } } }, "of blockr.core failed in render(): boom"],
    ["rejects in render()", { api: 1, default: { render: () => Promise.reject(new Error("later")) } }, "of blockr.core failed in render(): later"],
  ])("leaves the element empty, and raises a notification that names the module and its package, where the module %s", async (_, exports, message) => {
    const reported = logged();
    const { mounts, scheduler, r, raised } = await setup({ [HEAD]: exports, [MERGE]: recorder().exports });
    const el = document.createElement("div");
    const other = document.createElement("div");
    mounts.mountBlock(el, "b");
    mounts.mountBlock(other, "c");
    scheduler.demand("test", ["b"]);
    await evaluateAll(r);
    reported.restore();

    expect(el.textContent).toBe("");
    expect(raised).toEqual([cannotDraw(expect.stringContaining(`The module blockr.core/head-block.js ${message}`) as string)]);
    expect(reported.errors().filter((line) => line.error instanceof ModuleError)).toHaveLength(1);
    // The rest of the page, the block's evaluation included, carries on.
    expect(other.textContent).toBe("n = undefined");
    expect(scheduler.status("b")?.status).toBe("ready");
  });

  test("raises why the module fails to load, as every later mount of it does too, and leaves each element empty", async () => {
    const reported = logged();
    const { mounts, imported, raised } = await setup();
    const els = [document.createElement("div"), document.createElement("div")];
    mounts.mountBlock(els[0] as HTMLElement, "b");
    await tick();
    mounts.mountBlock(els[1] as HTMLElement, "b");
    await tick();
    reported.restore();

    expect(imported).toEqual([HEAD]);
    for (const el of els) expect(el.textContent).toBe("");
    const why = cannotDraw(
      "The module blockr.core/head-block.js of blockr.core failed to load: Failed to fetch dynamically imported module: blockr.core/head-block.js?v=9a41f2c7",
    );
    expect(raised).toEqual([why, why]);
  });

  test("throws for a block that the board lacks", async () => {
    const { mounts } = await setup();
    expect(() => mounts.mountBlock(document.createElement("div"), "z")).toThrow('The board holds no block "z" to mount.');
  });

  test("gives the module the ids that core gives, through the host's id()", async () => {
    const ui = recorder();
    const { mounts } = await setup({ [HEAD]: ui.exports });
    mounts.mountBlock(document.createElement("div"), "b");
    await tick();

    expect(ui.host().id("blockr.dplyr", "filter")).toBe(interned("blockr.dplyr", "filter"));
    expect(ui.host().id(null, "local_block")).toBe(interned(null, "local_block"));
    expect(() => ui.host().id("", "filter")).toThrow(TypeError);
  });

  test("gives the module the CoreApi of the board through the host's core", async () => {
    const ui = recorder();
    const { mounts } = await setup({ [HEAD]: ui.exports });
    mounts.mountBlock(document.createElement("div"), "b");
    mounts.mountBlock(document.createElement("div"), "b");
    await tick();

    expect(ui.host(0).core).toBe(noCore());
    expect(ui.host(1).core).toBe(noCore());
  });

  test("resolves a module that another package offers, by its id, through the host", async () => {
    const ui = recorder();
    const filter = { api: 1, filter: "blockr.dplyr's" };
    const { mounts, imported, sheets } = await setup(
      { [HEAD]: ui.exports, "blockr.dplyr/filter.js?v=1": filter },
      { offered: { "blockr.dplyr": { filter: { module: "blockr.dplyr/filter.js?v=1", css: "blockr.dplyr/filter.css?v=2" } } } },
    );
    mounts.mountBlock(document.createElement("div"), "b");
    await tick();

    await expect(ui.host().module(interned("blockr.dplyr", "filter"))).resolves.toBe(filter);
    await expect(ui.host().module(interned("blockr.dplyr", "filter"))).resolves.toBe(filter);
    await expect(ui.host().module(interned("blockr.dplyr", "select"))).rejects.toThrow('blockr.dplyr offers no module "select".');
    expect(imported).toEqual([HEAD, "blockr.dplyr/filter.js?v=1"]);
    expect(sheets).toEqual([HEAD_CSS, "blockr.dplyr/filter.css?v=2"]);
  });
});

describe("board options", () => {
  test("come onto the board as the module of a class that names them loads, each with its default where the board lacks it", async () => {
    const ui = recorder();
    const { store, mounts } = await setup({ [HEAD]: ui.exports }, { reply: headReading([ZOOM, N_ROWS]), options: [zoom] });
    store.apply({ options: { set: [{ id: N_ROWS, value: 25 }] } });

    mounts.mountBlock(document.createElement("div"), "b");
    await tick();

    expect(store.board().options).toMatchObject({ "blockr.test": { zoom: 1 }, "blockr.core": { n_rows: 25 } });
    // The module renders once the board holds them.
    const context = ui.mounts[0]?.context;
    expect([context?.option(ZOOM), context?.option(N_ROWS)]).toEqual([1, 25]);
    // A module in plain JS may name a board option by a record of its package
    // and its id, which core's table does not hold.
    expect(context?.option({ package: "blockr.test", id: "zoom" } as OptionId)).toBe(1);
    // Undo leaves them on the board, since a step that sets only board option
    // values is no undo step.
    store.undo();
    store.undo("blockr.core");
    expect(store.board().options).toMatchObject({ "blockr.test": { zoom: 1 }, "blockr.core": { n_rows: 25 } });
    expect([store.canUndo(), store.canUndo("blockr.core")]).toEqual([false, false]);
  });

  test("take a default that is a function, which the mounts that add it at once call once", async () => {
    const ui = recorder();
    const reply = headReading([ZOOM]);
    let calls = 0;
    const lazy: Option = {
      ...zoom,
      default: () => {
        calls++;
        return Promise.resolve(2);
      },
    };
    const s = await setup({ [HEAD]: ui.exports }, { reply, options: [lazy] });

    s.mounts.mountBlock(document.createElement("div"), "b");
    s.mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    expect(nestedValue(s.store.board().options, ZOOM)).toBe(2);

    expect(calls).toBe(1);

    // A board that opens later lacks it, and gets it as a page that starts
    // with that board would.
    const next = await s.next(reply);
    next.mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    expect(nestedValue(next.store.board().options, ZOOM)).toBe(2);
    expect(calls).toBe(2);
  });

  test("whose default resolves once another board opened land on neither board", async () => {
    const ui = recorder();
    const reply = headReading([ZOOM]);
    const pending: ((value: number) => void)[] = [];
    const lazy: Option = { ...zoom, default: () => new Promise((done) => pending.push(done)) };
    const s = await setup({ [HEAD]: ui.exports }, { reply, options: [lazy] });

    s.mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    const next = await s.next(reply);
    pending[0]?.(2);
    await tick();
    expect(nestedValue(s.store.board().options, ZOOM)).toBeUndefined();
    expect(nestedValue(next.store.board().options, ZOOM)).toBeUndefined();
    expect(ui.mounts).toHaveLength(0);

    next.mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    pending[1]?.(3);
    await tick();
    expect(nestedValue(next.store.board().options, ZOOM)).toBe(3);
  });

  test("keep a value set while the default resolves", async () => {
    const ui = recorder();
    let resolve: (value: number) => void = () => undefined;
    const lazy: Option = { ...zoom, default: () => new Promise((done) => (resolve = done)) };
    const { store, mounts } = await setup({ [HEAD]: ui.exports }, { reply: headReading([ZOOM]), options: [lazy] });

    mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    store.apply({ options: { set: [{ id: ZOOM, value: 3 }] } });
    resolve(2);
    await tick();

    expect(nestedValue(store.board().options, ZOOM)).toBe(3);
  });

  test("come onto the board again once a delta removes them, while the module of a class that names them is mounted", async () => {
    const ui = recorder();
    const { store, mounts } = await setup({ [HEAD]: ui.exports }, { reply: headReading([ZOOM]), options: [zoom] });
    store.apply({ options: { set: [{ id: ZOOM, value: 5 }] } });
    const unmount = mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    const host = ui.host();
    expect(host.context().option(ZOOM)).toBe(5);

    store.apply({ options: { unset: [ZOOM] } });
    await tick();
    expect(nestedValue(store.board().options, ZOOM)).toBe(1);
    expect(host.context().option(ZOOM)).toBe(1);

    // Once the module is unmounted, nothing adds it again.
    unmount();
    await tick();
    store.apply({ options: { unset: [ZOOM] } });
    await tick();
    expect(nestedValue(store.board().options, ZOOM)).toBeUndefined();
  });

  test("whose default fails or does not go onto the board leave the block's element empty, in place of the module, and raise why about each board option, and that the module cannot draw about the block", async () => {
    const reported = logged();
    const ui = recorder();
    const broken: Option = { ...zoom, id: BROKEN, default: () => Promise.reject(new Error("No zoom today.")) };
    const unfit: Option = { ...zoom, id: UNFIT, default: () => Promise.resolve("big") };
    const { store, mounts, scheduler, r, raised } = await setup(
      { [HEAD]: ui.exports },
      { reply: headReading([BROKEN, UNFIT, ZOOM]), options: [zoom, broken, unfit] },
    );
    const els = [document.createElement("div"), document.createElement("div")];
    for (const el of els) mounts.mountBlock(el, "b");
    scheduler.demand("test", ["b"]);
    await evaluateAll(r);
    reported.restore();

    const what = 'which the UI module of block class "head_block of blockr.core" requires';
    const failed = `The default of the board option "broken of blockr.test", ${what}, failed: No zoom today.`;
    const refused = `The default of the board option "unfit of blockr.test", ${what}, did not go onto the board: `;
    for (const el of els) expect(el.textContent).toBe("");
    const lacking = cannotDraw(
      'Without the board options "broken of blockr.test" and "unfit of blockr.test", the UI module of block class "head_block of blockr.core" cannot draw.',
    );
    expect(raisedCodes(raised)).toEqual([
      ["board_option_failed", { option: BROKEN }],
      ["board_option_failed", { option: UNFIT }],
      ["module_failed", { block: "b" }],
      ["module_failed", { block: "b" }],
    ]);
    expect(raised.slice(2)).toEqual([lacking, lacking]);
    // Each is reported once, however many mounts require it.
    expect(reported.errors().map((line) => line.message)).toEqual([failed, expect.stringMatching(new RegExp(`^${refused}`))]);
    expect(ui.mounts).toHaveLength(0);
    expect(store.board().options).toMatchObject({ "blockr.test": { zoom: 1 } });
    expect(nestedValue(store.board().options, UNFIT)).toBeUndefined();
    // The block still evaluates.
    expect(scheduler.status("b")?.status).toBe("ready");
  });

  test("that no package defines leave the block's element empty, in place of the module, and raise why", async () => {
    const reported = logged();
    const ui = recorder();
    const { mounts, raised } = await setup({ [HEAD]: ui.exports }, { reply: headReading([NOWHERE]) });
    const el = document.createElement("div");
    mounts.mountBlock(el, "b");
    await tick();
    reported.restore();

    const why =
      'The board option "nowhere of blockr.test", which the UI module of block class "head_block of blockr.core" requires, is defined by no package loaded.';
    expect(el.textContent).toBe("");
    expect(raised).toEqual([
      { severity: "error", message: why, source: { kind: "core", code: "board_option_failed" }, about: { option: NOWHERE } },
      cannotDraw('Without the board option "nowhere of blockr.test", the UI module of block class "head_block of blockr.core" cannot draw.'),
    ]);
    expect(reported.errors().map((line) => line.message)).toEqual([why]);
    expect(ui.mounts).toHaveLength(0);
  });

  test("end a module that has drawn once one that its class names does not go onto the board again", async () => {
    const reported = logged();
    const ui = recorder();
    let calls = 0;
    const once: Option = {
      ...zoom,
      default: () => (++calls === 1 ? Promise.resolve(1) : Promise.reject(new Error("No zoom any more."))),
    };
    const { store, mounts, raised } = await setup({ [HEAD]: ui.exports }, { reply: headReading([ZOOM]), options: [once] });
    const el = document.createElement("div");
    mounts.mountBlock(el, "b");
    await tick();
    expect(ui.mounts).toHaveLength(1);

    store.apply({ options: { unset: [ZOOM] } });
    await tick();
    reported.restore();

    const why =
      'The default of the board option "zoom of blockr.test", which the UI module of block class "head_block of blockr.core" requires, failed: No zoom any more.';
    expect(el.textContent).toBe("");
    expect(raisedCodes(raised)).toEqual([
      ["board_option_failed", { option: ZOOM }],
      ["module_failed", { block: "b" }],
    ]);
    expect(raised[1]).toEqual(
      cannotDraw('Without the board option "zoom of blockr.test", the UI module of block class "head_block of blockr.core" cannot draw.'),
    );
    expect(ui.cleanups()).toBe(1);
    expect(ui.mounts[0]?.signal.aborted).toBe(true);
    expect(reported.errors().map((line) => line.message)).toEqual([why]);
  });

  test("that a request of the class reads come onto the board too, though the class names none for its module, and the module reads them", async () => {
    const ui = recorder();
    const { store, mounts } = await setup({ [HEAD]: ui.exports }, { reply: headReading([ZOOM], withRequests), options: [zoom] });
    mounts.mountBlock(document.createElement("div"), "b");
    await tick();

    // The request "columns" reads n_rows.
    expect(store.board().options).toMatchObject({ "blockr.test": { zoom: 1 }, "blockr.core": { n_rows: 50 } });
    const context = ui.host().context();
    expect([context.option(ZOOM), context.option(N_ROWS)]).toEqual([1, 50]);
  });

  test("that the class does not read, a misspelled one among them, the module cannot read, which throws naming the class and the board option", async () => {
    const ui = recorder();
    const { mounts } = await setup({ [HEAD]: ui.exports }, { reply: headReading([ZOOM]), options: [zoom] });
    mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    const context = ui.host().context();

    expect(() => context.option(N_ROWS)).toThrow(
      'The block class "head_block of blockr.core" names no board option "n_rows of blockr.core" in R, so its UI module cannot read it.',
    );
    expect(() => context.option(interned("blockr.test", "zom"))).toThrow(
      'The block class "head_block of blockr.core" names no board option "zom of blockr.test" in R, so its UI module cannot read it.',
    );
    // A board option of another package of the same id is another board
    // option.
    expect(() => context.option(interned("blockr.core", "zoom"))).toThrow(
      'The block class "head_block of blockr.core" names no board option "zoom of blockr.core" in R, so its UI module cannot read it.',
    );
    // A module in plain JS may name it by its id alone, which names no
    // package.
    expect(() => context.option("zoom" as unknown as OptionId)).toThrow(
      'option() names a board option by its id, as core.id("blockr.core", "n_rows") gives it, not by "zoom".',
    );
  });

  test("that a module reads are those of the class of each block that it mounts for", async () => {
    const ui = recorder();
    // The merge block's class has the head block's module draw it too.
    const merge = registryEntry("blockr.core", "merge_block");
    const reply: HelloReply = {
      ...withRequests,
      block_registry: replacing(withRequests.block_registry, { ...merge, module: HEAD }),
    };
    const { mounts } = await setup({ [HEAD]: ui.exports }, { reply });
    mounts.mountBlock(document.createElement("div"), "b");
    mounts.mountBlock(document.createElement("div"), "c");
    await tick();

    const hostOf = (block: string): BlockHost | undefined => ui.mounts.find(({ host }) => host.block === block)?.host;
    expect(hostOf("b")?.context().option(N_ROWS)).toBe(50);
    expect(() => hostOf("c")?.context().option(N_ROWS)).toThrow(
      'The block class "merge_block of blockr.core" names no board option "n_rows of blockr.core" in R, so its UI module cannot read it.',
    );
  });
});

describe("the host", () => {
  test("gives the block's state and context, the same objects until it announces a change", async () => {
    const ui = recorder();
    const { mounts, scheduler } = await setup({ [HEAD]: ui.exports }, { reply: headReading([N_ROWS]) });
    mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    const host = ui.host();

    expect(host.state()).toEqual({ n: 6, direction: "head" });
    expect(host.state()).toBe(host.state());
    expect(host.context()).toBe(host.context());
    expect(host.context()).toMatchObject({
      name: "Head",
      status: scheduler.status("b"),
      inputs: [{ input: "data", revision: blockRevision(scheduler, "a") }],
    });
    expect(Object.keys(host.context())).toEqual(["name", "status", "inputs", "option"]);
    expect(host.context().option(N_ROWS)).toBe(50);
  });

  test("announces a change it did not make, the state before the context", async () => {
    const ui = recorder();
    const { store, mounts } = await setup({ [HEAD]: ui.exports });
    mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    const host = ui.host();
    const heard: string[] = [];
    host.on("state", () => heard.push(`state ${JSON.stringify(host.state())}`));
    host.on("context", () => heard.push(`context ${String(host.context().status.revision)}`));
    const revision = host.context().status.revision;

    store.apply({ blocks: { mod: { b: { state: { n: 10 } } } } }, "assistant");

    expect(heard).toEqual([
      'state {"n":10,"direction":"head"}',
      `context ${String(host.context().status.revision)}`,
    ]);
    expect(host.context().status.revision).toBeGreaterThan(revision);
  });

  test("announces a new status from R, a new revision of an input, a new name and a new value of a board option that the class reads", async () => {
    const ui = recorder();
    const { r, store, scheduler, mounts } = await setup({ [HEAD]: ui.exports }, { reply: headReading([N_ROWS]) });
    mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    const host = ui.host();
    const contexts: BlockContext[] = [];
    host.on("context", () => contexts.push(host.context()));
    host.on("state", () => {
      throw new Error("The state did not change.");
    });

    scheduler.demand("test", ["b"]);
    await evaluateAll(r);
    expect(contexts.at(-1)?.status.status).toBe("ready");

    scheduler.invalidate("a");
    expect(contexts.at(-1)?.inputs).toEqual([{ input: "data", revision: blockRevision(scheduler, "a") }]);

    store.apply({ blocks: { mod: { b: { name: "First rows" } } } });
    expect(contexts.at(-1)?.name).toBe("First rows");

    store.apply({ options: { set: [{ id: N_ROWS, value: 10 }] } });
    expect(contexts.at(-1)?.option(N_ROWS)).toBe(10);

    // A board option that the class does not read is no news to the module.
    const heard = contexts.length;
    store.apply({ options: { set: [{ id: interned("blockr.core", "dark_mode"), value: "dark" }] } });
    expect(contexts).toHaveLength(heard);
  });

  test("submits through core's command, as one step of the user, and announces it before submit() resolves", async () => {
    const ui = recorder();
    const { store, mounts } = await setup({ [HEAD]: ui.exports });
    mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    const host = ui.host();
    const heard: unknown[] = [];
    host.on("state", () => heard.push(host.state()));

    const submitted = host.submit({ n: 10 });
    expect(heard).toEqual([{ n: 10, direction: "head" }]);
    await submitted;

    expect(store.board().blocks.b?.state).toEqual({ n: 10, direction: "head" });
    store.undo();
    expect(store.board().blocks.b?.state).toEqual({ n: 6, direction: "head" });
  });

  test("unsets a state arg that a submit gives as undefined, through core's command, as one step of the user", async () => {
    const ui = recorder();
    const { store, mounts } = await setup({ [HEAD]: recorder().exports, [MERGE]: ui.exports });
    mounts.mountBlock(document.createElement("div"), "c");
    await tick();
    const host = ui.host();
    await host.submit({ by: ["Time"] });
    const set = store.board().blocks.c?.state;

    await host.submit({ by: undefined });

    expect(Object.hasOwn(store.board().blocks.c?.state ?? {}, "by")).toBe(false);
    store.undo();
    expect(store.board().blocks.c?.state).toEqual(set);
  });

  test("rejects a submit with what refused it", async () => {
    const ui = recorder();
    const { mounts } = await setup({ [HEAD]: ui.exports });
    mounts.mountBlock(document.createElement("div"), "b");
    await tick();

    const refused = ui.host().submit({ n: -1 });
    await expect(refused).rejects.toBeInstanceOf(CommandError);
    await expect(refused).rejects.toThrow('The state of block "b" fails its schema at /n');
  });

  test("of each mount of one block is its own, and each hears every change", async () => {
    const ui = recorder();
    const { mounts } = await setup({ [HEAD]: ui.exports });
    const els = [document.createElement("div"), document.createElement("div")];
    mounts.mountBlock(els[0] as HTMLElement, "b");
    mounts.mountBlock(els[1] as HTMLElement, "b");
    await tick();
    const [one, two] = [ui.host(0), ui.host(1)];
    expect(one).not.toBe(two);
    const heard: string[] = [];
    one.on("state", () => heard.push("one"));
    two.on("state", () => heard.push("two"));

    await one.submit({ n: 2 });

    expect(heard).toEqual(["one", "two"]);
    expect(two.state()).toEqual({ n: 2, direction: "head" });
  });

  test("runs a one-time evaluation of its block with parameters, which rejects where the block reads waiting", async () => {
    const ui = recorder();
    const { r, store, mounts } = await setup({ [HEAD]: ui.exports });
    mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    const host = ui.host();

    const saved = host.evaluate({ save: true });
    await evaluateAll(r);
    expect(r.evaluations().find((request) => request.block === "b")?.params).toEqual({ save: true });
    await expect(saved).resolves.toMatchObject({ status: "ready" });

    store.apply({ links: { rm: ["ab"] } });
    await expect(host.evaluate({ save: true })).rejects.toThrow(
      'Block "b" is waiting for its input "data" to be linked. Its evaluation with parameters is not sent.',
    );
    await expect(host.evaluate(undefined as unknown as Record<string, never>)).rejects.toThrow(TypeError);
  });
});

describe("a mount", () => {
  test("raises what the module gives its host's notify(), naming the block's UI module, with the package of its class, until the mount ends", async () => {
    const ui = recorder();
    const { mounts, notified, store } = await setup({ [HEAD]: ui.exports });
    const cleanup = mounts.mountBlock(document.createElement("div"), "b");
    mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    const given: Raised = { severity: "warning", code: "few_rows", message: "Few rows.", about: { block: "a" } };
    const withdraw = ui.host(0).notify(given);
    ui.host(1).notify({ ...given, code: "other" });
    expect(notified).toEqual([
      { module: { object: { block: "b" }, package: "blockr.core" }, notification: given },
      { module: { object: { block: "b" }, package: "blockr.core" }, notification: { ...given, code: "other" } },
    ]);
    withdraw();
    expect(notified.map((n) => n.notification.code)).toEqual(["other"]);
    expect(() => ui.host(0).notify({ ...given, message: 1 } as unknown as Raised)).toThrow(
      "The message of a notification is a string, not 1.",
    );

    // The first mount ends, and the second as its block leaves the board.
    ui.host(0).notify(given);
    cleanup();
    await tick();
    expect(notified.map((n) => n.notification.code)).toEqual(["other"]);
    ui.host(0).notify(given);
    store.apply({ blocks: { rm: ["b"] } });
    expect(notified).toEqual([]);
  });

  test("logs what the module gives its host's log, naming the package of its class, also once the mount has ended", async () => {
    const ui = recorder();
    const { mounts } = await setup({ [HEAD]: ui.exports });
    const cleanup = mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    const reported = logged();
    ui.host(0).log.info("Few rows.", { "blockr.block.id": "b" });
    cleanup();
    ui.host(0).log.warn("Late.");
    reported.restore();
    expect(reported.lines().map(({ level, package: pkg, message, attributes }) => ({ level, package: pkg, message, attributes }))).toEqual([
      { level: "info", package: "blockr.core", message: "Few rows.", attributes: { "blockr.block.id": "b" } },
      { level: "warn", package: "blockr.core", message: "Late.", attributes: {} },
    ]);
  });

  test("starts once the work in which the frontend called mountBlock() is done, and not at all where the frontend calls the cleanup within that work", async () => {
    const ui = recorder();
    const { mounts, imported } = await setup({ [HEAD]: ui.exports });
    const el = document.createElement("div");

    mounts.mountBlock(el, "b")();
    mounts.mountBlock(el, "b");
    expect(imported).toEqual([]);
    await tick();

    expect(imported).toEqual([HEAD]);
    expect(ui.mounts.map((mounted) => mounted.el)).toEqual([el]);
    expect(el.textContent).toBe("n = 6");
  });

  test("mounts nothing where its block leaves the board, or another board opens, within the work in which the frontend called mountBlock()", async () => {
    const ui = recorder();
    const s = await setup({ [HEAD]: ui.exports });

    s.mounts.mountBlock(document.createElement("div"), "b");
    s.store.apply({ blocks: { rm: ["b"] } });
    await tick();
    s.store.undo();
    s.mounts.mountBlock(document.createElement("div"), "b");
    await s.next();
    await tick();

    expect(s.imported).toEqual([]);
    expect(ui.mounts).toHaveLength(0);
  });

  test("ends once the work in which the frontend called its cleanup is done: it aborts the signal, runs the module's cleanup and empties the element", async () => {
    const ui = recorder();
    const { mounts } = await setup({ [HEAD]: ui.exports });
    const el = document.createElement("div");
    const cleanup = mounts.mountBlock(el, "b");
    await tick();

    cleanup();
    cleanup();
    expect(ui.mounts[0]?.signal.aborted).toBe(false);
    expect(el.textContent).toBe("n = 6");
    await tick();

    expect(ui.mounts[0]?.signal.aborted).toBe(true);
    expect(ui.cleanups()).toBe(1);
    expect(el.childNodes).toHaveLength(0);
  });

  test("lets a module submit an edit still pending as it unmounts", async () => {
    const pending: BlockModule = {
      render({ host, signal }) {
        signal.addEventListener("abort", () => {
          void host.submit({ n: 7 });
        });
        return undefined;
      },
    };
    const { store, mounts } = await setup({ [HEAD]: { api: 1, default: pending } });
    const cleanup = mounts.mountBlock(document.createElement("div"), "b");
    await tick();

    cleanup();
    await tick();

    expect(store.board().blocks.b?.state.n).toBe(7);
  });

  test("runs at once the cleanup that render() resolves with after the mount ended", async () => {
    let cleaned = false;
    let finish: () => void = () => undefined;
    const late: BlockModule = {
      render: () =>
        new Promise((resolve) => {
          finish = () => {
            resolve(() => {
              cleaned = true;
            });
          };
        }),
    };
    const { mounts } = await setup({ [HEAD]: { api: 1, default: late } });
    const cleanup = mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    cleanup();
    finish();
    await tick();

    expect(cleaned).toBe(true);
  });

  test("ends once another board opens, after which submit() and evaluate() reject and core mounts nothing more", async () => {
    const ui = recorder();
    const s = await setup({ [HEAD]: ui.exports });
    const { store, mounts } = s;
    const el = document.createElement("div");
    mounts.mountBlock(el, "b");
    await tick();
    const host = ui.host();
    const heard: string[] = [];
    host.on("state", () => heard.push("state"));
    host.on("context", () => heard.push("context"));

    await s.next();

    expect(ui.mounts[0]?.signal.aborted).toBe(true);
    expect(ui.cleanups()).toBe(1);
    expect(el.childNodes).toHaveLength(0);
    expect(heard).toEqual([]);
    await expect(host.submit({ n: 2 })).rejects.toThrow(
      'Another board opened, so the host of block "b" no longer changes it.',
    );
    await expect(host.evaluate({ save: true })).rejects.toThrow("Another board opened");
    expect(store.board().blocks.b?.state.n).toBe(6);
    expect(() => mounts.mountBlock(document.createElement("div"), "b")).toThrow(
      "Another board opened, so core mounts nothing more of the board before.",
    );
  });

  test("ends once its block leaves the board, after which submit() rejects, though undo brings the block back", async () => {
    const ui = recorder();
    const { store, mounts } = await setup({ [HEAD]: ui.exports });
    mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    const host = ui.host();

    store.apply({ blocks: { rm: ["b"] } });
    expect(ui.mounts[0]?.signal.aborted).toBe(true);
    store.undo();

    await expect(host.submit({ n: 2 })).rejects.toThrow('Block "b" left the board, so its host no longer changes it.');
    expect(store.board().blocks.b?.state.n).toBe(6);
  });

  test("that the board ends while the module loads never renders", async () => {
    const ui = recorder();
    let load: (exports: unknown) => void = () => undefined;
    const r = playR();
    r.connect();
    const store = createStore({ hello });
    for (const option of coreOptions) store.options.register(option);
    await store.open();
    const scheduler = createScheduler({ store, client: r.client });
    const mounts = createMounts({ core: noCore,
      store,
      commands: createCommands(store),
      scheduler,
      loader: createLoader({ importer: () => new Promise((resolve) => (load = resolve)), stylesheet: () => Promise.resolve() }),
    });
    mounts.mountBlock(document.createElement("div"), "b");
    await tick();

    store.apply({ blocks: { rm: ["b"] } });
    load(ui.exports);
    await tick();

    expect(ui.mounts).toHaveLength(0);
  });
});

describe("a request", () => {
  async function mounted(reply: HelloReply = withRequests) {
    const ui = recorder();
    const all = await setup({ [HEAD]: ui.exports, [UPLOAD]: ui.exports }, { reply });
    all.mounts.mountBlock(document.createElement("div"), "b");
    await tick();
    return { ...all, ui, host: ui.host() };
  }

  test("has the inputs it reads evaluated first, though nothing demands them, and goes to R at their revisions", async () => {
    const { r, scheduler, host } = await mounted();

    const max = host.request("n_max");
    await tick();
    expect(requests(r)).toHaveLength(0);
    expect(r.pending().map((request) => request.block)).toEqual(["a"]);
    await evaluateAll(r);

    expect(lastRequest(r)).toEqual({
      id: lastRequest(r).id,
      kind: "request",
      type: "block_class",
      registry_id: HEAD_ID,
      block: "b",
      name: "n_max",
      args: {},
      reads: [{ input: "data", block: "a", revision: blockRevision(scheduler, "a") }],
    });
    r.reply({ id: lastRequest(r).id, status: "ok", value: [150], conditions: [] });
    await expect(max).resolves.toEqual([150]);
  });

  test("goes under the span that was active as the module called, though it went once its inputs were evaluated", async () => {
    const { r, host } = await mounted();
    const recorded = recordSpans();
    const view = trace.getTracer("blockr.test").startSpan("view");

    const max = context.with(trace.setSpan(context.active(), view), () => host.request("n_max"));
    await tick();
    await evaluateAll(r);
    r.reply({ id: lastRequest(r).id, status: "ok", value: [150], conditions: [] });
    await expect(max).resolves.toEqual([150]);
    view.end();

    const request = recorded.span("request n_max");
    expect(request.parentSpanContext?.spanId).toBe(view.spanContext().spanId);
    expect(request.attributes).toMatchObject({
      "blockr.request.type": "block_class",
      "blockr.block.id": "b",
      "blockr.block.package": "blockr.core",
      "blockr.block.registry_id": "head_block",
    });
    // The evaluation of the input that it reads starts a trace of its own.
    expect(recorded.span("evaluate").parentSpanContext).toBeUndefined();
    recorded.restore();
  });

  test("sends the state args its function names, from args or else from the block's state, its parameters, and the board options it names", async () => {
    const { r, host } = await mounted();

    void host.request("columns", { limit: 10 });
    await evaluateAll(r);
    expect(lastRequest(r)).toMatchObject({ args: { direction: "head", limit: 10 }, options: { "blockr.core": { n_rows: 50 } } });

    void host.request("columns", { direction: "tail" });
    await tick();
    expect(lastRequest(r)).toMatchObject({ args: { direction: "tail" }, options: { "blockr.core": { n_rows: 50 } } });
  });

  test("that reads no inputs goes to R at once", async () => {
    const dataset = recorder();
    const { r, mounts } = await setup({ "blockr.core/dataset-block.js?v=5e0c8b1d": dataset.exports });
    mounts.mountBlock(document.createElement("div"), "a");
    await tick();

    void dataset.host().request("datasets");
    await tick();
    expect(lastRequest(r)).toMatchObject({ name: "datasets", args: { package: "datasets" }, reads: [] });
  });

  test("is answered from what core keeps, by class, name, args, board options and revisions, for every block of the class", async () => {
    const { r, store, host, mounts, ui } = await mounted();
    store.apply({
      blocks: { add: { g: { registry_id: HEAD_ID, state: { n: 3, direction: "head" }, name: "Head", locked: null } } },
      links: { add: { ag: { from: "a", to: "g", input: "data" } } },
    });
    mounts.mountBlock(document.createElement("div"), "g");
    await tick();

    const first = host.request("n_max");
    await evaluateAll(r);
    r.reply({ id: lastRequest(r).id, status: "ok", value: [150], conditions: [] });
    await expect(first).resolves.toEqual([150]);

    await expect(ui.host(1).request("n_max")).resolves.toEqual([150]);
    await expect(host.request("n_max")).resolves.toEqual([150]);
    expect(requests(r)).toHaveLength(1);

    // The same request with other args goes to R.
    void host.request("columns");
    void host.request("columns", { direction: "tail" });
    await evaluateAll(r);
    expect(requests(r)).toHaveLength(3);
  });

  test("merges with an identical one in flight", async () => {
    const { r, host } = await mounted();

    const one = host.request("n_max");
    const two = host.request("n_max");
    await evaluateAll(r);
    expect(requests(r)).toHaveLength(1);
    r.reply({ id: lastRequest(r).id, status: "ok", value: [150], conditions: [] });

    await expect(Promise.all([one, two])).resolves.toEqual([[150], [150]]);
  });

  test("goes to R again once the revisions it read are superseded", async () => {
    const { r, scheduler, host } = await mounted();
    const first = host.request("n_max");
    await evaluateAll(r);
    r.reply({ id: lastRequest(r).id, status: "ok", value: [150], conditions: [] });
    await first;

    scheduler.invalidate("a");
    const second = host.request("n_max");
    await evaluateAll(r);
    expect(requests(r)).toHaveLength(2);
    expect(lastRequest(r).reads).toEqual([{ input: "data", block: "a", revision: blockRevision(scheduler, "a") }]);
    r.reply({ id: lastRequest(r).id, status: "ok", value: [120], conditions: [] });
    await expect(second).resolves.toEqual([120]);
  });

  test("of a volatile request merges in flight, but nothing of it is kept", async () => {
    const { r, host } = await mounted();

    const one = host.request("listing");
    const two = host.request("listing");
    await tick();
    expect(requests(r)).toHaveLength(1);
    r.reply({ id: lastRequest(r).id, status: "ok", value: ["a.csv"], conditions: [] });
    await expect(Promise.all([one, two])).resolves.toEqual([["a.csv"], ["a.csv"]]);

    void host.request("listing");
    await tick();
    expect(requests(r)).toHaveLength(2);
  });

  test("of an action runs once per call, with the file it sends, and is neither kept nor merged", async () => {
    const json = hello.board;
    const reply: HelloReply = {
      ...hello,
      board: {
        ...json,
        board: {
          ...json.board,
          blocks: {
            ...json.board.blocks,
            u: { registry_id: { package: "blockr.core", id: "upload_block" }, version: 1, state: {}, name: "Upload", locked: null },
          },
        },
      },
    };
    const ui = recorder();
    const { r, mounts } = await setup({ [UPLOAD]: ui.exports }, { reply });
    mounts.mountBlock(document.createElement("div"), "u");
    await tick();
    const file = new File(["a,b\n1,2\n"], "sales.csv", { type: "text/csv" });

    const one = ui.host().request("upload", {}, { file });
    const two = ui.host().request("upload", {}, { file });
    await tick();

    expect(requests(r).map((request) => request.body)).toEqual([
      { type: "text/csv", name: "sales.csv" },
      { type: "text/csv", name: "sales.csv" },
    ]);
    for (const request of requests(r)) r.reply({ id: request.id, status: "ok", value: ["uploads/sales.csv"], conditions: [] });
    await expect(Promise.all([one, two])).resolves.toEqual([["uploads/sales.csv"], ["uploads/sales.csv"]]);
  });

  test("sends no file with a request whose new_block_request() names no argument for one", async () => {
    const { r, host } = await mounted();
    const file = new File(["a,b\n1,2\n"], "sales.csv", { type: "text/csv" });

    await expect(host.request("listing", {}, { file })).rejects.toThrow(
      'The request "listing" of the block class "head_block of blockr.core" takes no file, since its new_block_request() names no argument for one.',
    );
    await tick();
    expect(requests(r)).toHaveLength(0);
  });

  test("resolves a download with the File that the reply names", async () => {
    const { r, host } = await mounted();
    const file = new File(["report"], "report.pptx", { type: "application/vnd.ms-powerpoint" });

    const download = host.request("listing");
    await tick();
    r.reply({ id: lastRequest(r).id, status: "ok", body: { type: file.type, name: file.name }, conditions: [] }, file);

    await expect(download).resolves.toBe(file);
  });

  test("calls progress for each note R sends", async () => {
    const { r, host } = await mounted();
    const notes: unknown[] = [];

    const listing = host.request("listing", {}, { progress: (note) => notes.push(note) });
    await tick();
    r.note(lastRequest(r).id, { value: 0.5, message: "Listing" });
    r.reply({ id: lastRequest(r).id, status: "ok", value: [], conditions: [] });
    await listing;

    expect(notes).toEqual([{ value: 0.5, message: "Listing" }]);
  });

  test("rejects with the reply's status and conditions", async () => {
    const { r, host } = await mounted();

    const listing = host.request("listing");
    await tick();
    r.reply({ id: lastRequest(r).id, status: "error", conditions: [failure] });

    await expect(listing).rejects.toBeInstanceOf(RequestError);
    await expect(listing).rejects.toMatchObject({
      status: "error",
      conditions: [failure],
      message: `R replied error to the request "listing" of block "b".\n- ${failure.message}`,
    });
  });

  test("hands on each of R's replies as its latest to a request of the block of its name, with its conditions, of an error as of an ok", async () => {
    const { r, host, replies } = await mounted();
    const warning = { severity: "warning" as const, class: ["simpleWarning", "warning", "condition"], phase: "request" as const, message: "NAs introduced by coercion" };

    const failing = host.request("listing");
    await tick();
    r.reply({ id: lastRequest(r).id, status: "error", conditions: [failure] });
    await expect(failing).rejects.toBeInstanceOf(RequestError);
    const listing = host.request("listing");
    await tick();
    r.reply({ id: lastRequest(r).id, status: "ok", value: [], conditions: [warning] });
    await listing;

    expect(replies).toEqual([
      [{ object: { block: "b" }, package: "blockr.core" }, { type: "block_class", name: "listing" }, [failure]],
      [{ object: { block: "b" }, package: "blockr.core" }, { type: "block_class", name: "listing" }, [warning]],
    ]);
  });

  test("rejects with each block it reads that could not be evaluated, its status and the input it feeds, and does not go to R", async () => {
    const { r, host } = await mounted();

    const max = host.request("n_max");
    const rejected = expect(max).rejects.toMatchObject({
      status: null,
      notReady: [{ block: "a", status: { status: "failed", conditions: [failure] }, input: "data" }],
      unlinked: [],
      message: 'The request "n_max" of block "b" did not go to R, since an input it reads is not ready: "data" reads failed.',
    });
    await tick();
    for (const request of r.pending()) r.evaluated(request, "error", { conditions: [failure] });
    await tick();

    await rejected;
    expect(requests(r)).toHaveLength(0);
  });

  test("rejects with each input it reads that no link feeds", async () => {
    const { store, host } = await mounted();
    store.apply({ links: { rm: ["ab"] } });

    const max = host.request("n_max");
    await expect(max).rejects.toBeInstanceOf(RequestError);
    await expect(max).rejects.toMatchObject({
      status: null,
      notReady: [],
      unlinked: ["data"],
      message: 'The request "n_max" of block "b" did not go to R, since no link feeds its input "data".',
    });
  });

  test("asks again where R replies missing, once the inputs are evaluated again", async () => {
    const { r, scheduler, host } = await mounted();
    const max = host.request("n_max");
    await evaluateAll(r);
    const first = lastRequest(r);

    // R lost the result of a, which the scheduler then invalidates.
    r.reply({ id: first.id, status: "missing", missing: [{ block: "a", revision: blockRevision(scheduler, "a") }] });
    await evaluateAll(r);

    expect(requests(r)).toHaveLength(2);
    expect(lastRequest(r).reads[0]?.revision).toBeGreaterThan(first.reads[0]?.revision ?? 0);
    r.reply({ id: lastRequest(r).id, status: "ok", value: [150], conditions: [] });
    await expect(max).resolves.toEqual([150]);
  });

  test("gives up through its signal, and R gets a cancel once no caller that merged with it waits", async () => {
    const { r, host } = await mounted();
    const one = new AbortController();
    const two = new AbortController();

    const first = host.request("listing", {}, { signal: one.signal });
    const second = host.request("listing", {}, { signal: two.signal });
    await tick();
    const sent = lastRequest(r);

    one.abort();
    await expect(first).rejects.toMatchObject({ name: "AbortError" });
    await tick();
    expect(r.cancels()).toEqual([]);

    two.abort(new Error("The user typed on."));
    await expect(second).rejects.toThrow("The user typed on.");
    await tick();
    expect(r.cancels()).toEqual([sent.id]);

    // A request asked anew starts another.
    void host.request("listing");
    await tick();
    expect(requests(r)).toHaveLength(2);
  });

  test("is kept for one opening of a board, as a page that starts with the next board holds none", async () => {
    const dataset = recorder();
    const s = await setup({ "blockr.core/dataset-block.js?v=5e0c8b1d": dataset.exports });
    const { r, mounts } = s;
    mounts.mountBlock(document.createElement("div"), "a");
    await tick();
    const first = dataset.host().request("datasets");
    await tick();
    r.reply({ id: lastRequest(r).id, status: "ok", value: ["iris"], conditions: [] });
    await first;
    await expect(dataset.host().request("datasets")).resolves.toEqual(["iris"]);
    expect(requests(r)).toHaveLength(1);

    const next = await s.next();
    next.mounts.mountBlock(document.createElement("div"), "a");
    await tick();
    void dataset.host(1).request("datasets");
    await tick();

    expect(requests(r)).toHaveLength(2);
  });

  test("stops once another board opens, and asks nothing of the next board, though it holds a block of the same id", async () => {
    const { r, host, next } = await mounted();
    const max = host.request("n_max");
    const stopped = expect(max).rejects.toThrow('Another board opened, so the host of block "b" no longer changes it.');
    await evaluateAll(r);
    const sent = lastRequest(r);

    await next(withRequests);
    expect(r.cancels()).toEqual([sent.id]);
    r.reply({ id: sent.id, status: "cancelled" });
    await stopped;
    await evaluateAll(r);

    expect(requests(r)).toHaveLength(1);
  });

  test("that R answers missing stops once another board opens, rather than asking again on it", async () => {
    const { r, scheduler, host, next } = await mounted();
    const max = host.request("n_max");
    const stopped = expect(max).rejects.toThrow("Another board opened.");
    await evaluateAll(r);
    const sent = lastRequest(r);

    r.reply({ id: sent.id, status: "missing", missing: [{ block: "a", revision: blockRevision(scheduler, "a") }] });
    await tick();
    await next(withRequests);
    await stopped;
    await evaluateAll(r);

    expect(requests(r)).toHaveLength(1);
  });

  test("of a request the class lacks, or of a block that left the board, rejects", async () => {
    const { store, host } = await mounted();

    await expect(host.request("nothing")).rejects.toThrow('The block class "head_block of blockr.core" has no request "nothing".');
    store.apply({ blocks: { rm: ["b"] } });
    await expect(host.request("n_max")).rejects.toThrow('Block "b" left the board');
  });
});
