// A plugin's request, as CoreApi.request() sends it for one of the app's
// plugins that run, which the test gives, by the id of the plugin's class, with
// a scheduler whose evaluations and replies the test gives.
// Before the board opens, it sends the requests of the app's storage plugin
// alone, whose storage.load() core has called.

import { context, trace } from "@opentelemetry/api";
import { describe, expect, test } from "vitest";
import type { Condition, Reply } from "../protocol/index.ts";
import type { BlockStatus, Scheduler } from "../scheduler/index.ts";
import { READY } from "../stubs/index.ts";
import type { BlockId, PluginClassId } from "../types/board.ts";
import type { Plugin } from "../types/core-api.ts";
import { interned } from "../util/index.ts";
import type { Replied } from "../util/index.ts";
import { RequestError } from "../mount/index.ts";
import { handedOn } from "../testing/notifications.ts";
import { recordSpans } from "../testing/spans.ts";
import { pluginRequest } from "./index.ts";

type Sent = Parameters<Scheduler["request"]>[0];
type Options = Parameters<Scheduler["request"]>[1];

const CODE = interned("blockr.code", "code_plugin");
const DOCUMENT = interned("blockr.md", "md_plugin");

// The app's plugins that run: blockr.code's, and blockr.md's document, by the
// ids of their classes.
const APP_PLUGINS: ReadonlyMap<PluginClassId, Plugin> = new Map<PluginClassId, Plugin>([
  [CODE, { name: "Code" }],
  [DOCUMENT, { name: "Document" }],
]);

// The plugins above, which run, and a scheduler that holds the blocks a and b
// at the statuses given, has them evaluated as the test says, and replies to
// each request in turn with the replies given.
function setup(replies: Reply[], statuses: Record<BlockId, BlockStatus> = { a: READY, b: { ...READY, revision: 3, evaluated: 3 } }) {
  const sent: Sent[] = [];
  const options: Options[] = [];
  const evaluated: BlockId[][] = [];
  // The span that was active as each request went to the scheduler.
  const active: (string | undefined)[] = [];
  const scheduler: Pick<Scheduler, "evaluate" | "request" | "status"> = {
    status: (id) => statuses[id],
    evaluate(blocks) {
      const ids = [...blocks];
      evaluated.push(ids);
      return Promise.resolve(Object.fromEntries(ids.flatMap((id) => (statuses[id] === undefined ? [] : [[id, statuses[id]]]))));
    },
    request(request, given) {
      sent.push(request);
      options.push(given);
      active.push(trace.getActiveSpan()?.spanContext().spanId);
      const reply = replies.shift();
      if (reply === undefined) return Promise.reject(new Error("The test gives no more replies."));
      return Promise.resolve({ reply, body: null });
    },
  };
  const plugins = { appPlugins: () => APP_PLUGINS };
  // What the request handed on of each of R's replies.
  const handed: Parameters<Replied>[] = [];
  const replied: Replied = (...args) => {
    handed.push(handedOn(...args));
  };
  return { deps: { plugins, scheduler, replied }, sent, options, evaluated, handed, active };
}

const ok = (value: unknown, conditions: Condition[] = []): Reply => ({ id: "1", status: "ok", value: value as never, conditions });

describe("a plugin's request", () => {
  test("has the blocks it reads evaluated first, and goes to R with their revisions and the plugin's class", async () => {
    const s = setup([ok(["a <- 1"])]);
    await expect(pluginRequest(s.deps, CODE, "script", {}, { reads: ["a", "b", "a"] })).resolves.toEqual(["a <- 1"]);

    expect(s.evaluated).toEqual([["a", "b"]]);
    expect(s.sent).toEqual([
      {
        kind: "request",
        type: "plugin",
        plugin: { package: "blockr.code", id: "code_plugin" },
        name: "script",
        args: {},
        reads: [{ block: "a", revision: 1 }, { block: "b", revision: 3 }],
      },
    ]);
  });

  test("that reads nothing goes to R at once, with its args and the file it sends", async () => {
    const s = setup([ok(null)]);
    const file = new File(["# Report"], "report.md", { type: "text/markdown" });
    const progress = (): void => undefined;
    await pluginRequest(s.deps, DOCUMENT, "html", { content: "# Report" }, { file, progress });

    expect(s.evaluated).toEqual([]);
    expect(s.sent).toEqual([
      { kind: "request", type: "plugin", plugin: { package: "blockr.md", id: "md_plugin" }, name: "html", args: { content: "# Report" }, reads: [] },
    ]);
    expect(s.options[0]?.body).toBe(file);
    expect(s.options[0]?.progress).toBeTypeOf("function");
  });

  test("asks again where R replies missing, and gives up after a few attempts", async () => {
    const missing: Reply = { id: "1", status: "missing", missing: [{ block: "a", revision: 1 }] };
    const s = setup([missing, ok("done")]);
    await expect(pluginRequest(s.deps, CODE, "script", {}, { reads: ["a"] })).resolves.toBe("done");
    expect(s.evaluated).toHaveLength(2);

    const again = setup([missing, missing, missing]);
    await expect(pluginRequest(again.deps, CODE, "script", {}, { reads: ["a"] })).rejects.toMatchObject({ status: "missing" });
  });

  test("rejects with the statuses of the blocks it reads that are not ready, and does not go to R", async () => {
    const failed: BlockStatus = { ...READY, status: "failed" };
    const s = setup([], { a: READY, b: failed });
    const sent = pluginRequest(s.deps, CODE, "script", {}, { reads: ["a", "b"] });
    await expect(sent).rejects.toBeInstanceOf(RequestError);
    await expect(sent).rejects.toMatchObject({ status: null, notReady: [{ block: "b", status: failed }], unlinked: [] });
    expect(s.sent).toEqual([]);
  });

  test("rejects with the reply's status and conditions, which it hands on as R's latest reply to a request of the plugin of its name, as it does an ok reply's", async () => {
    const condition = { severity: "error" as const, class: ["simpleError", "error", "condition"], phase: "request" as const, message: "no" };
    const warning = { severity: "warning" as const, class: ["simpleWarning", "warning", "condition"], phase: "request" as const, message: "NAs introduced by coercion" };
    const s = setup([{ id: "1", status: "error", conditions: [condition] }, ok("done", [warning])]);
    const sent = pluginRequest(s.deps, CODE, "script", {}, {});
    await expect(sent).rejects.toMatchObject({ status: "error", conditions: [condition] });
    await expect(sent).rejects.toThrow('R replied error to the request "script" of the plugin "code_plugin of blockr.code".');
    await pluginRequest(s.deps, CODE, "script", {}, {});

    expect(s.handed).toEqual([
      [{ object: { plugin: CODE }, package: "blockr.code" }, { type: "plugin", name: "script" }, [condition]],
      [{ object: { plugin: CODE }, package: "blockr.code" }, { type: "plugin", name: "script" }, [warning]],
    ]);
  });

  test("hands on each of R's replies, ok or error, with the caller's notifier, which is called on the options that the caller passed", async () => {
    const warning = { severity: "warning" as const, class: ["simpleWarning", "warning", "condition"], phase: "request" as const, message: "NAs introduced by coercion" };
    const condition = { severity: "error" as const, class: ["simpleError", "error", "condition"], phase: "request" as const, message: "no" };
    const missing: Reply = { id: "1", status: "missing", missing: [{ block: "a", revision: 1 }] };
    const s = setup([
      missing,
      ok("done", [warning]),
      ok("none"),
      { id: "1", status: "error", conditions: [warning, condition] },
      { id: "1", status: "cancelled" },
    ]);
    const called: unknown[] = [];
    const opts = {
      notifier(this: unknown) {
        called.push(this);
      },
    };

    await expect(pluginRequest(s.deps, CODE, "script", {}, { reads: ["a"], ...opts })).resolves.toBe("done");
    await expect(pluginRequest(s.deps, CODE, "script", {}, opts)).resolves.toBe("none");
    const failed = pluginRequest(s.deps, CODE, "script", {}, opts);
    await expect(failed).rejects.toMatchObject({ status: "error", conditions: [warning, condition] });
    await expect(pluginRequest(s.deps, CODE, "script", {}, opts)).rejects.toMatchObject({ status: "cancelled" });

    // Once for each reply of ok or error, the ok reply's after R first lacked
    // a result, and none for the reply of cancelled.
    const module = { object: { plugin: CODE }, package: "blockr.code" };
    const request = { type: "plugin", name: "script" };
    expect(s.handed.map(([...args]) => args.slice(0, 3))).toEqual([
      [module, request, [warning]],
      [module, request, []],
      [module, request, [warning, condition]],
    ]);
    for (const [, , , notifier] of s.handed) notifier?.([]);
    expect(called).toEqual([expect.objectContaining({ reads: ["a"] }), opts, opts]);
  });

  test.each([
    ["no plugin", "", "script", {}, {}, 'names a plugin by the id of its class, as core.id("blockr.dag", "dag_plugin") gives it'],
    [
      "a plugin that the app does not run",
      interned("blockr.dag", "dag_plugin"),
      "script",
      {},
      {},
      'The app runs no plugin "dag_plugin of blockr.dag" on the open board, so its request did not go to R.',
    ],
    [
      "a name in place of the id of the plugin's class",
      "code",
      "script",
      {},
      {},
      `A plugin's request names a plugin by the id of its class, as core.id("blockr.dag", "dag_plugin") gives it, not by "code".`,
    ],
    ["no name", CODE, "", {}, {}, 'A request of the plugin "code_plugin of blockr.code" is named by a non-empty string'],
    ["args that are no object", CODE, "script", [], {}, "are an object"],
    ["a block that the board lacks", CODE, "script", {}, { reads: ["z"] }, 'reads the block "z", which the board lacks'],
    ["a notifier that is no function", CODE, "script", {}, { notifier: [] as never }, 'The `notifier` of the request "script" of the plugin "code_plugin of blockr.code" is a function.'],
  ])("refuses %s", async (_, plugin, name, args, opts, message) => {
    const s = setup([]);
    await expect(pluginRequest(s.deps, plugin as PluginClassId, name, args as never, opts)).rejects.toThrow(message);
    expect(s.sent).toEqual([]);
  });
});

// The storage plugin of blockr.storage, whose storage.load() core calls as the
// page starts.
const STORAGE = interned("blockr.storage", "record_storage_plugin");

describe("a request of the app's storage plugin as the page starts", () => {
  // Core has called the load() of blockr.storage's plugin, and the board is
  // open where `open` says so, which runs the app's plugins.
  function loading(replies: Reply[], open = false) {
    const s = setup(replies);
    const running = new Map<PluginClassId, Plugin>([...APP_PLUGINS, [STORAGE, { name: "Record storage" }]]);
    const plugins = { appPlugins: () => (open ? running : new Map<PluginClassId, Plugin>()) };
    return { ...s, deps: { ...s.deps, plugins, loading: STORAGE } };
  }

  test("goes to R before the board opens, and resolves with R's answer", async () => {
    const s = loading([ok({ backend: "folder" })]);
    await expect(pluginRequest(s.deps, STORAGE, "backend", {}, {})).resolves.toEqual({ backend: "folder" });

    expect(s.sent).toEqual([
      { kind: "request", type: "plugin", plugin: { package: "blockr.storage", id: "record_storage_plugin" }, name: "backend", args: {}, reads: [] },
    ]);
    expect(s.handed.map(([...args]) => args.slice(0, 3))).toEqual([
      [{ object: { plugin: STORAGE }, package: "blockr.storage" }, { type: "plugin", name: "backend" }, []],
    ]);
  });

  test("is refused before the board opens where it reads blocks, which no board holds yet", async () => {
    const s = loading([ok(null)]);
    await expect(pluginRequest(s.deps, STORAGE, "read", {}, { reads: ["a", "b", "a"] })).rejects.toThrow(
      'The request "read" of the plugin "record_storage_plugin of blockr.storage" reads the blocks "a" and "b" before a board is open, so it did not go to R.',
    );
    await expect(pluginRequest(s.deps, STORAGE, "read", {}, { reads: ["a"] })).rejects.toThrow('reads the block "a" before a board is open');

    expect(s.evaluated).toEqual([]);
    expect(s.sent).toEqual([]);
  });

  test("leaves the requests of every other plugin refused until the board opens", async () => {
    const s = loading([ok(null)]);
    await expect(pluginRequest(s.deps, CODE, "script", {}, {})).rejects.toThrow(
      'The app runs no plugin "code_plugin of blockr.code" on the open board, so its request did not go to R.',
    );
    expect(s.sent).toEqual([]);
  });

  test("goes as any plugin's once the board is open, with the blocks it reads", async () => {
    const s = loading([ok("saved"), ok("done")], true);
    await expect(pluginRequest(s.deps, STORAGE, "save", {}, { reads: ["a"] })).resolves.toBe("saved");
    await expect(pluginRequest(s.deps, CODE, "script", {}, {})).resolves.toBe("done");

    expect(s.evaluated).toEqual([["a"]]);
    expect(s.sent).toMatchObject([
      { plugin: STORAGE, name: "save", reads: [{ block: "a", revision: 1 }] },
      { plugin: CODE, name: "script", reads: [] },
    ]);
  });
});

describe("a plugin's request's span", () => {
  test("goes under the span that was active as the plugin called, though the request went once the blocks it reads were evaluated", async () => {
    const recorded = recordSpans();
    const s = setup([{ id: "1", status: "missing", missing: [{ block: "a", revision: 1 }] }, ok(["a <- 1"])]);
    const tool = trace.getTracer("blockr.test").startSpan("execute_tool code");

    const answer = context.with(trace.setSpan(context.active(), tool), () =>
      pluginRequest(s.deps, CODE, "script", {}, { reads: ["a"] }),
    );
    await expect(answer).resolves.toEqual(["a <- 1"]);
    tool.end();

    // Both times that the request went, after the blocks it reads were
    // evaluated, once again after R lacked a result.
    expect(s.active).toEqual([tool.spanContext().spanId, tool.spanContext().spanId]);
    expect(trace.getActiveSpan()).toBeUndefined();
    recorded.restore();
  });
});
