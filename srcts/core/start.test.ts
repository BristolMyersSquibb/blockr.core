// Starting core on a page, and starting it again for each board that opens,
// with R played over a transport whose replies the test sends, on the board of
// the fixture hello, which core's basic frontend draws, since the app of the
// fixture runs it, and in apps that run plugins that a test's package defines,
// a frontend among them, each class and each board option from the module that
// R's reply names for it.

import { context, SpanStatusCode, trace } from "@opentelemetry/api";
import { afterEach, beforeEach, describe, expect, test, vi } from "vitest";
import type { MenuModule, OpenMenu } from "../actions/index.ts";
// The modules of core's storage plugin and of its menu of board actions, which
// the build bundles on their own.
// eslint-disable-next-line no-restricted-imports
import coreMenu from "../modules/board-action-menu/index.tsx";
// eslint-disable-next-line no-restricted-imports
import fileStorage from "../modules/file-storage/index.ts";
import type { EvaluateRequest, HelloReply, PluginRequest, Reply, Request, Transport, TransportListener } from "../protocol/index.ts";
import { memoryStorage, pickKey } from "../mount/index.ts";
import { coreOptions } from "../options/index.ts";
import type { Option, PluginClass, Storage } from "../store/index.ts";
import { held, notificationCode } from "../testing/notifications.ts";
import { classModule, optionModule } from "../testing/plugins.ts";
import { consoleLogger, createLog, currentLogging, resetLogging, setTestLoggersAside } from "../log/index.ts";
import { logged } from "../testing/logged.ts";
import { recordSpans } from "../testing/spans.ts";
import type { Recorded } from "../testing/spans.ts";
import { hello, optionUrl, pluginUrl, reply, withOptions, withoutPlugins, withPlugins } from "../testing/store.ts";
import type { GivenPlugin } from "../testing/store.ts";
import { startPage } from "../page/index.ts";
import type { Board, JsonBoard, OptionId, PluginClassId } from "../types/board.ts";
import type { CoreApi, FrontendModule, Notification, PluginModule } from "../types/core-api.ts";
import type { Json, JsonSchema } from "../types/json.ts";
import type { LogLine } from "../types/log.ts";
import { errorMessage, idText, interned, nestedValue, own } from "../internal/index.ts";
import { loadingNote, pageFrontEnds, start } from "./index.ts";
import type { StartOptions } from "./index.ts";

// The URL at which the fixture hello has R serve the module of the class of
// core's basic frontend, which each test gives as frontEnd() makes it.
const BASIC = "blockr.core/basic.js?v=0f3d8e21";

// The classes of core's own plugins, which the app of the fixture hello runs:
// its basic frontend, its storage plugin and its Edit board plugin.
const BASIC_FRONTEND: PluginClassId = interned("blockr.core", "basic_frontend_plugin");
const FILE_STORAGE: PluginClassId = interned("blockr.core", "file_storage_plugin");
const EDIT_BOARD: PluginClassId = interned("blockr.core", "edit_board_plugin");

// Core's board options, and the board options of blockr.test's that the tests
// here register, beside one that no package defines.
const N_ROWS: OptionId = interned("blockr.core", "n_rows");
const DARK_MODE: OptionId = interned("blockr.core", "dark_mode");
const ZOOM: OptionId = interned("blockr.test", "zoom");
const GAP: OptionId = interned("blockr.test", "gap");
const NOWHERE: OptionId = interned("blockr.test", "nowhere");

// The modules of core's own plugin classes and board options at the URLs that
// the fixture hello names, which every test serves but for core's basic
// frontend: its storage plugin, its Edit board plugin with a ui that draws
// nothing, and its board options. Every test serves core's menu of board
// actions as well, which the blockr option board_action_menu names unless a
// test sets it.
const MENU = "blockr.core/board-action-menu.js?v=e3a7c05b";

const CORE: Readonly<Record<string, unknown>> = {
  [MENU]: { api: 1, default: coreMenu },
  "blockr.core/file-storage.js?v=8e1f0b2d": { api: 1, default: fileStorage },
  "blockr.core/edit-board.js?v=5c1e7a39": classModule({ ui: { render: () => undefined } }),
  ...Object.fromEntries(
    Object.entries(hello.options["blockr.core"] ?? {}).map(([id, entry]) => [entry.module, { api: 1, default: own(coreOptions, id) }]),
  ),
};

// The class of core's basic frontend with the frontend given, as its module
// exports it. The fixture's reply names the board options that the class
// requires, as R names them.
function basicModule(frontend: FrontendModule) {
  return classModule({ frontend });
}

// R, played over a transport: the test starts sessions and sends replies.
// Once the test has answered the blockr options that the scheduler reads, R
// answers each later request for blockr options itself, with no values, as
// the one for the default of dark_mode, which core's basic frontend requires.
function playedR() {
  const sent: Request[] = [];
  const replied = new Set<string>();
  let listener: TransportListener | undefined;
  let answering = false;
  const heard = (): TransportListener => {
    if (listener === undefined) throw new Error("Core listens to nothing yet.");
    return listener;
  };
  const transport: Transport = {
    send(message) {
      sent.push(...message);
      for (const request of message) {
        if (!answering || request.kind !== "blockr_options") continue;
        void Promise.resolve().then(() => {
          heard().received({ id: request.id, status: "ok", values: {} }, null);
        });
      }
      return Promise.resolve();
    },
    listen(given) {
      listener = given;
    },
  };
  const last = (kind: Request["kind"]): Request => {
    const found = sent.filter((request) => request.kind === kind).at(-1);
    if (found === undefined) throw new Error(`Core sent no ${kind}.`);
    return found;
  };
  return {
    transport,
    sent,
    kinds: () => sent.map((request) => request.kind),
    // Starts a session, and answers its hello with the reply given.
    session(reply: HelloReply = hello): void {
      heard().started();
      const asked = last("hello");
      heard().received({ ...reply, id: asked.id ?? "" }, null);
    },
    // Starts a session, whose hello the test answers with answer().
    start(): void {
      heard().started();
    },
    // Answers the latest hello with the reply given, as R answers the hello
    // with which core starts again in the session.
    answer(reply: HelloReply = hello): void {
      const asked = last("hello");
      heard().received({ ...reply, id: asked.id ?? "" }, null);
    },
    // Answers the latest blockr options request, with the value of each
    // blockr option as R writes it, as JSON.
    options(values: Readonly<Record<string, Json>> = {}): void {
      const asked = last("blockr_options");
      answering = true;
      heard().received({ id: asked.id ?? "", status: "ok", values }, null);
    },
    reply(item: Reply): void {
      replied.add(item.id);
      heard().received(item, null);
    },
    evaluations: () => sent.filter((request): request is EvaluateRequest => request.kind === "evaluate"),
    // The plugins' requests that core sent, in the order it sent them.
    pluginRequests: () => sent.filter((request): request is PluginRequest => request.kind === "request" && request.type === "plugin"),
    // Answers every evaluation that waits on R with ok, until none waits.
    async evaluateAll(): Promise<void> {
      for (let i = 0; i < 20; i++) {
        await tick(100);
        const pending = sent.filter((request): request is EvaluateRequest => request.kind === "evaluate" && !replied.has(request.id));
        if (pending.length === 0) return;
        for (const request of pending) {
          replied.add(request.id);
          heard().received(
            {
              id: request.id,
              status: "ok",
              block: request.block,
              revision: request.revision,
              summary: null,
              reason: null,
              conditions: [],
              stdout: "",
              stderr: "",
            },
            null,
          );
        }
      }
    },
  };
}

// A module that keeps when its function ran, and that resolves once the test
// lets it, where it waits.
function gate() {
  let open = (): void => undefined;
  const opened = new Promise<void>((resolve) => {
    open = resolve;
  });
  return { opened, open };
}

interface Setup {
  r: ReturnType<typeof playedR>;
  el: HTMLElement;
  imported: string[];
  started: ReturnType<typeof start>;
}

function setup(modules: Readonly<Record<string, unknown>>, given: Partial<StartOptions> = {}): Setup {
  const r = playedR();
  const el = document.createElement("div");
  const imported: string[] = [];
  const started = start({
    transport: r.transport,
    loader: {
      importer(url) {
        imported.push(url);
        const given = Object.hasOwn(modules, url) ? modules : CORE;
        return Object.hasOwn(given, url)
          ? Promise.resolve(given[url])
          : Promise.reject(new TypeError(`Failed to fetch dynamically imported module: ${url}`));
      },
      stylesheet: () => Promise.resolve(),
    },
    frontEnds: pageFrontEnds(el),
    measure: { info: () => null, watch: () => () => undefined },
    // A local storage of the test's own, so that no test reads a pick of
    // dark_mode that another made.
    localStorage: memoryStorage(),
    ...given,
  });
  return { r, el, imported, started };
}

// A frontend that demands every block from within render(), records each
// core it renders with, and returns its cleanup once the test lets it, with the
// module of the class of core's basic frontend that draws with it.
function frontEnd(wait?: Promise<void>) {
  const renders: { core: CoreApi; signal: AbortSignal; el: HTMLElement; plugin: PluginClassId }[] = [];
  let cleanups = 0;
  const frontend: PluginModule = {
    async render({ el, core, signal, plugin }) {
      renders.push({ core, signal, el, plugin });
      core.scheduler.demand("frontend", (board) => Object.keys(board.blocks));
      el.textContent = core.store.board().name;
      await wait;
      return () => {
        cleanups++;
      };
    },
  };
  return { frontend, exports: basicModule(frontend), renders, cleanups: () => cleanups };
}

// The class of a storage plugin of blockr.session, whose load() stands for one
// that reads the board that the page's URL names. It resolves with what the
// load() given resolves with, whatever its shape, and records the CoreApi and
// the plugin that it gets. The load() given also gets a loaded() to put in
// what it resolves with, which records what core passes it, with the name of
// the board open then.
const SESSION: PluginClassId = interned("blockr.session", "session_plugin");

type Load = NonNullable<Storage["load"]>;

function session(load: ((args: Parameters<Load>[0], loaded: (opened: boolean) => void) => Promise<unknown>) | undefined) {
  const loads: { core: CoreApi; plugin: PluginClassId; open: boolean }[] = [];
  const loadeds: { opened: boolean; board: string }[] = [];
  const storage: Storage = {
    controls: () => [],
    ...(load === undefined
      ? {}
      : {
          async load(args) {
            loads.push({ core: args.core, plugin: args.plugin, open: args.core.store.hasBoard() });
            const loaded = (opened: boolean): void => {
              loadeds.push({ opened, board: args.core.store.board().name });
            };
            return (await load(args, loaded)) as Awaited<ReturnType<Load>>;
          },
        }),
  };
  return { loads, loadeds, exports: classModule({ storage }) };
}

// R's reply of ok to the plugin's request given, with the answer given.
function answered(request: PluginRequest | undefined, value: Json): Reply {
  if (request === undefined) throw new Error("Core sent no such request.");
  return { id: request.id, status: "ok", value, conditions: [] };
}

// R's reply to hello, that of the fixture hello unless given, whose app saves
// through blockr.session's storage plugin in place of core's.
function withSession(replied: HelloReply = hello): HelloReply {
  return withPlugins({ "blockr.session": { session_plugin: { name: "Session", storage: true } } }, withoutPlugins(replied, FILE_STORAGE));
}

// The board of the fixture hello with values of the wrong shape, as an app
// script may give them: a head block that shows -1 rows, and the board option
// n_rows at 0.
function unfit(): JsonBoard {
  const { board } = hello.board;
  const b = board.blocks.b;
  if (b === undefined) throw new Error("The fixture's board has no block b.");
  return {
    ...hello.board,
    board: {
      ...board,
      blocks: { ...board.blocks, b: { ...b, state: { ...b.state, n: -1 } } },
      options: { ...board.options, "blockr.core": { ...board.options["blockr.core"], n_rows: { value: 0, version: 1 } } },
    },
  };
}

// Why the store refuses the board of unfit().
const unfitness = [
  "The store refused to open the board",
  'The state of the block "b" fails its schema at /n: -1 is less than 0.',
  'The value of the board option "n_rows of blockr.core" fails its schema: 0 is less than 1.',
].join("\n- ");

async function tick(ms = 0): Promise<void> {
  await vi.advanceTimersByTimeAsync(ms);
}

beforeEach(() => {
  vi.useFakeTimers();
});

afterEach(() => {
  vi.useRealTimers();
});

describe("starting the page", () => {
  test("asks for the blockr options the scheduler reads, rand_id, those of the page's logger, board_actions and board_action_menu in one request, as soon as R answers hello", async () => {
    const basic = frontEnd();
    const s = setup({ [BASIC]: basic.exports });
    s.r.session();
    await tick();

    expect(s.r.kinds()).toEqual(["hello", "blockr_options"]);
    expect(s.r.sent[1]).toMatchObject({
      names: [
        "evaluation_queue",
        "background_evaluation_delay",
        "gate_visibility",
        "rand_id",
        "log_level",
        "logger",
        "otel_client_endpoint",
        "otel_client_service_name",
        "board_actions",
        "board_action_menu",
      ],
    });

    s.r.options({ evaluation_queue: 0 });
    const core = await s.started.ready;
    expect(core.store.board().name).toBe("Iris review");
    expect(s.el.textContent).toBe("Iris review");
  });

  test("starts with the blockr options that environment variables set, which R sends as strings", async () => {
    const basic = frontEnd();
    const s = setup({ [BASIC]: basic.exports });
    s.r.session();
    await tick();
    s.r.options({ evaluation_queue: "3", background_evaluation_delay: "-1", gate_visibility: "TRUE", rand_id: "uuid" });

    const core = await s.started.ready;
    expect(core.store.board().name).toBe("Iris review");
  });

  test("does not start where the scheduler refuses a blockr option, naming what R sent", async () => {
    const basic = frontEnd();
    const failed: string[] = [];
    const s = setup(
      { [BASIC]: basic.exports },
      {
        fail(error) {
          failed.push(error.message);
        },
      },
    );
    s.r.session();
    await tick();
    s.r.options({ evaluation_queue: "-2" });

    await expect(s.started.ready).rejects.toThrow('The blockr option evaluation_queue is "-2", where it takes a whole number of 0 or more, or -1.');
    expect(failed).toHaveLength(1);
  });

  test("does not start, with R's message, where R cannot give a blockr option that core reads as it starts", async () => {
    const basic = frontEnd();
    const failed: string[] = [];
    const s = setup(
      { [BASIC]: basic.exports },
      {
        fail(error) {
          failed.push(error.message);
        },
      },
    );
    s.r.session();
    await tick();

    s.r.reply({
      id: s.r.sent[1]?.id ?? "",
      status: "error",
      conditions: [
        {
          severity: "error",
          class: ["conflicing_blockr_option", "blockr_error", "rlang_error", "error", "condition"],
          message: "Conflicting options set for evaluation_queue: check environment variable BLOCKR_EVALUATION_QUEUE and option blockr.evaluation_queue.",
        },
      ],
    });

    await expect(s.started.ready).rejects.toThrow("Conflicting options set for evaluation_queue");
    expect(failed).toEqual([
      'R sent no values of the blockr options "evaluation_queue", "background_evaluation_delay", "gate_visibility", "rand_id", "log_level", "logger", "otel_client_endpoint", "otel_client_service_name", "board_actions" and "board_action_menu": R replied error. Conflicting options set for evaluation_queue: check environment variable BLOCKR_EVALUATION_QUEUE and option blockr.evaluation_queue.',
    ]);
    expect(s.r.kinds()).toEqual(["hello", "blockr_options"]);
  });

  test("does not start where the blockr option board_actions picks a board action that cannot play its role, and shows why, naming the pick, the role and what failed", async () => {
    const basic = frontEnd();
    const failed: string[] = [];
    const s = setup(
      { [BASIC]: basic.exports },
      {
        fail(error) {
          failed.push(error.message);
        },
      },
    );
    s.r.session();
    await tick();
    s.r.options({ board_actions: { append_block_role: { package: "blockr.core", id: "prepend_block_action" } } });

    const why = [
      'The blockr option board_actions picks the board action "prepend_block_action of blockr.core" to play the role "append_block_role", but that board action names the role "prepend_block_role".',
      "Core opens no board, since the blockr option board_actions holds for every board of the app.",
    ].join("\n");
    await expect(s.started.ready).rejects.toThrow(why);
    expect(failed).toEqual([why]);
    expect(s.started.core()).toBeUndefined();
    expect(basic.renders).toHaveLength(0);
  });

  test("does not start where the blockr option rand_id names no shape", async () => {
    const basic = frontEnd();
    const failed: string[] = [];
    const s = setup(
      { [BASIC]: basic.exports },
      {
        fail(error) {
          failed.push(error.message);
        },
      },
    );
    s.r.session();
    await tick();
    s.r.options({ rand_id: "counter" });

    await expect(s.started.ready).rejects.toThrow('The blockr option rand_id is "counter"');
    expect(failed).toHaveLength(1);
  });

  test("sets the page's logger up from the blockr options, which then writes the lines that core held, naming the session", async () => {
    const back = setTestLoggersAside();
    try {
      const basic = frontEnd();
      const lines: LogLine[] = [];
      const urls: string[] = [];
      const s = setup(
        { [BASIC]: basic.exports },
        {
          otel: () =>
            Promise.resolve({
              otelLogger({ url, sessionId }) {
                urls.push(url);
                return (line) => {
                  lines.push({ ...line, attributes: { ...line.attributes, session: sessionId() ?? null } });
                };
              },
              otelTracing: () => undefined,
            }),
        },
      );
      Object.assign(s.r.transport, { sessionId: () => "token-1" });
      createLog("blockr.test").warn("Before R answered.");
      s.r.session();
      await tick();
      s.r.options({ log_level: "debug", logger: "otel", otel_client_endpoint: "https://connect.example.com/otlp/" });
      await s.started.ready;
      createLog("blockr.test").debug("Once the board is open.");
      createLog("blockr.test").trace("Below the level.");

      expect(urls).toEqual(["https://connect.example.com/otlp/v1/logs"]);
      expect(currentLogging()?.lowest).toBe("debug");
      expect(lines.filter((line) => line.package === "blockr.test").map((line) => [line.level, line.message, line.attributes.session])).toEqual([
        ["warn", "Before R answered.", "token-1"],
        ["debug", "Once the board is open.", "token-1"],
      ]);
    } finally {
      back();
    }
  });

  test("names the page's service in its records and its spans by the blockr option otel_client_service_name, blockr where it is not set", async () => {
    for (const [values, named] of [
      [{}, "blockr"],
      [{ otel_client_service_name: "iris-review" }, "iris-review"],
    ] as const) {
      resetLogging();
      const basic = frontEnd();
      const given: { records: string[]; spans: string[] } = { records: [], spans: [] };
      const s = setup(
        { [BASIC]: basic.exports },
        {
          otel: () =>
            Promise.resolve({
              otelLogger({ serviceName }) {
                given.records.push(serviceName);
                return () => undefined;
              },
              otelTracing({ serviceName }) {
                given.spans.push(serviceName);
              },
            }),
        },
      );
      s.r.session();
      await tick();
      s.r.options({ otel_client_endpoint: "https://connect.example.com/otlp/", ...values });
      await s.started.ready;
      await tick();

      expect(given).toEqual({ records: [named], spans: [named] });
    }
  });

  test("writes to the console, records no spans, and logs why, where it is given no OpenTelemetry module to send to a collector with", async () => {
    const basic = frontEnd();
    const s = setup({ [BASIC]: basic.exports });
    s.r.session();
    await tick();
    const reported = logged();
    s.r.options({ otel_client_endpoint: "https://connect.example.com/otlp/" });
    await s.started.ready;
    await tick();
    reported.restore();

    expect(currentLogging()).toEqual({ lowest: "info", logger: consoleLogger });
    expect(reported.errors().map((line) => line.message)).toEqual([
      "Core could not set up its OpenTelemetry logger, so the page writes its log lines to the console: Core was given no OpenTelemetry module to send log records or spans with.",
      "Core could not set up its OpenTelemetry tracing, so the page records no spans: Core was given no OpenTelemetry module to send log records or spans with.",
    ]);
  });

  test("does not start where a blockr option of the page's logger takes no such value, and has the console write why", async () => {
    for (const [values, why] of [
      [{ log_level: "verbose" }, 'The blockr option log_level is "verbose", where it takes'],
      [{ logger: "otel" }, 'The blockr option logger is "otel", but the blockr option otel_client_endpoint names no collector'],
      [{ otel_client_endpoint: "ftp://example.com" }, 'The blockr option otel_client_endpoint is "ftp://example.com"'],
      [{ otel_client_service_name: "" }, 'The blockr option otel_client_service_name is ""'],
    ] as const) {
      resetLogging();
      const basic = frontEnd();
      const failed: string[] = [];
      const s = setup(
        { [BASIC]: basic.exports },
        {
          fail(error) {
            failed.push(error.message);
          },
        },
      );
      s.r.session();
      await tick();
      s.r.options(values);

      await expect(s.started.ready).rejects.toThrow(why);
      expect(failed).toHaveLength(1);
      expect(currentLogging()).toEqual({ lowest: "info", logger: consoleLogger });
    }
  });

  test("logs why it does not start where it is given nothing that shows why", async () => {
    const basic = frontEnd();
    const s = setup({ [BASIC]: basic.exports });
    s.r.session();
    await tick();
    const reported = logged();
    s.r.options({ log_level: "verbose" });

    await expect(s.started.ready).rejects.toThrow("The blockr option log_level is");
    reported.restore();
    expect(reported.errors().map((line) => line.message)).toEqual([
      'The blockr option log_level is "verbose", where it takes "fatal", "error", "warn", "info", "debug" or "trace".',
    ]);
  });

  test("has core's commands and CoreApi's mintId() mint ids in the shape that the blockr option rand_id names", async () => {
    const basic = frontEnd();
    const s = setup({ [BASIC]: basic.exports });
    s.r.session();
    await tick();
    s.r.options({ rand_id: "uuid" });
    const core = await s.started.ready;
    const before = Object.keys(core.store.board().blocks);
    const uuid = /^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/;

    await core.commands.run(interned("blockr.core", "add_block"), { registry_id: { package: "blockr.core", id: "head_block" } });

    const minted = Object.keys(core.store.board().blocks).filter((id) => !before.includes(id));
    expect(minted).toHaveLength(1);
    expect(minted[0]).toMatch(uuid);
    expect(core.mintId((id) => Object.hasOwn(core.store.board().blocks, id))).toMatch(uuid);
  });

  test("has CoreApi's id() give the one object for a pair, which is the id that core gives for it", async () => {
    const basic = frontEnd();
    const s = setup({ [BASIC]: basic.exports });
    s.r.session();
    await tick();
    s.r.options();
    const core = await s.started.ready;

    const frontend = core.id("blockr.core", "basic_frontend_plugin");
    expect(frontend).toBe(core.id("blockr.core", "basic_frontend_plugin"));
    expect(frontend).toStrictEqual({ package: "blockr.core", id: "basic_frontend_plugin" });
    expect(Object.isFrozen(frontend)).toBe(true);
    // The maps that core gives find it, since their keys are the same objects.
    expect(core.plugins.appPlugins().has(frontend)).toBe(true);
    expect(core.blockRegistry().has(core.id("blockr.core", "head_block"))).toBe(true);
    // A null package names what an app script defines.
    expect(core.id(null, "my_block")).toBe(core.id(null, "my_block"));
    expect(core.id("any package", "x").package).toBe("any package");
    expect(() => core.id("", "x")).toThrow(TypeError);
    expect(() => core.id("blockr.core", "")).toThrow(TypeError);
  });

  test("imports the module of each of the app's plugin classes and board options before it opens the board, once for the page", async () => {
    const held = gate();
    const basic = frontEnd();
    const rows = hello.options["blockr.core"]?.n_rows?.module ?? "";
    const s = setup({ [BASIC]: basic.exports, [rows]: held.opened.then(() => CORE[rows]) });
    s.r.session();
    await tick();
    s.r.options();
    await tick(100);

    // Core waits for every module that R names, at once, and for its menu of
    // board actions, which the blockr option board_action_menu names unless
    // the app names another, before it opens the board, and draws nothing
    // until then.
    const listed = [...hello.plugins, ...Object.values(hello.options["blockr.core"] ?? {})].map((entry) => entry.module).concat(MENU);
    expect(new Set(s.imported)).toEqual(new Set(listed));
    expect(s.started.core()).toBeUndefined();
    expect(basic.renders).toHaveLength(0);

    held.open();
    const core = await s.started.ready;
    expect(basic.renders).toHaveLength(1);
    // Each registered under the id that R gives it.
    expect([...core.plugins.appPlugins().keys()]).toEqual([BASIC_FRONTEND, FILE_STORAGE, EDIT_BOARD]);
    expect([...core.options.registered().keys()]).toEqual([N_ROWS, DARK_MODE]);

    // A board that opens later registers them again, from what the page
    // imported once.
    const imported = s.imported.length;
    const opening = core.store.open(JSON.stringify({ ...hello.board, board: { ...hello.board.board, name: "Next" } }));
    await tick();
    s.r.answer();
    await opening;
    expect(s.imported).toHaveLength(imported);
    expect([...(s.started.core()?.options.registered().keys() ?? [])]).toEqual([N_ROWS, DARK_MODE]);
  });

  test("sends R nothing to evaluate before the frontend's render() has resolved", async () => {
    const drawn = gate();
    const basic = frontEnd(drawn.opened);
    const s = setup({ [BASIC]: basic.exports });
    s.r.session();
    await tick();
    s.r.options();
    await tick(100);

    expect(basic.renders).toHaveLength(1);
    expect(s.r.evaluations()).toHaveLength(0);

    drawn.open();
    await tick(100);
    // What the frontend demanded within render() goes first.
    expect(s.r.evaluations().length).toBeGreaterThan(0);
  });

  test("opens the board that the app's storage plugin names in place of R's, with the app's plugins", async () => {
    // A package with three plugin classes, of which the app runs two. The
    // board that R sent holds the state of both, and the board that the
    // storage plugin names holds the state of one of them and of the class
    // that the app does not run.
    const classes = ["todo_plugin", "done_plugin", "later_plugin"].map((id) => ({ package: "blockr.notes", id }));
    const notes = classModule({ state: { schema: { type: "object" }, default: { text: "" } } });
    const named = JSON.stringify({
      ...hello.board,
      board: {
        ...hello.board.board,
        name: "From the URL",
        plugins: {
          "blockr.notes": {
            todo_plugin: { state: { text: "Call back" }, version: 1 },
            later_plugin: { state: { text: "Soon" }, version: 1 },
          },
        },
      },
    });
    const storage = session((_, loaded) => Promise.resolve({ text: named, loaded }));
    const reply = withPlugins(
      {
        "blockr.notes": {
          todo_plugin: { name: "To do", state: { text: "Buy milk" } },
          done_plugin: { name: "Done", state: { text: "Paid" } },
        },
      },
      withSession(),
    );
    const s = setup({
      [BASIC]: frontEnd().exports,
      [pluginUrl(SESSION)]: storage.exports,
      ...Object.fromEntries(classes.map((id) => [pluginUrl(id), notes])),
    });
    s.r.session(reply);
    await tick();
    s.r.options();
    const core = await s.started.ready;

    // Core called load() once, with the CoreApi of the board, before the
    // store held a board.
    expect(storage.loads).toEqual([{ core, plugin: SESSION, open: false }]);
    expect(core.store.board().name).toBe("From the URL");
    expect(core.store.board().plugins).toEqual({
      "blockr.notes": { todo_plugin: { text: "Call back" }, done_plugin: { text: "" } },
    });
    expect([...core.plugins.appPlugins().keys()]).toEqual([
      BASIC_FRONTEND,
      EDIT_BOARD,
      SESSION,
      interned("blockr.notes", "todo_plugin"),
      interned("blockr.notes", "done_plugin"),
    ]);
  });

  test.each([
    ["load() names none", () => Promise.resolve(undefined), undefined],
    [
      "load() rejects",
      () => Promise.reject(new Error("boom")),
      'The load() of the storage plugin "session_plugin of blockr.session" failed, so core opens the board that R sent: boom',
    ],
    [
      "load() names a board that holds no JSON",
      (_: unknown, loaded: (opened: boolean) => void) => Promise.resolve({ text: "{", loaded }),
      'The storage plugin "session_plugin of blockr.session" named a board that holds no JSON, so core opens the board that R sent:',
    ],
    [
      "load() resolves with something other than an object",
      () => Promise.resolve(3),
      'The load() of the storage plugin "session_plugin of blockr.session" resolved with something other than an object that holds the text of a JSON board, so core opens the board that R sent.',
    ],
    [
      "load() resolves with the text of a JSON board alone",
      () => Promise.resolve(JSON.stringify({ ...hello.board, board: { ...hello.board.board, name: "From the URL" } })),
      'The load() of the storage plugin "session_plugin of blockr.session" resolved with something other than an object that holds the text of a JSON board, so core opens the board that R sent.',
    ],
    [
      "load() resolves with no text",
      (_: unknown, loaded: (opened: boolean) => void) => Promise.resolve({ loaded }),
      'The load() of the storage plugin "session_plugin of blockr.session" resolved with something other than an object that holds the text of a JSON board, so core opens the board that R sent.',
    ],
    [
      "load() resolves with something other than a function in loaded",
      () => Promise.resolve({ text: JSON.stringify(hello.board), loaded: true }),
      'The load() of the storage plugin "session_plugin of blockr.session" resolved with something other than a function in loaded, so core opens the board that R sent.',
    ],
  ])("keeps the board R sent where %s, naming why in a notification that concerns the storage plugin's package", async (_, load, message) => {
    const storage = session(load);
    const s = setup({ [BASIC]: frontEnd().exports, [pluginUrl(SESSION)]: storage.exports });
    const reported = logged();
    s.r.session(withSession());
    await tick();
    s.r.options();
    const core = await s.started.ready;
    reported.restore();

    expect(core.store.board().name).toBe("Iris review");
    expect(storage.loads).toHaveLength(1);
    const messages = reported.errors().map((line) => line.message);
    const named = core.notifications.get().filter((n) => notificationCode(n) === "board_open_failed");
    if (message === undefined) {
      expect(messages).toEqual([]);
      expect(named).toEqual([]);
    } else {
      expect(messages.some((said) => said.startsWith(message))).toBe(true);
      expect(named.map((n) => [n.severity, n.source, n.about, n.message.startsWith(message)])).toEqual([
        [
          "error",
          { kind: "core", code: "board_open_failed", module: { object: { plugin: SESSION }, package: "blockr.session" } },
          { plugin: SESSION },
          true,
        ],
      ]);
    }
  });

  test("keeps the board R sent where the board that load() names fails to open, naming why in a notification", async () => {
    const storage = session((_, loaded) => Promise.resolve({ text: JSON.stringify({ format: 1 }), loaded }));
    const s = setup({ [BASIC]: frontEnd().exports, [pluginUrl(SESSION)]: storage.exports });
    const reported = logged();
    s.r.session(withSession());
    await tick();
    s.r.options();
    const core = await s.started.ready;
    reported.restore();

    expect(core.store.board().name).toBe("Iris review");
    expect(reported.errors()).toHaveLength(1);
    const named = core.notifications.get().filter((n) => notificationCode(n) === "board_open_failed");
    expect(named.map((n) => [n.source, n.about])).toEqual([
      [
        { kind: "core", code: "board_open_failed", module: { object: { plugin: SESSION }, package: "blockr.session" } },
        { plugin: SESSION },
      ],
    ]);
    expect(named[0]?.message).toContain(
      'The board that the storage plugin "session_plugin of blockr.session" named did not open, so core opens the board that R sent: ',
    );
  });

  test("calls the loaded() that load() resolves with, with true, once the board that load() named has opened, before the frontend draws it", async () => {
    const basic = frontEnd();
    // How often the frontend had drawn as loaded() ran.
    let drawn: number | undefined;
    const storage = session((_, loaded) =>
      Promise.resolve({
        text: JSON.stringify({ ...hello.board, board: { ...hello.board.board, name: "From the URL" } }),
        loaded(opened: boolean) {
          loaded(opened);
          drawn = basic.renders.length;
        },
      }),
    );
    const s = setup({ [BASIC]: basic.exports, [pluginUrl(SESSION)]: storage.exports });
    s.r.session(withSession());
    await tick();
    s.r.options();
    await s.started.ready;

    expect(storage.loadeds).toEqual([{ opened: true, board: "From the URL" }]);
    expect(drawn).toBe(0);
    expect(basic.renders).toHaveLength(1);
  });

  test.each([
    ["load() names a board that holds no JSON", (_: unknown, loaded: (opened: boolean) => void) => Promise.resolve({ text: "{", loaded })],
    ["load() resolves with no text", (_: unknown, loaded: (opened: boolean) => void) => Promise.resolve({ loaded })],
    [
      "the board that load() names fails to open",
      (_: unknown, loaded: (opened: boolean) => void) => Promise.resolve({ text: JSON.stringify({ format: 1 }), loaded }),
    ],
  ])("calls the loaded() that load() resolves with, with false, once the board that R sent has opened, if %s", async (_, load) => {
    const storage = session(load);
    const s = setup({ [BASIC]: frontEnd().exports, [pluginUrl(SESSION)]: storage.exports });
    const reported = logged();
    s.r.session(withSession());
    await tick();
    s.r.options();
    await s.started.ready;
    reported.restore();

    expect(storage.loadeds).toEqual([{ opened: false, board: "Iris review" }]);
  });

  test("goes on if the loaded() that load() resolves with throws, naming why in a notification that concerns the storage plugin's package", async () => {
    const basic = frontEnd();
    const storage = session(() =>
      Promise.resolve({
        text: JSON.stringify({ ...hello.board, board: { ...hello.board.board, name: "From the URL" } }),
        loaded() {
          throw new Error("boom");
        },
      }),
    );
    const s = setup({ [BASIC]: basic.exports, [pluginUrl(SESSION)]: storage.exports });
    const reported = logged();
    s.r.session(withSession());
    await tick();
    s.r.options();
    const core = await s.started.ready;
    reported.restore();

    const message = 'The storage plugin "session_plugin of blockr.session" failed as core told it through loaded() whether its board opened: boom';
    expect(core.store.board().name).toBe("From the URL");
    expect(basic.renders).toHaveLength(1);
    expect(reported.errors().map((line) => line.message)).toEqual([expect.stringContaining(message)]);
    const named = core.notifications.get().filter((n) => notificationCode(n) === "loaded_failed");
    expect(named.map((n) => [n.severity, n.source, n.about, n.message])).toEqual([
      [
        "error",
        { kind: "core", code: "loaded_failed", module: { object: { plugin: SESSION }, package: "blockr.session" } },
        { plugin: SESSION },
        message,
      ],
    ]);
  });

  test("opens the board that load() names, and raises no notification, if load() resolves with no loaded()", async () => {
    const storage: Storage = {
      controls: () => [],
      load: () => Promise.resolve({ text: JSON.stringify({ ...hello.board, board: { ...hello.board.board, name: "From the URL" } }) }),
    };
    const s = setup({ [BASIC]: frontEnd().exports, [pluginUrl(SESSION)]: classModule({ storage }) });
    s.r.session(withSession());
    await tick();
    s.r.options();
    const core = await s.started.ready;

    expect(core.store.board().name).toBe("From the URL");
    expect(core.notifications.get()).toEqual([]);
  });

  test("opens the board that R sent if the storage plugin's class has no load()", async () => {
    const storage = session(undefined);
    const s = setup({ [BASIC]: frontEnd().exports, [pluginUrl(SESSION)]: storage.exports });
    s.r.session(withSession());
    await tick();
    s.r.options();
    const core = await s.started.ready;

    expect(core.store.board().name).toBe("Iris review");
    expect(core.notifications.get()).toEqual([]);
  });

  test("asks the storage plugin for no board under the load lock, which fixes the app to the board that R sent", async () => {
    const storage = session((_, loaded) =>
      Promise.resolve({ text: JSON.stringify({ ...hello.board, board: { ...hello.board.board, name: "Named" } }), loaded }),
    );
    const s = setup({ [BASIC]: frontEnd().exports, [pluginUrl(SESSION)]: storage.exports });
    s.r.session({ ...withSession(), lock: { board: false, load: true } });
    await tick();
    s.r.options();
    const core = await s.started.ready;

    expect(storage.loads).toEqual([]);
    expect(core.store.board().name).toBe("Iris review");
  });

  test("sends the requests of the storage plugin's load() to R, though no board is open yet", async () => {
    // The plugin asks R which backend to use, then reads through R the board
    // that the page's URL names, and names that board.
    const heard: unknown[] = [];
    const storage = session(async ({ core, plugin }, loaded) => {
      heard.push(await core.request(plugin, "backend"), core.store.hasBoard());
      const text = await core.request<string>(plugin, "read", { id: "report" });
      return typeof text === "string" ? { text, loaded } : undefined;
    });
    const s = setup({ [BASIC]: frontEnd().exports, [pluginUrl(SESSION)]: storage.exports });
    s.r.session(withSession());
    await tick();
    s.r.options();
    await tick();

    expect(s.r.pluginRequests()).toEqual([expect.objectContaining({ type: "plugin", plugin: SESSION, name: "backend", args: {}, reads: [] })]);
    s.r.reply(answered(s.r.pluginRequests()[0], { backend: "folder" }));
    await tick();
    const read = s.r.pluginRequests()[1];
    expect(read).toMatchObject({ plugin: SESSION, name: "read", args: { id: "report" }, reads: [] });
    s.r.reply(answered(read, JSON.stringify({ ...hello.board, board: { ...hello.board.board, name: "From the URL" } })));
    const core = await s.started.ready;

    expect(heard).toEqual([{ backend: "folder" }, false]);
    expect(core.store.board().name).toBe("From the URL");
  });

  test("resolves a request that the storage plugin sent while its load() ran once the board has opened", async () => {
    // The plugin asks R which backend to use, and resolves load() at once, as
    // where the page's URL names no board.
    let backend: Promise<unknown> | undefined;
    const storage = session(({ core, plugin }) => {
      backend = core.request(plugin, "backend");
      return Promise.resolve(undefined);
    });
    const s = setup({ [BASIC]: frontEnd().exports, [pluginUrl(SESSION)]: storage.exports });
    s.r.session(withSession());
    await tick();
    s.r.options();
    const core = await s.started.ready;

    expect(core.store.board().name).toBe("Iris review");
    s.r.reply(answered(s.r.pluginRequests()[0], { backend: "folder" }));
    await expect(backend).resolves.toEqual({ backend: "folder" });
  });

  test("sends another plugin's request while the storage plugin's load() runs, but refuses one that reads blocks", async () => {
    // What each request resolved with, or why it was refused, in the order
    // sent. Each request has its handler as it is sent, since the one that
    // reads blocks is refused at once, while the other waits on R.
    const settled: unknown[] = [];
    const outcome = (sent: Promise<unknown>): Promise<unknown> => sent.catch((error: unknown) => errorMessage(error));
    const storage = session(async ({ core, plugin }) => {
      const sent = [outcome(core.request(BASIC_FRONTEND, "theme")), outcome(core.request(plugin, "read", {}, { reads: ["b"] }))];
      settled.push(...(await Promise.all(sent)));
      return undefined;
    });
    const s = setup({ [BASIC]: frontEnd().exports, [pluginUrl(SESSION)]: storage.exports });
    s.r.session(withSession());
    await tick();
    s.r.options();
    await tick();

    expect(s.r.pluginRequests()).toEqual([expect.objectContaining({ plugin: BASIC_FRONTEND, name: "theme", reads: [] })]);
    s.r.reply(answered(s.r.pluginRequests()[0], "dark"));
    await s.started.ready;

    expect(settled).toEqual([
      "dark",
      'The request "read" of the plugin "session_plugin of blockr.session" reads the block "b" before a board is open, so it did not go to R.',
    ]);
    expect(s.r.pluginRequests()).toHaveLength(1);
  });

  test("opens no board where a module fails to load or core refuses what it defines, and shows why in its place, naming each module with its package", async () => {
    const reply = withOptions(
      [ZOOM, GAP],
      withPlugins({
        "blockr.bad": { bad_plugin: { name: "Bad" } },
        "blockr.missing": { missing_plugin: { name: "Missing" } },
        "blockr.good": { good_plugin: { name: "Good" } },
      }),
    );
    const zoom = { label: "Zoom", category: "View", schema: { type: "number" }, default: 1, ui: {} } as unknown as Omit<Option, "id">;
    const r = playedR();
    const el = document.createElement("div");
    const basic = frontEnd();
    const served: Readonly<Record<string, unknown>> = {
      ...CORE,
      [BASIC]: basic.exports,
      [pluginUrl({ package: "blockr.bad", id: "bad_plugin" })]: classModule({ start: "now" } as unknown as Omit<PluginClass, "id">),
      [pluginUrl({ package: "blockr.good", id: "good_plugin" })]: classModule(),
      [optionUrl(ZOOM)]: optionModule(zoom),
      [optionUrl(GAP)]: { api: 1 },
    };
    const reported = logged();
    const started = startPage({
      el,
      transport: r.transport,
      loader: {
        importer: (url) =>
          Object.hasOwn(served, url)
            ? Promise.resolve(served[url])
            : Promise.reject(new TypeError(`Failed to fetch dynamically imported module: ${url}`)),
        stylesheet: () => Promise.resolve(),
      },
      measure: { info: () => null, watch: () => () => undefined },
    });
    r.session(reply);
    await tick();
    r.options();

    // One line for each module, the board options' first, then the plugin
    // classes', each in the order of the reply.
    const why = [
      'The module blockr.test/zoom.js of blockr.test defines a board option that core refuses: The board option "zoom of blockr.test" has no UI module with a render() function.',
      "The module blockr.test/gap.js of blockr.test has no default export, an object.",
      'The module blockr.bad/bad_plugin.js of blockr.bad defines a plugin class that core refuses: The plugin class "bad_plugin of blockr.bad" has a start that is no function.',
      "The module blockr.missing/missing_plugin.js of blockr.missing failed to load: Failed to fetch dynamically imported module: blockr.missing/missing_plugin.js",
      "Core opens no board without these modules, since saving the board would lose what it holds for their plugins and board options.",
    ].join("\n");
    await expect(started.ready).rejects.toThrow(why);
    reported.restore();

    expect(el.firstElementChild?.getAttribute("role")).toBe("alert");
    expect(el.textContent).toBe(why);
    expect(reported.errors().map((line) => line.message)).toEqual([why]);
    expect(started.core()).toBeUndefined();
    expect(basic.renders).toHaveLength(0);
    expect(r.evaluations()).toEqual([]);
  });

  test("opens no board where a plugin class disagrees with R about whether its plugin is the app's frontend or its storage plugin, naming each module with its package", async () => {
    const GRID = { package: "blockr.test", id: "grid_plugin" };
    const DRIVE = { package: "blockr.test", id: "drive_plugin" };
    // The line of each module that core refuses, by the id of its class.
    const line = ({ id }: { readonly id: string }, why: string): string =>
      `The module blockr.test/${id}.js of blockr.test defines a plugin class that core refuses: The plugin class "${id} of blockr.test" ${why}`;
    const cases = [
      // The classes of the package draw the page and save the board, while
      // the package's plugins extend neither frontend_plugin nor
      // storage_plugin in R. So R runs core's basic frontend and its storage
      // plugin beside them, and says so of core's alone.
      {
        reply: withPlugins({ "blockr.test": { grid_plugin: { name: "Grid" }, drive_plugin: { name: "Drive" } } }),
        served: {
          [pluginUrl(GRID)]: classModule({ frontend: { render: () => undefined } }),
          [pluginUrl(DRIVE)]: classModule({ storage: { controls: () => [] } }),
        },
        why: [
          line(GRID, "has a frontend, but its entry in R's reply does not say that R runs its plugin as the app's frontend. R says so only where the class extends frontend_plugin in R."),
          line(DRIVE, "has a storage, but its entry in R's reply does not say that R runs its plugin as the app's storage plugin. R says so only where the class extends storage_plugin in R."),
        ],
      },
      // The package's plugins extend both in R, so R runs them in place of
      // core's, while their classes neither draw the page nor save the board.
      {
        reply: withPlugins(
          { "blockr.test": { grid_plugin: { name: "Grid", frontend: true }, drive_plugin: { name: "Drive", storage: true } } },
          withoutPlugins(hello, BASIC_FRONTEND, FILE_STORAGE),
        ),
        served: { [pluginUrl(GRID)]: classModule(), [pluginUrl(DRIVE)]: classModule() },
        why: [
          line(GRID, "has no frontend, but its entry in R's reply says that R runs its plugin as the app's frontend. R says so where the class extends frontend_plugin in R."),
          line(DRIVE, "has no storage, but its entry in R's reply says that R runs its plugin as the app's storage plugin. R says so where the class extends storage_plugin in R."),
        ],
      },
    ];

    for (const { reply, served, why } of cases) {
      const r = playedR();
      const el = document.createElement("div");
      const basic = frontEnd();
      const modules: Readonly<Record<string, unknown>> = { ...CORE, [BASIC]: basic.exports, ...served };
      const reported = logged();
      const started = startPage({
        el,
        transport: r.transport,
        loader: {
          importer: (url) =>
            Object.hasOwn(modules, url)
              ? Promise.resolve(modules[url])
              : Promise.reject(new TypeError(`Failed to fetch dynamically imported module: ${url}`)),
          stylesheet: () => Promise.resolve(),
        },
        measure: { info: () => null, watch: () => () => undefined },
      });
      r.session(reply);
      await tick();
      r.options();

      const message = [...why, "Core opens no board without these modules, since saving the board would lose what it holds for their plugins and board options."].join("\n");
      await expect(started.ready).rejects.toThrow(message);
      reported.restore();

      expect(el.firstElementChild?.getAttribute("role")).toBe("alert");
      expect(el.textContent).toBe(message);
      expect(reported.errors().map((logLine) => logLine.message)).toEqual([message]);
      expect(started.core()).toBeUndefined();
      expect(basic.renders).toHaveLength(0);
      expect(r.evaluations()).toEqual([]);
    }
  });

  test("raises the notification that names what the store dropped before the frontend draws, which reads it as it draws", async () => {
    const seen: (readonly string[])[] = [];
    const front = basicModule({
      render({ core }) {
        seen.push(core.notifications.get().map(notificationCode));
      },
    });
    const filter = { registry_id: { package: "blockr.dplyr", id: "filter_block" }, version: 1, state: {}, name: "Filter", locked: null };
    const dropping: HelloReply = {
      ...hello,
      board: { ...hello.board, board: { ...hello.board.board, blocks: { ...hello.board.board.blocks, x: filter } } },
    };
    const s = setup({ [BASIC]: front });
    s.r.session(dropping);
    await tick();
    s.r.options();
    const core = await s.started.ready;

    expect(seen).toEqual([["board_objects_dropped"]]);
    expect(held(core)).toEqual([
      {
        severity: "warning",
        message: 'The board opened without the block "Filter", since this app lacks the class filter_block of blockr.dplyr.',
        source: { kind: "core", code: "board_objects_dropped" },
      },
    ]);
  });

  test("refuses to start where R speaks another major of the protocol", async () => {
    let failed: Error | undefined;
    const s = setup({}, { fail: (error) => (failed = error) });
    s.r.session({ ...hello, protocol: "2.0" });
    await expect(s.started.ready).rejects.toThrow("R speaks version 2.0 of the wire protocol, where this page speaks 1.0.");
    expect(failed?.message).toContain("Reload the page");
    expect(s.r.kinds()).toEqual(["hello"]);
  });

  test("leaves the page with the errors alone where the store refuses the opening board, for the deployment to fix", async () => {
    const r = playedR();
    const el = document.createElement("div");
    const basic = frontEnd();
    const reported = logged();
    const started = startPage({
      el,
      transport: r.transport,
      loader: {
        importer: (url) =>
          url === BASIC
            ? Promise.resolve(basic.exports)
            : Object.hasOwn(CORE, url)
              ? Promise.resolve(CORE[url])
              : Promise.reject(new TypeError(`No module at ${url}.`)),
        stylesheet: () => Promise.resolve(),
      },
      measure: { info: () => null, watch: () => () => undefined },
    });
    r.session({ ...hello, board: unfit() });
    await tick();
    r.options();
    await expect(started.ready).rejects.toThrow(unfitness);
    reported.restore();

    expect(el.children).toHaveLength(1);
    expect(el.firstElementChild?.getAttribute("role")).toBe("alert");
    expect(el.textContent).toBe(unfitness);
    expect(basic.renders).toHaveLength(0);
    expect(r.evaluations()).toEqual([]);
  });

  test("shows the loading note in an element that holds no element, and keeps the one that R's page holds, until the frontend draws", async () => {
    const page = (el: HTMLElement) => {
      const r = playedR();
      const basic = frontEnd();
      const started = startPage({
        el,
        transport: r.transport,
        loader: {
          importer: (url) =>
            url === BASIC
              ? Promise.resolve(basic.exports)
              : Object.hasOwn(CORE, url)
                ? Promise.resolve(CORE[url])
                : Promise.reject(new TypeError(`No module at ${url}.`)),
          stylesheet: () => Promise.resolve(),
        },
        measure: { info: () => null, watch: () => () => undefined },
      });
      return { r, started };
    };

    const empty = document.createElement("div");
    page(empty);
    expect(empty.children).toHaveLength(1);
    expect(empty.firstElementChild?.getAttribute("role")).toBe("status");
    expect(empty.querySelector("progress")?.getAttribute("aria-label")).toBe("Loading the board");
    expect(empty.textContent).toBe("Loading the board…");

    // Core keeps the note that R's page holds, so that its fade-in goes on.
    const el = document.createElement("div");
    const note = loadingNote();
    el.append(note);
    const { r, started } = page(el);
    expect(el.firstElementChild).toBe(note);

    r.session();
    await tick();
    r.options();
    await started.ready;
    expect(el.textContent).toBe("Iris review");
  });

  test("keeps the loading note while the frontend's render() waits, and removes it once render() has returned, where the frontend left it", async () => {
    const r = playedR();
    const el = document.createElement("div");
    let draw = (): void => undefined;
    const drawing = new Promise<void>((resolve) => {
      draw = resolve;
    });
    const seen: string[] = [];
    // A frontend that asks for something before it draws, and draws without
    // React, adding to what the element holds.
    const frontend: FrontendModule = {
      async render({ el: into }) {
        seen.push(into.textContent);
        await drawing;
        const board = document.createElement("main");
        board.textContent = "Drawn";
        into.append(board);
      },
    };
    const started = startPage({
      el,
      transport: r.transport,
      loader: {
        importer: (url) =>
          url === BASIC
            ? Promise.resolve(basicModule(frontend))
            : Object.hasOwn(CORE, url)
              ? Promise.resolve(CORE[url])
              : Promise.reject(new TypeError(`No module at ${url}.`)),
        stylesheet: () => Promise.resolve(),
      },
      measure: { info: () => null, watch: () => () => undefined },
    });
    r.session();
    await tick();
    r.options();
    await tick(50);

    expect(seen).toEqual(["Loading the board…"]);
    expect(el.textContent).toBe("Loading the board…");

    draw();
    await started.ready;
    expect(el.children).toHaveLength(1);
    expect(el.textContent).toBe("Drawn");
  });
});

describe("a board opened later", () => {
  const named = (name: string): string => JSON.stringify({ ...hello.board, board: { ...hello.board.board, name } });

  // Starts the page on the reply given, whose blockr options R holds none of.
  async function started(modules: Readonly<Record<string, unknown>>, reply: HelloReply = hello, given: Partial<StartOptions> = {}) {
    const s = setup(modules, given);
    s.r.session(reply);
    await tick();
    s.r.options();
    const core = await s.started.ready;
    return { ...s, core };
  }

  // Opens the board through the store's open(), with the options given, and
  // answers the hello with which core starts again. Without text, it opens the
  // board that R sent.
  async function reopen(
    s: Setup,
    core: CoreApi,
    text: string | undefined,
    reply: HelloReply = hello,
    opts?: Parameters<CoreApi["store"]["open"]>[1],
  ): Promise<unknown> {
    const opening = core.store.open(text, opts);
    await tick();
    s.r.answer(reply);
    return opening;
  }

  test("keeps the page's logger, which core set up as the first board opened", async () => {
    const basic = frontEnd();
    const s = await started({ [BASIC]: basic.exports });
    const before = currentLogging();
    expect(before).toEqual({ lowest: "info", logger: consoleLogger });

    await reopen(s, s.core, named("Later"));

    expect(s.started.core()?.store.board().name).toBe("Later");
    expect(currentLogging()).toBe(before);
  });

  test("is checked by the store on the page first, so that a board it refuses leaves the page as it was, with the reason, which core tells the user and logs at debug", async () => {
    const basic = frontEnd();
    // The app runs a plugin of a class whose state must hold a zoom, as R's
    // board does.
    const s = await started(
      {
        [BASIC]: basic.exports,
        [pluginUrl({ package: "test.pkg", id: "strict_plugin" })]: classModule({
          state: { schema: { type: "object", required: ["zoom"] }, default: { zoom: 1 } },
        }),
      },
      withPlugins({ "test.pkg": { strict_plugin: { name: "Strict", state: { zoom: 1 } } } }),
    );
    const sent = s.r.sent.length;
    const reported = logged();

    await expect(s.core.store.open("{")).rejects.toThrow("The store refused to open the board\n- The text holds no JSON");
    const strict = JSON.stringify({
      ...hello.board,
      board: { ...hello.board.board, plugins: { "test.pkg": { strict_plugin: { state: {}, version: 1 } } } },
    });
    await expect(s.core.store.open(strict)).rejects.toThrow('The state of the plugin "strict_plugin of test.pkg"');
    await expect(s.core.store.open(JSON.stringify(unfit()))).rejects.toThrow(unfitness);
    // The same board again, whose refusal core raises anew, so that a
    // frontend that has shown it shows it again.
    const heard: string[][] = [];
    s.core.notifications.subscribe((all) => {
      heard.push(all.filter((n) => notificationCode(n) === "board_open_failed").map((n) => n.message));
    });
    await expect(s.core.store.open("{")).rejects.toThrow("The store refused to open the board\n- The text holds no JSON");
    reported.restore();

    expect(s.r.sent.slice(sent)).toEqual([]);
    expect(basic.renders).toHaveLength(1);
    expect(basic.renders[0]?.signal.aborted).toBe(false);
    expect(s.el.textContent).toBe("Iris review");
    expect(s.started.core()).toBe(s.core);
    // Core tells the user why it refused each board, in a notification that
    // concerns the board, with the reason that open() rejects with.
    const failed = s.core.notifications.get().filter((n) => notificationCode(n) === "board_open_failed");
    expect(failed.map((n) => [n.severity, n.source, n.about])).toEqual(
      Array.from({ length: 3 }, () => ["error", { kind: "core", code: "board_open_failed" }, undefined]),
    );
    // The board that holds no JSON comes last, since core raised it anew.
    expect(failed.map((n) => n.message)).toEqual([
      expect.stringContaining('The state of the plugin "strict_plugin of test.pkg"'),
      expect.stringContaining(unfitness),
      expect.stringMatching(/^The store refused to open the board\n- The text holds no JSON/),
    ]);
    expect(heard.map((messages) => messages.length)).toEqual([2, 3]);
    // Core logs each refusal at debug, in the order the boards came.
    expect(reported.lines().map((line) => [line.level, line.package, line.message])).toEqual(
      [failed[2], failed[0], failed[1], failed[2]].map((n) => ["debug", "blockr.core", n?.message]),
    );
    s.core.store.apply({ name: "Still open" });
    expect(s.core.store.board().name).toBe("Still open");
  });

  test("hands why the store on the page refused the board to the notifier of open(), as core would raise it, and core raises none, while open() still rejects with the reason", async () => {
    const basic = frontEnd();
    const s = await started({ [BASIC]: basic.exports });
    const sent = s.r.sent.length;
    const taken: (readonly Notification[])[] = [];
    const notifier = (notifications: readonly Notification[]): void => {
      taken.push(notifications);
    };
    const refusal = "The store refused to open the board\n- The text holds no JSON";
    const reported = logged();

    await expect(s.core.store.open("{", { notifier })).rejects.toThrow(refusal);
    const failed = (): Notification[] => s.core.notifications.get().filter((n) => notificationCode(n) === "board_open_failed");
    expect(failed()).toEqual([]);
    expect(taken.map((notifications) => notifications.map((n) => [n.severity, n.source, n.about]))).toEqual([
      [["error", { kind: "core", code: "board_open_failed" }, undefined]],
    ]);
    expect(taken[0]?.[0]?.message).toMatch(/^The store refused to open the board\n- The text holds no JSON/);

    // Without a notifier, core raises the same notification, with the same
    // id.
    await expect(s.core.store.open("{")).rejects.toThrow(refusal);
    expect(failed()).toEqual(taken[0]);
    // A notifier that is no function is refused at once.
    await expect(s.core.store.open("{", { notifier: "quiet" as never })).rejects.toThrow(
      new TypeError("The `notifier` of open() is a function."),
    );
    reported.restore();

    expect(s.r.sent.slice(sent)).toEqual([]);
    expect(s.started.core()).toBe(s.core);
    expect(reported.lines().map((line) => line.level)).toEqual(["debug", "debug"]);
  });

  test("ends everything core ran for the board with one abort, and starts core again as the page starts, once R has answered another hello", async () => {
    const events: string[] = [];
    const runs: { core: CoreApi; signal: AbortSignal }[] = [];
    const running = classModule({
      start({ core, signal }) {
        events.push("blockr.notes starts");
        runs.push({ core, signal });
        signal.addEventListener("abort", () => events.push("blockr.notes ends"));
        return undefined;
      },
    });
    const drawn = gate();
    const hold: { wait?: Promise<void> } = {};
    const renders: { core: CoreApi; signal: AbortSignal }[] = [];
    const front = basicModule({
      async render({ el, core, signal }) {
        renders.push({ core, signal });
        signal.addEventListener("abort", () => events.push("the frontend ends"));
        core.scheduler.demand("frontend", (board) => Object.keys(board.blocks));
        el.textContent = core.store.board().name;
        await hold.wait;
        return () => events.push("the frontend cleans up");
      },
    });
    const notes = withPlugins({ "blockr.notes": { notes_plugin: { name: "Notes" } } });
    const s = await started({ [pluginUrl({ package: "blockr.notes", id: "notes_plugin" })]: running, [BASIC]: front }, notes);
    await s.r.evaluateAll();
    const top = Math.max(...Object.keys(s.core.store.board().blocks).map((id) => s.core.scheduler.status(id)?.revision ?? 0));
    const sent = s.r.sent.length;

    hold.wait = drawn.opened;
    const opening = s.core.store.open(named("Opened"));
    await tick();

    // One abort ended what core ran for the board, and core waits for R to
    // answer the hello with which it starts again.
    expect([...events].sort()).toEqual(
      ["blockr.notes starts", "blockr.notes ends", "the frontend ends", "the frontend cleans up"].sort(),
    );
    expect(s.r.sent.slice(sent).map((request) => request.kind)).toEqual(["hello"]);
    expect(s.started.core()).toBeUndefined();
    expect(s.el.textContent).toBe("Loading the board…");
    expect(() => {
      s.core.store.apply({ name: "Late" });
    }).toThrow("Another board opened in a new store, so this store changes its board no more.");

    s.r.answer(notes);
    await tick(100);
    const next = s.started.core();
    expect(next).toBeDefined();
    expect(next).not.toBe(s.core);
    expect(next?.store).not.toBe(s.core.store);
    expect(next?.store.board().name).toBe("Opened");
    expect(next?.store.canUndo()).toBe(false);
    expect(renders.map((entry) => entry.core)).toEqual([s.core, next]);
    expect(s.el.textContent).toBe("Opened");
    // The scheduler holds its evaluations until render() has resolved.
    expect(s.r.sent.slice(sent).map((request) => request.kind)).toEqual(["hello"]);

    drawn.open();
    expect(await opening).toEqual([]);
    // The plugin starts again once the frontend has rendered.
    expect(runs.map((entry) => entry.core)).toEqual([s.core, next]);
    expect(runs[1]?.signal.aborted).toBe(false);
    await tick(100);
    const evaluated = s.r.evaluations().filter((request) => s.r.sent.indexOf(request) >= sent);
    expect(evaluated.length).toBeGreaterThan(0);
    // Every revision of the board that opened is above any the page gave, and
    // R forgets nothing, since the hello dropped every result.
    for (const request of evaluated) expect(request.revision).toBeGreaterThan(top);
    expect(s.r.kinds()).not.toContain("forget");
  });

  test("finds nothing of the board before: no demand, subscription or mount that its frontend or a plugin made", async () => {
    const heard: string[] = [];
    const mounted: AbortSignal[] = [];
    let starts = 0;
    const running = classModule({
      start({ core }) {
        const at = ++starts;
        core.store.subscribe(() => heard.push(`plugin ${String(at)} hears the store`));
        core.scheduler.subscribe(() => heard.push(`plugin ${String(at)} hears the scheduler`));
        // As the page starts, it demands c, which nothing demands later.
        if (at === 1) core.scheduler.demand("blockr.notes", ["c"]);
        return undefined;
      },
    });
    let renders = 0;
    const front = basicModule({
      render({ el, core }) {
        const at = ++renders;
        core.store.subscribe(() => heard.push(`frontend ${String(at)} hears the store`));
        core.scheduler.subscribe(() => heard.push(`frontend ${String(at)} hears the scheduler`));
        core.scheduler.demand("frontend", at === 1 ? ["b"] : ["a"]);
        const card = document.createElement("div");
        el.append(card);
        core.mountBlock(card, "b");
        return undefined;
      },
    });
    const head = {
      api: 1,
      default: {
        render({ signal }: { signal: AbortSignal }) {
          mounted.push(signal);
        },
      },
    };
    const notes = withPlugins({ "blockr.notes": { notes_plugin: { name: "Notes" } } });
    const s = await started(
      { [pluginUrl({ package: "blockr.notes", id: "notes_plugin" })]: running, [BASIC]: front, "blockr.core/head-block.js?v=9a41f2c7": head },
      notes,
    );
    await s.r.evaluateAll();
    expect(new Set(s.r.evaluations().map((request) => request.block))).toEqual(new Set(["a", "b", "c"]));
    expect(mounted).toHaveLength(1);

    await reopen(s, s.core, named("Opened"), notes);
    const sent = s.r.sent.length;
    await s.r.evaluateAll();
    const next = s.started.core();
    heard.length = 0;
    next?.store.apply({ blocks: { mod: { a: { name: "Renamed" } } } });
    next?.scheduler.invalidate("a");
    await tick(100);

    // What the first frontend and the first plugin held heard nothing, and
    // demanded nothing of the board that opened.
    expect([...new Set(heard)].sort()).toEqual([
      "frontend 2 hears the scheduler",
      "frontend 2 hears the store",
      "plugin 2 hears the scheduler",
      "plugin 2 hears the store",
    ]);
    expect(new Set(s.r.evaluations().filter((request) => s.r.sent.indexOf(request) >= sent).map((request) => request.block))).toEqual(
      new Set(["a"]),
    );
    expect(mounted).toHaveLength(2);
    expect(mounted[0]?.aborted).toBe(true);
    expect(mounted[1]?.aborted).toBe(false);
    // R answered the hello with which core started again, and the page sent
    // two hellos in one session.
    expect(s.r.kinds().filter((kind) => kind === "hello")).toHaveLength(2);
  });

  test("opens no board through the store of a board before, and opens them one at a time", async () => {
    const basic = frontEnd();
    const s = await started({ [BASIC]: basic.exports });

    const first = s.core.store.open(named("First"));
    const second = s.core.store.open(named("Second"));
    await tick();
    s.r.answer();
    await first;
    await expect(second).rejects.toThrow("Another board opened since, so this store opens no board.");
    expect(s.started.core()?.store.board().name).toBe("First");
    expect(s.r.kinds().filter((kind) => kind === "hello")).toHaveLength(2);
  });

  test("that fails to open after all opens the board before in the new store, and open() rejects with the reason, which core tells the user, whatever notifier the caller passed, and logs at debug", async () => {
    // A plugin class whose module the first session serves with a schema that
    // a zoom of any kind fits, and the next, as after R restarts with the
    // package rebuilt, with one that only a number fits, so that the board
    // checks as the page holds it but fails to open as core starts again.
    const lax = classModule({
      state: { schema: { type: "object", properties: { zoom: {} } }, default: { zoom: 1 } },
    });
    const strict = classModule({
      state: { schema: { type: "object", properties: { zoom: { type: "number" } as JsonSchema } }, default: { zoom: 1 } },
    });
    const basic = frontEnd();
    const reply = withPlugins({ "blockr.strict": { zoom_plugin: { name: "Zoom", state: { zoom: 1 } } } });
    const entry = reply.plugins.find((each) => each.package === "blockr.strict" && each.id === "zoom_plugin");
    if (entry === undefined) throw new Error("The reply names no zoom plugin.");
    const rebuilt: HelloReply = {
      ...reply,
      plugins: reply.plugins.map((each) => (each === entry ? { ...entry, module: `${entry.module}?v=2` } : each)),
    };
    const s = await started({ [entry.module]: lax, [`${entry.module}?v=2`]: strict, [BASIC]: basic.exports }, reply);
    s.core.store.apply({ name: "Kept" });
    const board = JSON.stringify({
      ...hello.board,
      board: { ...hello.board.board, plugins: { "blockr.strict": { zoom_plugin: { state: { zoom: "big" }, version: 1 } } } },
    });

    const reported = logged();
    const taken: (readonly Notification[])[] = [];
    const opening = reopen(s, s.core, board, rebuilt, {
      notifier: (notifications) => {
        taken.push(notifications);
      },
    });
    await expect(opening).rejects.toThrow('The state of the plugin "zoom_plugin of blockr.strict"');
    reported.restore();
    expect(taken).toEqual([]);

    expect(s.started.core()?.store.board().name).toBe("Kept");
    expect(basic.renders).toHaveLength(2);
    expect(basic.renders[1]?.signal.aborted).toBe(false);
    expect(s.el.textContent).toBe("Kept");
    // The opening has ended the code that called open(), so core tells the
    // user itself, in a notification that concerns the board.
    const failed = s.started.core()?.notifications.get().filter((n) => notificationCode(n) === "board_open_failed") ?? [];
    expect(failed.map((n) => [n.source, n.about])).toEqual([[{ kind: "core", code: "board_open_failed" }, undefined]]);
    expect(failed[0]?.message).toMatch(
      /^The board did not open, so core opened the board before it again: .*The state of the plugin "zoom_plugin of blockr\.strict"/s,
    );
    expect(reported.lines().map((line) => [line.level, line.package, line.message])).toEqual([["debug", "blockr.core", failed[0]?.message]]);
  });

  // An app whose head block's class is at version 2 of its state, and whose
  // UI module converts the n of version 1, a string, into a number.
  // It gives the URL of that module, R's reply to hello, whose board records
  // the head block at version 2, and the modules that the page starts with.
  // It also gives the text of a board named "Older", which records the head
  // block at version 1, with an n of "3".
  function migratingHead() {
    const entry = hello.block_registry.find((each) => each.package === "blockr.core" && each.id === "head_block");
    if (entry === undefined) throw new Error("The fixture has no head block.");
    // The board of the head block's blocks at the version given.
    const at = (version: number, n?: string): JsonBoard["board"]["blocks"] =>
      Object.fromEntries(
        Object.entries(hello.board.board.blocks).map(([id, block]) => [
          id,
          block.registry_id.package === "blockr.core" && block.registry_id.id === "head_block"
            ? { ...block, version, state: n === undefined ? block.state : { ...block.state, n } }
            : block,
        ]),
      );
    const versioned: HelloReply = {
      ...hello,
      block_registry: hello.block_registry.map((each) => (each === entry ? { ...entry, version: 2 } : each)),
      board: { ...hello.board, board: { ...hello.board.board, blocks: at(2) } },
    };
    const head = {
      api: 1,
      default: { render: () => undefined },
      migrate: (state: Record<string, Json>, version: number) => ({ ...state, n: version === 1 ? Number(state.n) : state.n }),
    };
    const old = JSON.stringify({ ...hello.board, board: { ...hello.board.board, name: "Older", blocks: at(1, "3") } });
    return { module: entry.module, versioned, modules: { [BASIC]: frontEnd().exports, [entry.module]: head }, old };
  }

  test("migrates a block's state by the migrate that its class's UI module exports, which core imports before the board opens", async () => {
    const { module, versioned, modules, old } = migratingHead();
    const s = await started(modules, versioned);
    const imported = s.imported.length;

    // R's board records the head block at version 2, so the store migrates
    // nothing, and core imports no UI module for it.
    expect(s.imported.filter((url) => url === module)).toEqual([]);

    await reopen(s, s.core, old, versioned);
    const next = s.started.core();
    const opened = Object.values(next?.store.board().blocks ?? {}).find((block) => block.registry_id === interned("blockr.core", "head_block"));

    expect(next?.store.board().name).toBe("Older");
    expect(opened?.state.n).toBe(3);
    // Once, for the check on the page and the opening alike.
    expect(s.imported.slice(imported)).toEqual([module]);
  });

  test("checks and reads a board through the store that CoreApi gives with the migrate that core imports for it, opening nothing", async () => {
    const { module, versioned, modules, old } = migratingHead();
    const s = await started(modules, versioned);
    const imported = s.imported.length;
    const board = s.core.store.board();
    const sent = s.r.sent.length;

    // The head block's class takes a whole number as n.
    // Without the migration, the store would refuse the n of "3" that the
    // text holds.
    await expect(s.core.store.check(old)).resolves.toEqual([]);
    const read = await s.core.store.read(old);
    const pasted = Object.values(read.board.blocks).find((block) => block.registry_id === interned("blockr.core", "head_block"));

    expect(read.board.name).toBe("Older");
    expect(pasted?.state.n).toBe(3);
    expect(read.dropped).toEqual([]);
    // Once, for the check and the read alike.
    expect(s.imported.slice(imported)).toEqual([module]);
    // The board on the page stays open, and core sent R nothing.
    expect(s.started.core()).toBe(s.core);
    expect(s.core.store.board()).toBe(board);
    expect(s.r.sent.slice(sent)).toEqual([]);
  });

  test("tells the user what the store's read() that CoreApi gives leaves out of a board, anew for each read, or hands that to the read's notifier", async () => {
    const s = await started({ [BASIC]: frontEnd().exports });
    const board = s.core.store.board();
    // A copied board with a block whose class the app lacks, of a package
    // that R did not load.
    const filter = { registry_id: { package: "blockr.dplyr", id: "filter_block" }, version: 1, state: {}, name: "Filter", locked: null };
    const copied = JSON.stringify({
      ...hello.board,
      packages: { ...hello.board.packages, "blockr.dplyr": "0.1.4" },
      board: { ...hello.board.board, name: "Copied", blocks: { ...hello.board.board.blocks, x: filter } },
    });
    const dropped = (): Notification[] => s.core.notifications.get().filter((n) => notificationCode(n) === "board_objects_dropped");
    const taken: (readonly Notification[])[] = [];
    const notifier = (notifications: readonly Notification[]): void => {
      taken.push(notifications);
    };

    // The read's notifier takes the notification, and core raises none.
    const read = await s.core.store.read(copied, { notifier });
    expect(read.board.name).toBe("Copied");
    expect(Object.hasOwn(read.board.blocks, "x")).toBe(false);
    expect(read.dropped).toEqual([
      { about: { package: "blockr.dplyr", version: "0.1.4" }, package: "blockr.dplyr" },
      { about: { block: "x", name: "Filter", registry_id: { package: "blockr.dplyr", id: "filter_block" } }, package: "blockr.dplyr" },
    ]);
    expect(dropped()).toEqual([]);
    expect(taken.map((notifications) => notifications.map(({ severity, message, source, about }) => ({ severity, message, source, about })))).toEqual([
      [
        {
          severity: "warning",
          message: 'The block "Filter" was left out, since this app lacks the package blockr.dplyr 0.1.4.',
          source: { kind: "core", code: "board_objects_dropped" },
          about: undefined,
        },
      ],
    ]);

    // Without a notifier, core raises the same notification, with the same
    // id, which concerns the board.
    await s.core.store.read(copied);
    expect(dropped()).toEqual(taken[0]);
    // Core raises it anew for the next read, so that a frontend that has
    // shown it shows it again.
    const heard: number[] = [];
    s.core.notifications.subscribe((all) => {
      heard.push(all.filter((n) => notificationCode(n) === "board_objects_dropped").length);
    });
    await s.core.store.read(copied);
    expect(heard).toEqual([0, 1]);
    expect(dropped()).toEqual(taken[0]);

    // A read that leaves nothing out raises nothing and hands the notifier
    // nothing.
    const whole = JSON.stringify({ ...hello.board, board: { ...hello.board.board, name: "Whole" } });
    await expect(s.core.store.read(whole, { notifier })).resolves.toMatchObject({ dropped: [] });
    await s.core.store.read(whole);
    expect(taken).toHaveLength(1);
    expect(heard).toEqual([0, 1]);
    // A notifier that is no function is refused at once.
    await expect(s.core.store.read(copied, { notifier: "quiet" as never })).rejects.toThrow(
      new TypeError("The `notifier` of read() is a function."),
    );
    expect(heard).toEqual([0, 1]);
    // The board on the page stays open.
    expect(s.started.core()).toBe(s.core);
    expect(s.core.store.board()).toBe(board);
  });

  test("says what the store's read() that CoreApi gives leaves out and why, in a sentence for each kind of object, with each block by its name", async () => {
    const s = await started({ [BASIC]: frontEnd().exports });
    const block = (pkg: string, id: string, name: string) => ({ registry_id: { package: pkg, id }, version: 1, state: {}, name, locked: null });
    // A copied board with blocks of two packages that R did not load and the
    // state of a plugin of a third such package. It lists a fourth such
    // package, which nothing on the board comes from, so the warning leaves
    // it out. The board also holds a block whose class blockr.core lacks, the
    // state of a plugin that the app does not run, two board options of
    // blockr.core that no package defines, and a board option of a fifth
    // package that R did not load, which the warning names for it.
    const copied = JSON.stringify({
      ...hello.board,
      packages: {
        ...hello.board.packages,
        "blockr.dplyr": "0.1.4",
        "blockr.ggplot": "0.2.0",
        "blockr.dock": "0.3.0",
        "blockr.io": "0.1.0",
        "blockr.shade": "0.4.0",
      },
      board: {
        ...hello.board.board,
        blocks: {
          ...hello.board.board.blocks,
          x: block("blockr.dplyr", "filter_block", "Filter"),
          p: block("blockr.ggplot", "plot_block", "Plot"),
          y: block("blockr.dplyr", "arrange_block", "Arrange"),
          z: block("blockr.core", "gone_block", "Gone"),
        },
        plugins: { "blockr.dock": { dock_plugin: { state: {}, version: 1 } }, "blockr.gone": { gone_plugin: { state: {}, version: 1 } } },
        options: {
          ...hello.board.board.options,
          "blockr.core": {
            ...hello.board.board.options["blockr.core"],
            zoom: { value: 2, version: 1 },
            tilt: { value: 0, version: 1 },
          },
          "blockr.shade": { shade: { value: 1, version: 1 } },
        },
      },
    });
    const taken: string[] = [];

    await s.core.store.read(copied, {
      notifier(notifications) {
        taken.push(...notifications.map((notification) => notification.message));
      },
    });
    expect(taken).toEqual([
      [
        'The blocks "Filter", "Plot", "Arrange" and "Gone" were left out, since this app lacks the packages blockr.dplyr 0.1.4 and blockr.ggplot 0.2.0 and the class gone_block of blockr.core.',
        'The states of the plugins "dock_plugin of blockr.dock" and "gone_plugin of blockr.gone" were left out, since this app does not run them.',
        'The value of the board option "shade of blockr.shade" was left out, since this app lacks the package blockr.shade 0.4.0.',
        'The values of the board options "zoom of blockr.core" and "tilt of blockr.core" were left out, since no package of this app defines them.',
        "This app lacks the package blockr.dock 0.3.0.",
      ].join("\n"),
    ]);
  });

  test("shows why where R refuses the hello with which core starts again", async () => {
    let failed: Error | undefined;
    const s = await started({ [BASIC]: frontEnd().exports }, hello, { fail: (error) => (failed = error) });

    const opening = s.core.store.open(named("Opened"));
    await tick();
    s.r.answer({ ...hello, protocol: "2.0" });
    await expect(opening).rejects.toThrow("R speaks version 2.0 of the wire protocol");
    expect(failed?.message).toContain("Reload the page");
    expect(s.started.core()).toBeUndefined();
  });

  test("asks the storage plugin for no board as it opens, since only the page's start names one", async () => {
    const storage = session((_, loaded) => Promise.resolve({ text: named("From the URL"), loaded }));
    const s = await started({ [pluginUrl(SESSION)]: storage.exports, [BASIC]: frontEnd().exports }, withSession());
    expect(s.core.store.board().name).toBe("From the URL");

    await reopen(s, s.core, named("Opened"), withSession());

    expect(s.started.core()?.store.board().name).toBe("Opened");
    expect(storage.loads).toHaveLength(1);
  });

  test("is the board that R sent where open() is given no text, as a storage plugin's New opens it, with an empty undo history and no load() of the storage plugin", async () => {
    // The page opens the board that the storage plugin names in place of R's.
    // Then a plugin opens another board, which the user edits.
    const storage = session((_, loaded) => Promise.resolve({ text: named("From the URL"), loaded }));
    const s = await started({ [pluginUrl(SESSION)]: storage.exports, [BASIC]: frontEnd().exports }, withSession());
    await reopen(s, s.core, named("Opened"), withSession());
    const opened = s.started.core();
    if (opened === undefined) throw new Error("No board opened.");
    opened.store.apply({ name: "Edited" });
    expect(opened.store.canUndo()).toBe(true);
    const sent = s.r.sent.length;

    expect(await reopen(s, opened, undefined, withSession())).toEqual([]);

    // Core started again with a hello, and opened the board of R's reply to
    // it in a new store.
    expect(s.r.sent[sent]?.kind).toBe("hello");
    const next = s.started.core();
    expect(next).not.toBe(opened);
    expect(next?.store.board().name).toBe("Iris review");
    expect(Object.keys(next?.store.board().blocks ?? {})).toEqual(Object.keys(hello.board.board.blocks));
    expect(next?.store.canUndo()).toBe(false);
    expect(s.el.textContent).toBe("Iris review");
    expect(storage.loads).toHaveLength(1);
    // Core called loaded() once, as the page started.
    expect(storage.loadeds).toEqual([{ opened: true, board: "From the URL" }]);
  });

  test("is the board that R sent under the load lock, which refuses the text of every other board", async () => {
    const locked: HelloReply = { ...hello, lock: { board: false, load: true } };
    const s = await started({ [BASIC]: frontEnd().exports }, locked);
    s.core.store.apply({ name: "Edited" });
    const refusal = "The load lock fixes the app to its opening board, so the store opens no other board.";
    const reported = logged();

    await expect(s.core.store.check(named("Other"))).rejects.toThrow(refusal);
    await expect(s.core.store.open(named("Other"))).rejects.toThrow(refusal);
    expect(s.started.core()).toBe(s.core);
    await expect(s.core.store.check()).resolves.toEqual([]);
    await reopen(s, s.core, undefined, locked);
    reported.restore();

    const next = s.started.core();
    expect(next).not.toBe(s.core);
    expect(next?.store.board().name).toBe("Iris review");
    expect(next?.store.canUndo()).toBe(false);
  });

  test("leaves the page as it was where the store on the page refuses the board that R sent, with the reason, which core tells the user", async () => {
    // The app script's board holds values of the wrong shape. The page never
    // opened it, since the storage plugin named another board.
    const storage = session((_, loaded) => Promise.resolve({ text: named("From the URL"), loaded }));
    const s = await started(
      { [pluginUrl(SESSION)]: storage.exports, [BASIC]: frontEnd().exports },
      withSession({ ...hello, board: unfit() }),
    );
    expect(s.core.store.board().name).toBe("From the URL");
    const sent = s.r.sent.length;
    const reported = logged();

    await expect(s.core.store.open()).rejects.toThrow(unfitness);
    reported.restore();

    expect(s.r.sent.slice(sent)).toEqual([]);
    expect(s.started.core()).toBe(s.core);
    expect(s.el.textContent).toBe("From the URL");
    const failed = s.core.notifications.get().filter((n) => notificationCode(n) === "board_open_failed");
    expect(failed.map((n) => [n.severity, n.source, n.about])).toEqual([["error", { kind: "core", code: "board_open_failed" }, undefined]]);
    expect(failed[0]?.message).toContain(unfitness);
    s.core.store.apply({ name: "Still open" });
    expect(s.core.store.board().name).toBe("Still open");
  });

  test("that is the board that R sent and fails to open after all opens no board under the load lock, which refuses the board before, and shows why", async () => {
    // As above, the module of a plugin class that the next session serves
    // takes only a number as the zoom, while R's board holds a string.
    const lax = classModule({
      state: { schema: { type: "object", properties: { zoom: {} } }, default: { zoom: 1 } },
    });
    const strict = classModule({
      state: { schema: { type: "object", properties: { zoom: { type: "number" } as JsonSchema } }, default: { zoom: 1 } },
    });
    const reply: HelloReply = {
      ...withPlugins({ "blockr.strict": { zoom_plugin: { name: "Zoom", state: { zoom: "big" } } } }),
      lock: { board: false, load: true },
    };
    const entry = reply.plugins.find((each) => each.package === "blockr.strict" && each.id === "zoom_plugin");
    if (entry === undefined) throw new Error("The reply names no zoom plugin.");
    const rebuilt: HelloReply = {
      ...reply,
      plugins: reply.plugins.map((each) => (each === entry ? { ...entry, module: `${entry.module}?v=2` } : each)),
    };
    let failed: Error | undefined;
    const s = await started({ [entry.module]: lax, [`${entry.module}?v=2`]: strict, [BASIC]: frontEnd().exports }, reply, {
      fail: (error) => (failed = error),
    });
    const reported = logged();

    const opening = reopen(s, s.core, undefined, rebuilt);
    await expect(opening).rejects.toThrow('The state of the plugin "zoom_plugin of blockr.strict"');
    reported.restore();

    expect(failed?.message).toContain('The state of the plugin "zoom_plugin of blockr.strict"');
    expect(s.started.core()?.store.hasBoard()).toBe(false);
  });
});

describe("board options", () => {
  // Starts the page on the board of the fixture hello, with a package that
  // lists the board option given.
  async function started({ id, ...option }: Option, given: Partial<StartOptions> = {}) {
    const s = setup({ [optionUrl(id)]: optionModule(option), [BASIC]: frontEnd().exports }, given);
    s.r.session(withOptions([id]));
    await tick();
    s.r.options();
    const core = await s.started.ready;
    await tick();
    return { ...s, core };
  }

  // Opens a board that holds the values given, by package and then by id, and
  // answers the hello with which core starts again.
  async function reopen(s: Setup, core: CoreApi, values: Board["options"]): Promise<CoreApi> {
    const options = Object.fromEntries(
      Object.entries(values).map(([pkg, byId]) => [
        pkg,
        Object.fromEntries(Object.entries(byId).map(([id, value]) => [id, { value, version: 1 }])),
      ]),
    );
    const opening = core.store.open(JSON.stringify({ ...hello.board, board: { ...hello.board.board, options } }));
    await tick();
    s.r.answer(withOptions([ZOOM]));
    await opening;
    await tick();
    const next = s.started.core();
    if (next === undefined) throw new Error("No board is open.");
    return next;
  }

  test("have their onChange called as each board opens, with the board's value, which core adds with the default where the board lacks it", async () => {
    const heard: Json[] = [];
    let calls = 0;
    const zoom: Option = {
      id: ZOOM,
      label: "Zoom",
      category: "View options",
      schema: { type: "number" },
      default: () => {
        calls++;
        return Promise.resolve(1);
      },
      ui: { render: () => undefined },
      onChange(value) {
        heard.push(value);
      },
    };
    const s = await started(zoom);
    // Though nothing on the page requires zoom.
    expect(heard).toEqual([1]);
    expect(nestedValue(s.core.store.board().options, ZOOM)).toBe(1);

    // A delta that removes the value has core add the default again, which it
    // resolves again, since it keeps none.
    s.core.store.apply({ options: { set: [{ id: interned("blockr.test", "zoom"), value: 2 }] } });
    s.core.store.apply({ options: { unset: [ZOOM] } });
    await tick();
    expect(heard).toEqual([1, 2, 1]);
    expect(nestedValue(s.core.store.board().options, ZOOM)).toBe(1);
    expect(calls).toBe(2);

    // Each board that opens later has it called again.
    const next = await reopen(s, s.core, { "blockr.test": { zoom: 3 } });
    expect(heard).toEqual([1, 2, 1, 3]);
    await reopen(s, next, {});
    expect(heard).toEqual([1, 2, 1, 3, 1]);
    expect(calls).toBe(3);
  });

  test("whose onChange throws raise a notification that concerns the board option, with its package, until its next call returns", async () => {
    let failing = true;
    const zoom: Option = {
      id: ZOOM,
      label: "Zoom",
      category: "View options",
      schema: { type: "number" },
      default: 1,
      ui: { render: () => undefined },
      onChange(value) {
        if (failing) throw new Error(`No zoom of ${JSON.stringify(value)}.`);
      },
    };
    const reported = logged();
    const s = await started(zoom);
    const changes = (): readonly unknown[] =>
      s.core.notifications
        .get()
        .filter((n) => notificationCode(n) === "on_change_failed")
        .map((n) => [n.about, n.source, n.message]);
    const source = { kind: "core", code: "on_change_failed", module: { object: { option: ZOOM }, package: "blockr.test" } };
    expect(changes()).toEqual([[{ option: ZOOM }, source, 'The onChange of the board option "zoom of blockr.test" failed: No zoom of 1.']]);

    s.core.store.apply({ options: { set: [{ id: interned("blockr.test", "zoom"), value: 2 }] } });
    expect(changes()).toEqual([[{ option: ZOOM }, source, 'The onChange of the board option "zoom of blockr.test" failed: No zoom of 2.']]);

    failing = false;
    s.core.store.apply({ options: { set: [{ id: interned("blockr.test", "zoom"), value: 3 }] } });
    expect(changes()).toEqual([]);
    reported.restore();
    expect(reported.errors().map((line) => line.message)).toEqual(["No zoom of 1.", "No zoom of 2."]);
  });

  test("that keep their value with the user go onto each board with the user's pick, which whatever sets the value keeps, while no file saves it", async () => {
    const heard: Json[] = [];
    const zoom: Option = {
      id: ZOOM,
      label: "Zoom",
      category: "View options",
      schema: { type: "number" },
      default: 1,
      scope: "user",
      ui: { render: () => undefined },
      onChange(value) {
        heard.push(value);
      },
    };
    const storage = memoryStorage();
    const s = await started(zoom, { localStorage: storage });
    // Core stores nothing for the default.
    expect(heard).toEqual([1]);
    expect(nestedValue(s.core.store.board().options, ZOOM)).toBe(1);
    expect(storage.getItem(pickKey(ZOOM))).toBeNull();

    // A command sets the user's pick, and no saved board holds it.
    await s.core.commands.run(interned("blockr.core", "set_option"), { id: ZOOM, value: 2 });
    expect(heard).toEqual([1, 2]);
    expect(storage.getItem(pickKey(ZOOM))).toBe('{"value":2,"version":1}');
    expect(nestedValue(s.core.store.jsonBoard().board.options, ZOOM)).toBeUndefined();

    // A board that opens later takes the user's pick, and opens without the
    // value that it holds, naming it.
    const next = await reopen(s, s.core, { "blockr.test": { zoom: 3 } });
    expect(heard).toEqual([1, 2, 2]);
    expect(nestedValue(next.store.board().options, ZOOM)).toBe(2);
    expect(held(next, (n) => notificationCode(n) === "board_objects_dropped")).toEqual([
      {
        severity: "warning",
        message: 'The board opened without the value of the board option "zoom of blockr.test", since it keeps its value with the user, in the browser.',
        source: { kind: "core", code: "board_objects_dropped" },
      },
    ]);
  });

  test("switch the page to the mode that the user picked for dark_mode as the board opens", async () => {
    const s = setup(
      { [BASIC]: frontEnd().exports },
      { localStorage: memoryStorage({ [pickKey(DARK_MODE)]: JSON.stringify({ value: "dark", version: 1 }) }) },
    );
    s.r.session(hello);
    await tick();
    s.r.options();
    const core = await s.started.ready;
    await tick();

    expect(document.documentElement.getAttribute("data-bk-mode")).toBe("dark");
    expect(nestedValue(core.store.board().options, DARK_MODE)).toBe("dark");
    s.started.stop();
    document.documentElement.removeAttribute("data-bk-mode");
  });

  test("give their values as the board holds them through value()", async () => {
    const zoom: Option = {
      id: ZOOM,
      label: "Zoom",
      category: "View options",
      schema: { type: "number" },
      default: 1,
      ui: { render: () => undefined },
    };
    const s = await started(zoom);
    // The board of the fixture hello holds n_rows, while nothing on the page
    // requires zoom, so the board holds no value of it.
    expect(s.core.options.value(N_ROWS)).toBe(50);
    expect(s.core.options.value(ZOOM)).toBeUndefined();

    s.core.store.apply({ options: { set: [{ id: interned("blockr.test", "zoom"), value: 3 }] } });
    expect(s.core.options.value(ZOOM)).toBe(3);
    // A plugin in plain JS may name the board option by a record of its
    // package and its id, but not by its id alone.
    expect(s.core.options.value({ package: "blockr.test", id: "zoom" } as OptionId)).toBe(3);
    expect(() => s.core.options.value("zoom" as unknown as OptionId)).toThrow(
      'core.options.value() names a board option by its id, as core.id("blockr.core", "n_rows") gives it, not by "zoom".',
    );
  });
});

describe("the frontend and the plugins", () => {
  // R's reply to hello for an app whose blockr.test lists the board option
  // zoom, and whose app runs the plugins given beside core's, by the package
  // and then by the id of each one's class, but for those of core's classes
  // given in `instead`, and an opening board with the board options given in
  // place of the fixture's.
  function replied(
    plugins: Readonly<Record<string, Readonly<Record<string, GivenPlugin>>>>,
    options?: JsonBoard["board"]["options"],
    instead: readonly PluginClassId[] = [],
  ): HelloReply {
    const base = withOptions([ZOOM], withPlugins(plugins, withoutPlugins(hello, ...instead)));
    return {
      ...base,
      board: options === undefined ? base.board : { ...base.board, board: { ...base.board.board, options } },
    };
  }

  // A frontend that records which plugin it draws and the board's values of
  // the board options given as its render() runs.
  function recording(...ids: OptionId[]) {
    const seen: unknown[] = [];
    const frontend: PluginModule = {
      render({ core, plugin }) {
        seen.push([plugin, ...ids.map((id) => nestedValue(core.store.board().options, id))]);
        return undefined;
      },
    };
    return { seen, frontend };
  }

  const zoom = optionModule({
    label: "Zoom",
    category: "View options",
    schema: { type: "number" },
    default: 1,
    ui: { render: () => undefined },
  });
  const ZOOM_MODULE = optionUrl(ZOOM);

  // The modules of blockr.test's plugin classes given, by the URLs that the
  // reply of replied() names, with that of its board option zoom.
  function listed(classes: readonly PluginClass[]): Readonly<Record<string, unknown>> {
    return { [ZOOM_MODULE]: zoom, ...Object.fromEntries(classes.map(({ id, ...def }) => [pluginUrl(id), classModule(def)])) };
  }
  const GRID: PluginClassId = interned("blockr.test", "grid_plugin");
  // The app's plugin of blockr.test's class of the name given, by the id of the
  // class within blockr.test, as the reply names it.
  // The reply names the board options given for it, as R names those that the
  // class's method of `plugin_options()` gives.
  const plugin = (name: string, options?: readonly OptionId[]): Readonly<Record<string, GivenPlugin>> => ({
    [`${name}_plugin`]: options === undefined ? { name } : { name, options },
  });

  async function started(modules: Readonly<Record<string, unknown>>, reply: HelloReply, given: Partial<StartOptions> = {}) {
    const s = setup(modules, given);
    s.r.session(reply);
    await tick();
    s.r.options();
    const core = await s.started.ready;
    await tick();
    return { ...s, core };
  }

  test("draws every board with the app's frontend, whose render() gets the id of its class once the board options of its class are on the board", async () => {
    const front = recording(ZOOM);
    const basic = frontEnd();
    const frontend: PluginClass = { id: GRID, frontend: front.frontend };
    // An app whose frontend takes the place of core's basic frontend.
    const reply = replied({ "blockr.test": { grid_plugin: { name: "Grid", options: [ZOOM], frontend: true } } }, {}, [BASIC_FRONTEND]);
    const s = await started({ ...listed([frontend]), [BASIC]: basic.exports }, reply);

    expect(front.seen).toEqual([[GRID, 1]]);
    expect(basic.renders).toHaveLength(0);
    // Core imports the module of each class that runs, and none of core's
    // basic frontend, which does not.
    expect(s.imported).toContain(pluginUrl(GRID));
    expect(s.imported).not.toContain(BASIC);
    // The app runs no basic frontend, so the board takes none of the board
    // options that it requires, but for dark_mode, whose onChange core calls
    // as every board opens.
    expect(s.core.store.board().options).toEqual({ "blockr.test": { zoom: 1 }, "blockr.core": { dark_mode: "light" } });
    // The frontend's state stays out of the board, since its class keeps none.
    expect(s.core.store.board().plugins).toEqual({});

    // A board that opens later, whatever plugins' state it holds, is drawn
    // with the same frontend.
    const opening = s.core.store.open(
      JSON.stringify({
        ...hello.board,
        board: { ...hello.board.board, name: "Next", plugins: { "blockr.core": { basic_frontend_plugin: { state: {}, version: 1 } } } },
      }),
    );
    await tick();
    s.r.answer(reply);
    await opening;
    expect(front.seen).toEqual([
      [GRID, 1],
      [GRID, 1],
    ]);
    expect(basic.renders).toHaveLength(0);
  });

  test("draws the board of a core app with core's basic frontend, which gets the id of its class, once its board options are on the board", async () => {
    const basic = recording(DARK_MODE);
    const empty = { ...hello, board: { ...hello.board, board: { ...hello.board.board, options: {} } } };
    await started({ [BASIC]: basicModule(basic.frontend) }, empty);

    expect(basic.seen).toEqual([[BASIC_FRONTEND, "light"]]);
  });

  test("calls the frontend's render() with what R's reply to hello holds in frontend, in args, for every board that opens", async () => {
    // A frontend that keeps the args that each render() gets.
    const keeping = () => {
      const seen: Readonly<Record<string, Json>>[] = [];
      const frontend: FrontendModule = {
        render({ args }) {
          seen.push(args);
          return undefined;
        },
      };
      return { seen, frontend };
    };

    // Core's basic frontend takes no argument of serve(), so it gets none in a
    // core app.
    const basic = keeping();
    await started({ [BASIC]: basicModule(basic.frontend) }, hello);
    expect(basic.seen).toEqual([{}]);

    // An app whose frontend takes a title from serve().
    const front = keeping();
    const frontend: PluginClass = { id: GRID, frontend: front.frontend };
    const reply: HelloReply = {
      ...replied({ "blockr.test": { grid_plugin: { name: "Grid", frontend: true } } }, undefined, [BASIC_FRONTEND]),
      frontend: { title: "Trials" },
    };
    const s = await started(listed([frontend]), reply);
    expect(front.seen).toEqual([{ title: "Trials" }]);

    // A board that opens later, whatever it holds, gets the same, from R's
    // reply to the hello with which core starts again.
    const opening = s.core.store.open(JSON.stringify({ ...hello.board, board: { ...hello.board.board, name: "Next" } }));
    await tick();
    s.r.answer(reply);
    await opening;
    expect(front.seen).toEqual([{ title: "Trials" }, { title: "Trials" }]);
  });

  test("shows why in the page's element in place of the board where the app runs no frontend", async () => {
    const basic = frontEnd();
    const reported = logged();
    const s = await started({ [BASIC]: basic.exports }, withoutPlugins(hello, BASIC_FRONTEND));
    reported.restore();

    const why = "The app runs no frontend that draws the board, since none of the app's plugins is a frontend.";
    expect(basic.renders).toHaveLength(0);
    expect(s.el.firstElementChild?.getAttribute("role")).toBe("alert");
    expect(s.el.textContent).toBe(why);
    expect(reported.errors().map((line) => line.message)).toEqual([why]);
    expect(s.core.store.board().name).toBe("Iris review");
  });

  test("shows why in the page's element in place of the frontend where a board option that it requires does not go onto the board", async () => {
    const front = frontEnd();
    const frontend: PluginClass = { id: GRID, frontend: front.frontend };
    const reported = logged();
    const s = await started(
      listed([frontend]),
      replied({ "blockr.test": { grid_plugin: { name: "Grid", options: [ZOOM, NOWHERE], frontend: true } } }, {}, [BASIC_FRONTEND]),
    );
    reported.restore();

    const why = 'The board option "nowhere of blockr.test", which the plugin class "grid_plugin of blockr.test" requires, is defined by no package loaded.';
    expect(front.renders).toHaveLength(0);
    expect(s.el.firstElementChild?.getAttribute("role")).toBe("alert");
    expect(s.el.textContent).toBe(why);
    expect(reported.errors().map((line) => line.message)).toEqual([why]);

    // So it does for core's basic frontend, where no package lists a board
    // option that it requires.
    const basic = frontEnd();
    const again = logged();
    const lacking = {
      ...hello.options,
      "blockr.core": Object.fromEntries(Object.entries(hello.options["blockr.core"] ?? {}).filter(([id]) => id !== "dark_mode")),
    };
    const t = await started(
      { [BASIC]: basic.exports },
      { ...hello, options: lacking, board: { ...hello.board, board: { ...hello.board.board, options: {} } } },
    );
    again.restore();
    expect(basic.renders).toHaveLength(0);
    expect(t.el.textContent).toBe(
      'The board option "dark_mode of blockr.core", which the plugin class "basic_frontend_plugin of blockr.core" requires, is defined by no package loaded.',
    );
  });

  test("calls each plugin class's start once the frontend's render() has returned, in the order of the app's plugins, and ends each as the next board opens", async () => {
    const events: string[] = [];
    const drawn = gate();
    const starting = (name: string): PluginClass => ({
      id: interned("blockr.test", `${name}_plugin`),
      start({ core, plugin: id, signal }) {
        events.push(`${idText(id)} starts on ${core.store.board().name}`);
        signal.addEventListener("abort", () => events.push(`${idText(id)} aborts`));
        return () => {
          events.push(`${idText(id)} cleans up`);
        };
      },
    });
    const basic = basicModule({
      async render() {
        events.push("the frontend renders");
        await drawn.opened;
        events.push("the frontend has rendered");
        return undefined;
      },
    });
    const classes: PluginClass[] = [starting("dag"), starting("notes"), { id: interned("blockr.test", "quiet_plugin") }];
    const plugins = { "blockr.test": { ...plugin("notes"), ...plugin("dag"), ...plugin("quiet") } };
    const s = setup({ ...listed(classes), [BASIC]: basic });
    s.r.session(replied(plugins));
    await tick();
    s.r.options();
    await tick();
    expect(events).toEqual(["the frontend renders"]);

    drawn.open();
    const core = await s.started.ready;
    expect(events).toEqual([
      "the frontend renders",
      "the frontend has rendered",
      "notes_plugin of blockr.test starts on Iris review",
      "dag_plugin of blockr.test starts on Iris review",
    ]);

    events.length = 0;
    const opening = core.store.open(JSON.stringify({ ...hello.board, board: { ...hello.board.board, name: "Next" } }));
    await tick();
    s.r.answer(replied(plugins));
    await opening;
    expect(events).toEqual([
      "notes_plugin of blockr.test aborts",
      "notes_plugin of blockr.test cleans up",
      "dag_plugin of blockr.test aborts",
      "dag_plugin of blockr.test cleans up",
      "the frontend renders",
      "the frontend has rendered",
      "notes_plugin of blockr.test starts on Next",
      "dag_plugin of blockr.test starts on Next",
    ]);
  });

  test("calls no start of a plugin whose class requires a board option that does not go onto the board, nor goes on where a start throws", async () => {
    const events: string[] = [];
    const classes: PluginClass[] = [
      {
        id: interned("blockr.test", "needy_plugin"),
        start: () => {
          events.push("needy starts");
        },
      },
      {
        id: interned("blockr.test", "broken_plugin"),
        start: () => {
          throw new Error("boom");
        },
      },
      {
        id: interned("blockr.test", "fine_plugin"),
        start: ({ core }) => {
          events.push(`fine starts with zoom at ${JSON.stringify(core.options.value(ZOOM))}`);
        },
      },
    ];
    const reported = logged();
    const s = await started(
      { ...listed(classes), [BASIC]: frontEnd().exports },
      replied({ "blockr.test": { ...plugin("needy", [ZOOM, NOWHERE]), ...plugin("broken"), ...plugin("fine", [ZOOM]) } }),
    );
    reported.restore();

    expect(events).toEqual(["fine starts with zoom at 1"]);
    expect(nestedValue(s.core.store.board().options, ZOOM)).toBe(1);
    expect(reported.errors().map((line) => line.message)).toEqual([
      'The board option "nowhere of blockr.test", which the plugin class "needy_plugin of blockr.test" requires, is defined by no package loaded.',
      'The plugin "needy_plugin of blockr.test" does not start, since board options that its class requires did not go onto the board.',
      'The start of the plugin class "broken_plugin of blockr.test" failed: boom',
    ]);
  });

  test("keeps the board options of every plugin's class on the board while the board is open, those of a class without start or ui included", async () => {
    const storing: PluginClass = {
      id: interned("blockr.test", "store_plugin"),
      storage: { controls: () => [] },
    };
    const s = await started(
      { ...listed([storing]), [BASIC]: frontEnd().exports },
      replied({ "blockr.test": { store_plugin: { name: "store", options: [ZOOM], storage: true } } }, undefined, [FILE_STORAGE]),
    );
    expect(nestedValue(s.core.store.board().options, ZOOM)).toBe(1);

    s.core.store.apply({ options: { unset: [ZOOM] } });
    await tick();
    expect(nestedValue(s.core.store.board().options, ZOOM)).toBe(1);
  });
});

describe("a later session", () => {
  test("gives every block a new revision, and asks for a reload through a notification while R runs a package at another version", async () => {
    const s = setup({ [BASIC]: frontEnd().exports });
    s.r.session();
    await tick();
    s.r.options();
    const core = await s.started.ready;
    const revision = core.scheduler.status("a")?.revision ?? 0;
    const reloads = (): readonly string[] =>
      core.notifications
        .get()
        .filter((n) => notificationCode(n) === "page_reload_needed")
        .map((n) => n.message);

    s.r.session();
    await tick();
    expect(core.scheduler.status("a")?.revision).toBeGreaterThan(revision);
    expect(reloads()).toEqual([]);

    s.r.session({ ...hello, packages: { "blockr.core": "0.2.1" } });
    await tick();
    expect(core.notifications.get().filter((n) => notificationCode(n) === "page_reload_needed")).toEqual([
      {
        id: expect.any(String) as string,
        severity: "warning",
        message:
          "R now runs other versions of packages than this page loaded (blockr.core 0.2.0 to 0.2.1). Save the board, then reload the page.",
        source: { kind: "core", code: "page_reload_needed" },
      },
    ]);

    // A reply that names another version again replaces it, and one that
    // names those the page loaded withdraws it.
    s.r.session({ ...hello, packages: { "blockr.core": "0.2.2" } });
    await tick();
    expect(reloads()).toEqual([
      "R now runs other versions of packages than this page loaded (blockr.core 0.2.0 to 0.2.2). Save the board, then reload the page.",
    ]);
    s.r.session();
    await tick();
    expect(reloads()).toEqual([]);
  });

  test("where R speaks another major of the protocol stops the page, sending R nothing more and saying what to do", async () => {
    let failed: Error | undefined;
    const basic = frontEnd();
    const s = setup({ [BASIC]: basic.exports }, { fail: (error) => (failed = error) });
    s.r.session();
    await tick();
    s.r.options();
    const core = await s.started.ready;
    await s.r.evaluateAll();

    // The scheduler sends an evaluation while the new session starts, which
    // the client holds until R has answered the session's hello.
    s.r.start();
    const sent = s.r.sent.length;
    core.scheduler.invalidate("a");
    await tick(100);
    s.r.answer({ ...hello, protocol: "2.0" });
    await tick(100);

    expect(s.r.sent.slice(sent)).toEqual([]);
    expect(failed?.message).toBe(
      "R speaks version 2.0 of the wire protocol, where this page speaks 1.0. Reload the page, which then loads the client that R serves.",
    );
    expect(basic.renders).toHaveLength(1);
    expect(basic.renders[0]?.signal.aborted).toBe(true);
    expect(basic.cleanups()).toBe(1);

    // R hears nothing more, not even the hello of a later session.
    core.scheduler.invalidate("a");
    s.r.start();
    await tick(100);
    expect(s.r.sent.slice(sent)).toEqual([]);
  });

  test("where R speaks another major of the protocol as the first board opens says why once", async () => {
    const failures: string[] = [];
    const s = setup({ [BASIC]: frontEnd().exports }, { fail: (error) => failures.push(error.message) });
    s.r.session();
    await tick();
    // The session ends before R has answered the blockr options that core
    // asks for as the first board opens.
    s.r.start();
    s.r.answer({ ...hello, protocol: "2.0" });
    const why =
      "R speaks version 2.0 of the wire protocol, where this page speaks 1.0. Reload the page, which then loads the client that R serves.";
    await expect(s.started.ready).rejects.toThrow(why);
    await tick(100);

    expect(failures).toEqual([why]);
    expect(s.r.kinds()).toEqual(["hello", "blockr_options", "hello"]);
  });

  test("that names a package at another version loads no module of that package from its reply, nor one the page has not loaded", async () => {
    const events: string[] = [];
    const shared = { name: "shared at 1.0.0" };
    const versioned = (version: string) =>
      classModule({
        start: () => {
          events.push(`${version} starts`);
          return undefined;
        },
      });
    const notes = withPlugins({ "blockr.test": { notes_plugin: { name: "Notes" } } });
    // The app's plugins, with the module of blockr.test's class at the URL
    // given.
    const servedAt = (module: string): HelloReply["plugins"] =>
      notes.plugins.map((entry) => (entry.package === "blockr.test" && entry.id === "notes_plugin" ? { ...entry, module } : entry));
    const first: HelloReply = {
      ...notes,
      packages: { ...notes.packages, "blockr.test": "1.0.0" },
      plugins: servedAt("blockr.test/notes.js?v=1"),
      modules: {
        ...hello.modules,
        "blockr.test": { shared: { module: "blockr.test/shared.js?v=1" }, other: { module: "blockr.test/other.js?v=1" } },
      },
    };
    const later: HelloReply = {
      ...first,
      packages: { ...first.packages, "blockr.test": "1.1.0" },
      plugins: servedAt("blockr.test/notes.js?v=2"),
      modules: {
        ...hello.modules,
        "blockr.test": { shared: { module: "blockr.test/shared.js?v=2" }, other: { module: "blockr.test/other.js?v=2" } },
      },
    };
    const s = setup({
      "blockr.test/notes.js?v=1": versioned("1.0.0"),
      "blockr.test/notes.js?v=2": versioned("1.1.0"),
      "blockr.test/shared.js?v=1": shared,
      "blockr.test/shared.js?v=2": { name: "shared at 1.1.0" },
      "blockr.test/other.js?v=1": {},
      "blockr.test/other.js?v=2": {},
      [BASIC]: frontEnd().exports,
    });
    const reloads = (core: CoreApi | undefined): readonly string[] =>
      (core?.notifications.get() ?? []).filter((n) => notificationCode(n) === "page_reload_needed").map((n) => n.message);
    const asked = "R now runs other versions of packages than this page loaded (blockr.test 1.0.0 to 1.1.0). Save the board, then reload the page.";
    s.r.session(first);
    await tick();
    s.r.options();
    const core = await s.started.ready;
    expect(await core.module(interned("blockr.test", "shared"))).toBe(shared);

    s.r.session(later);
    await tick();
    expect(reloads(core)).toEqual([asked]);
    expect(await core.module(interned("blockr.test", "shared"))).toBe(shared);
    await expect(core.module(interned("blockr.test", "other"))).rejects.toThrow(
      "The module blockr.test/other.js of blockr.test is not loaded: R now runs blockr.test 1.1.0, where the page loaded 1.0.0. Reload the page to load it.",
    );

    // A board that opens starts core again with the reply before, so that it
    // registers the class from the module that the page loaded.
    const opening = core.store.open(JSON.stringify({ ...hello.board, board: { ...hello.board.board, name: "Opened" } }));
    await tick();
    s.r.answer(later);
    await opening;
    const next = s.started.core();
    expect(next?.store.board().name).toBe("Opened");
    expect(await next?.module(interned("blockr.test", "shared"))).toBe(shared);
    // The board that opens asks again, while R runs the other version.
    expect(reloads(next)).toEqual([asked]);
    expect(events).toEqual(["1.0.0 starts", "1.0.0 starts"]);
    expect(s.imported.filter((url) => url.endsWith("?v=2"))).toEqual([]);
  });
});

describe("the menus of board actions", () => {
  // The URL at which R serves blockr.test's module that draws the menus of
  // board actions, and R's reply to hello, which offers it to other packages
  // as the module menu of blockr.test.
  const TEST_MENU = "blockr.test/menu.js?v=1";
  const offering: HelloReply = { ...hello, modules: { ...hello.modules, "blockr.test": { menu: { module: TEST_MENU } } } };

  // A module that draws each menu as a button in an element of its own at the
  // end of the page's body, which takes the focus, and records each call of its
  // render() and of its cleanup.
  function testMenu() {
    const renders: { menu: OpenMenu; el: HTMLElement; anchor: DOMRect }[] = [];
    let cleanups = 0;
    const module: MenuModule = {
      render({ menu, el, anchor }) {
        renders.push({ menu, el, anchor });
        const drawn = document.createElement("button");
        drawn.textContent = menu.get().label;
        document.body.append(drawn);
        drawn.focus();
        return () => {
          cleanups++;
          drawn.remove();
        };
      },
    };
    return { exports: { api: 1, default: module }, renders, cleanups: () => cleanups };
  }

  // The element that the user triggers a menu from, which has the keyboard's
  // focus.
  function triggerOnPage(): HTMLButtonElement {
    const trigger = document.createElement("button");
    document.body.append(trigger);
    trigger.focus();
    return trigger;
  }

  test("draws every menu with the module that the blockr option board_action_menu names, which a package offers, through the members of the open menu alone", async () => {
    const basic = frontEnd();
    const menu = testMenu();
    const s = setup({ [BASIC]: basic.exports, [TEST_MENU]: menu.exports });
    s.r.session(offering);
    await tick();
    s.r.options({ board_action_menu: { package: "blockr.test", id: "menu" } });
    const core = await s.started.ready;

    // Core imports the module that the app names, and not its own menu.
    expect(s.imported).toContain(TEST_MENU);
    expect(s.imported).not.toContain(MENU);

    const trigger = triggerOnPage();
    const anchor = new DOMRect(10, 20, 0, 0);
    core.boardActions.menu({ block: "a" }, { el: trigger, anchor });
    expect(menu.renders).toHaveLength(1);
    const [{ menu: open, el, anchor: at } = { menu: undefined, el: undefined, anchor: undefined }] = menu.renders;
    expect(el).toBe(trigger);
    expect(at).toBe(anchor);
    if (open === undefined) throw new Error("The module drew no menu.");
    // The module gets the members of the open menu that 1.1.16 gives it, and
    // none of core's own.
    expect(Object.keys(open).sort()).toEqual(["close", "escape", "get", "openAdvanced", "pick", "subscribe", "tick", "type"]);
    expect(Object.isFrozen(open)).toBe(true);
    expect(open.get()).toBe(open.get());
    const { label, rows } = open.get();
    expect(label).toBe("Board actions");
    const remove = rows.findIndex((row) => row.label === "Remove block");
    expect(remove).toBeGreaterThanOrEqual(0);

    // A member that the module calls detached runs as a method would, waits
    // for nothing and returns nothing.
    const pick = open.pick as (row: number) => unknown;
    expect(pick(remove)).toBeUndefined();
    await tick();
    expect(Object.keys(core.store.board().blocks)).not.toContain("a");
    // The menu closed, so core called the module's cleanup, and gave the
    // focus back to the element that the user triggered from, since the
    // module's element took it off the page.
    expect(menu.cleanups()).toBe(1);
    expect(document.activeElement).toBe(trigger);

    // A board that opens later draws its menus with the module that the page
    // imported once.
    const imported = s.imported.length;
    const opening = core.store.open(JSON.stringify({ ...hello.board, board: { ...hello.board.board, name: "Next" } }));
    await tick();
    s.r.answer(offering);
    await opening;
    expect(s.imported).toHaveLength(imported);
    s.started.core()?.boardActions.menu({ block: "a" }, { el: trigger, anchor });
    expect(menu.renders).toHaveLength(2);
  });

  test("checks what a module in plain JS gives the members of the open menu, which throw a TypeError for anything else", async () => {
    const basic = frontEnd();
    const menu = testMenu();
    const s = setup({ [BASIC]: basic.exports, [TEST_MENU]: menu.exports });
    s.r.session(offering);
    await tick();
    s.r.options({ board_action_menu: { package: "blockr.test", id: "menu" } });
    const core = await s.started.ready;
    core.boardActions.menu({ block: "a" }, { el: triggerOnPage(), anchor: new DOMRect(0, 0, 0, 0) });
    const open = menu.renders[0]?.menu as unknown as Record<string, (...args: unknown[]) => unknown>;

    expect(() => open.pick?.("0")).toThrow(new TypeError('The pick() of an open menu takes the index of a row in the rows of the level, not "0".'));
    expect(() => open.openAdvanced?.(-1)).toThrow(TypeError);
    expect(() => open.tick?.(undefined, "b")).toThrow(TypeError);
    expect(() => open.tick?.(0, 1)).toThrow(new TypeError("The tick() of an open menu takes the id of a choice, not 1."));
    expect(() => open.type?.(1)).toThrow(new TypeError("The type() of an open menu takes the text that the user typed, not 1."));
    expect(() => open.subscribe?.("fn")).toThrow(TypeError);
    expect(Object.keys(core.store.board().blocks)).toContain("a");
  });

  test("opens no board where the blockr option board_action_menu names a module that no package offers, and shows why in its place, naming the blockr option and the module", async () => {
    const r = playedR();
    const el = document.createElement("div");
    const basic = frontEnd();
    const reported = logged();
    const started = startPage({
      el,
      transport: r.transport,
      loader: {
        importer: (url) =>
          url === BASIC ? Promise.resolve(basic.exports) : Object.hasOwn(CORE, url) ? Promise.resolve(CORE[url]) : Promise.reject(new TypeError(`No module at ${url}.`)),
        stylesheet: () => Promise.resolve(),
      },
      measure: { info: () => null, watch: () => () => undefined },
    });
    r.session();
    await tick();
    r.options({ board_action_menu: { package: "mykit", id: "menu" } });
    const why =
      'Core opens no board, since it cannot draw the menus of board actions with the module "menu of mykit" that the blockr option board_action_menu names. mykit offers no module "menu".';
    await expect(started.ready).rejects.toThrow(why);
    reported.restore();

    expect(el.firstElementChild?.getAttribute("role")).toBe("alert");
    expect(el.textContent).toBe(why);
    expect(basic.renders).toHaveLength(0);
    expect(r.evaluations()).toEqual([]);
  });

  test.each([
    {
      what: "fails to load",
      exports: undefined,
      why: `The module blockr.test/menu.js of blockr.test failed to load: Failed to fetch dynamically imported module: ${TEST_MENU}`,
    },
    {
      what: "declares another major of core's JS API",
      exports: { api: 2, default: { render: () => () => undefined } },
      why: "The module menu of blockr.test was built against major 2 of core's JS API, where core's is 1.",
    },
    {
      what: "has no default export with a render() function",
      exports: { api: 1, default: {} },
      why: "The module menu of blockr.test has no default export with a render() function.",
    },
  ])("opens no board where the module that board_action_menu names $what", async ({ exports, why }) => {
    const basic = frontEnd();
    const failed: string[] = [];
    const s = setup(
      { [BASIC]: basic.exports, ...(exports === undefined ? {} : { [TEST_MENU]: exports }) },
      {
        fail(error) {
          failed.push(error.message);
        },
      },
    );
    s.r.session(offering);
    await tick();
    s.r.options({ board_action_menu: { package: "blockr.test", id: "menu" } });

    const said = `Core opens no board, since it cannot draw the menus of board actions with the module "menu of blockr.test" that the blockr option board_action_menu names. ${why}`;
    await expect(s.started.ready).rejects.toThrow(said);
    expect(failed).toEqual([said]);
    expect(basic.renders).toHaveLength(0);
    expect(s.started.core()).toBeUndefined();
  });

  test.each([3, "", ["blockr.test-menu"]])("opens no board where the blockr option board_action_menu holds %j, which names no module by its package and id", async (value) => {
    const basic = frontEnd();
    const failed: string[] = [];
    const s = setup(
      { [BASIC]: basic.exports },
      {
        fail(error) {
          failed.push(error.message);
        },
      },
    );
    s.r.session();
    await tick();
    s.r.options({ board_action_menu: value as string });

    const said = `Core opens no board, since the blockr option board_action_menu names no module by its package and id, as {"package":"blockr.core","id":"board_action_menu"}, but holds ${JSON.stringify(value)}.`;
    await expect(s.started.ready).rejects.toThrow(said);
    expect(failed).toEqual([said]);
    expect(basic.renders).toHaveLength(0);
  });

  test("closes the menu where the module throws as it draws one, which core logs and tells the user of, so that the caller's closed() runs and trigger() resolves", async () => {
    const basic = frontEnd();
    const failing: MenuModule = {
      render() {
        throw new Error("Nothing to draw with.");
      },
    };
    const s = setup({ [BASIC]: basic.exports, [TEST_MENU]: { api: 1, default: failing } });
    s.r.session(offering);
    await tick();
    s.r.options({ board_action_menu: { package: "blockr.test", id: "menu" } });
    const core = await s.started.ready;

    const reported = logged();
    const trigger = triggerOnPage();
    let closed = 0;
    expect(() => {
      core.boardActions.menu(
        { block: "a" },
        {
          el: trigger,
          anchor: new DOMRect(0, 0, 0, 0),
          closed() {
            closed++;
          },
        },
      );
    }).not.toThrow();
    // The menu closed at once, so core called the caller's closed().
    expect(closed).toBe(1);
    // Rename has a quick action, which trigger() opens as a menu.
    await core.boardActions.trigger(interned("blockr.core", "rename_action"), { block: "a" }, { el: trigger });
    reported.restore();

    // Core raises the notification anew for each failure, in place of the one
    // before.
    const why = 'The module "menu of blockr.test" failed to draw a menu of board actions: Nothing to draw with.';
    expect(reported.errors().map((line) => line.message)).toEqual([why, why]);
    expect(held(core, (n) => notificationCode(n) === "module_failed")).toEqual([
      { severity: "error", message: why, source: { kind: "core", code: "module_failed" } },
    ]);
    expect(core.store.board().blocks.a?.name).toBe(hello.board.board.blocks.a?.name);
  });
});

describe("a block that serve() serves alone", () => {
  // The reply to the hello of an app that serves the head block alone, with
  // R binding its input data, which runs no plugin.
  const helloBlock = reply("hello-block") as HelloReply;

  test("opens R's board again where the store's open() is given no text, with the input that R binds", async () => {
    const s = setup(
      {},
      {
        alone: true,
        frontEnds: {
          prepare: () => {
            throw new Error("Core prepares no frontend.");
          },
          render: () => Promise.reject(new Error("Core renders no frontend.")),
          show: () => Promise.reject(new Error("Core shows nothing through a frontend.")),
          card(core) {
            core.scheduler.demand("blockr.core", Object.keys(core.store.board().blocks));
          },
        },
      },
    );
    s.r.session(helloBlock);
    await tick();
    s.r.options();
    const core = await s.started.ready;
    await tick(100);
    const sent = s.r.evaluations().length;

    const opening = core.store.open();
    await tick();
    s.r.answer(helloBlock);
    await opening;
    await tick(100);

    expect(s.started.core()).not.toBe(core);
    expect(s.started.core()?.store.board().name).toBe(helloBlock.board.board.name);
    // The scheduler of the board that opened names the input that R binds by
    // the input alone, as the first did.
    expect(s.r.evaluations().slice(sent).map((request) => request.recipe.inputs)).toEqual([[{ input: "data" }]]);
  });

  test("opens R's board, runs no plugin, and draws the block in its card before the scheduler sends", async () => {
    const drawn: { core: CoreApi; sent: number }[] = [];
    const s = setup(
      {},
      {
        alone: true,
        frontEnds: {
          prepare: () => {
            throw new Error("Core prepares no frontend.");
          },
          render: () => Promise.reject(new Error("Core renders no frontend.")),
          show: () => Promise.reject(new Error("Core shows nothing through a frontend.")),
          card(core) {
            drawn.push({ core, sent: s.r.evaluations().length });
            core.scheduler.demand("blockr.core", Object.keys(core.store.board().blocks));
          },
        },
      },
    );
    s.r.session(helloBlock);
    await tick();
    s.r.options();
    const core = await s.started.ready;

    expect(core.store.board().name).toBe(helloBlock.board.board.name);
    expect(drawn).toEqual([{ core, sent: 0 }]);
    // R names no plugin for a block served alone, so none runs, and core
    // imports the modules of core's board options alone. It imports no module
    // that draws the menus of board actions, since the block shows no menu.
    expect(new Set(s.imported)).toEqual(
      new Set(Object.values(helloBlock.options).flatMap((byId) => Object.values(byId).map((entry) => entry.module))),
    );
    expect(s.imported).not.toContain(MENU);
    expect(core.plugins.appPlugins().size).toBe(0);
    expect(core.plugins.storage()).toBeUndefined();

    // The scheduler sends what the card demands, naming the input that R binds
    // by the input alone.
    await tick(100);
    expect(s.r.evaluations().map((request) => request.recipe.inputs)).toEqual([[{ input: "data" }]]);

    // The board takes dark_mode, which switches the page's theme, as every
    // board does.
    expect(Object.keys(core.store.board().options)).toEqual(["blockr.core"]);
    expect(Object.keys(core.store.board().options["blockr.core"] ?? {}).sort()).toEqual(["dark_mode", "n_rows"]);
  });

  test("takes no pick of board_actions, which names board actions of plugins that do not run, so that core's own play core's roles", async () => {
    const s = setup(
      {},
      {
        alone: true,
        frontEnds: {
          prepare: () => undefined,
          render: () => Promise.resolve(),
          show: () => Promise.resolve(),
          card: () => undefined,
        },
      },
    );
    s.r.session(helloBlock);
    await tick();
    s.r.options({ board_actions: { append_block_role: { package: "blockr.dock", id: "append_block_action" } } });
    const core = await s.started.ready;

    const offered = core.boardActions.on({ block: Object.keys(core.store.board().blocks)[0] ?? "" });
    expect(offered.map(({ package: pkg, id }) => ({ package: pkg, id }))).toContainEqual({ package: "blockr.core", id: "append_block_action" });
  });

  test("opens where board_action_menu names a module that no package offers, since it draws no menu, and closes each menu that a module opens at once, calling the caller's closed()", async () => {
    const s = setup(
      {},
      {
        alone: true,
        frontEnds: {
          prepare: () => undefined,
          render: () => Promise.resolve(),
          show: () => Promise.resolve(),
          card: () => undefined,
        },
      },
    );
    s.r.session(helloBlock);
    await tick();
    s.r.options({ board_action_menu: { package: "mykit", id: "menu" } });
    const core = await s.started.ready;
    const [block = ""] = Object.keys(core.store.board().blocks);
    const name = core.store.board().blocks[block]?.name;

    const trigger = document.createElement("button");
    document.body.append(trigger);
    let closed = 0;
    core.boardActions.menu(
      { block },
      {
        el: trigger,
        anchor: new DOMRect(0, 0, 0, 0),
        closed() {
          closed++;
        },
      },
    );
    // The menu closed as it opened, so core called the caller's closed().
    expect(closed).toBe(1);
    // Rename has a quick action, which trigger() opens as a menu, so that it
    // resolves once the menu has closed.
    await core.boardActions.trigger(core.id("blockr.core", "rename_action"), { block }, { el: trigger });
    trigger.remove();

    expect(s.imported).not.toContain(MENU);
    expect(held(core)).toEqual([]);
    expect(core.store.board().blocks[block]?.name).toBe(name);
  });
});

describe("the spans of the page's start and of each opening", () => {
  const named = (name: string): string => JSON.stringify({ ...hello.board, board: { ...hello.board.board, name } });

  // Starts the page on the reply given, with blockr options that name a
  // collector, and an OpenTelemetry module whose tracing records the spans.
  async function traced(modules: Readonly<Record<string, unknown>>, replied: HelloReply = hello) {
    let recorded: Recorded | undefined;
    const s = setup(modules, {
      otel: () =>
        Promise.resolve({
          otelLogger: () => () => undefined,
          otelTracing() {
            recorded = recordSpans();
          },
        }),
    });
    s.r.session(replied);
    await tick();
    s.r.options({ otel_client_endpoint: "https://connect.example.com/otlp/" });
    const core = await s.started.ready;
    await tick();
    if (recorded === undefined) throw new Error("Core set no tracing up.");
    return { ...s, core, recorded };
  }

  // The names of the spans inside the span given, in the order they ended.
  function inside(recorded: Recorded, name: string): string[] {
    const whole = recorded.span(name);
    return recorded
      .spans()
      .filter((span) => span.parentSpanContext?.spanId === whole.spanContext().spanId)
      .map((span) => span.name);
  }

  test("are recorded once the page's tracing is set up, with a span for each step of the start", async () => {
    const basic = frontEnd();
    const { exports } = session(() => Promise.resolve(undefined));
    const s = await traced({ [BASIC]: basic.exports, [pluginUrl(SESSION)]: exports }, withSession());

    expect(inside(s.recorded, "start")).toEqual(["hello", "modules", "storage.load", "store.open", "render"]);
    expect(s.recorded.span("start").parentSpanContext).toBeUndefined();
    expect(s.recorded.span("start").status.code).toBe(SpanStatusCode.UNSET);
    s.recorded.restore();
  });

  test("of a board opened later go under the span active as the store's open() was called", async () => {
    const basic = frontEnd();
    const s = await traced({ [BASIC]: basic.exports });
    const caller = trace.getTracer("blockr.test").startSpan("load board");

    const opening = context.with(trace.setSpan(context.active(), caller), () => s.core.store.open(named("Later")));
    await tick();
    s.r.answer();
    await opening;
    caller.end();
    await tick();

    expect(s.recorded.span("open").parentSpanContext?.spanId).toBe(caller.spanContext().spanId);
    expect(inside(s.recorded, "open")).toEqual(["hello", "modules", "store.open", "render"]);
    s.recorded.restore();
  });

  test("of a board that the store refuses to open mark the opening as failed", async () => {
    const basic = frontEnd();
    const s = await traced({ [BASIC]: basic.exports });

    await expect(s.core.store.open("{")).rejects.toThrow("The store refused to open the board");
    await tick();

    expect(s.recorded.span("open").status.code).toBe(SpanStatusCode.ERROR);
    expect(inside(s.recorded, "open")).toEqual([]);
    s.recorded.restore();
  });
});
