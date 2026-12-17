// Mounting a board option's UI on the sample board of the wire protocol's
// fixtures, which holds n_rows at 50, with R played over the protocol's own
// client.

import { afterEach, beforeEach, describe, expect, test, vi } from "vitest";
import { createCommands } from "../commands/index.ts";
import type { HelloReply } from "../protocol/index.ts";
import { createScheduler } from "../scheduler/index.ts";
import { createStore } from "../store/index.ts";
import type { Option, Store } from "../store/index.ts";
import { playR } from "../testing/r.ts";
import type { PlayedR } from "../testing/r.ts";
import { logged } from "../testing/logged.ts";
import type { Logged } from "../testing/logged.ts";
import { handedOn } from "../testing/notifications.ts";
import { coreOptions, hello, noCore, withOptions } from "../testing/store.ts";
import type { Notification, Raised, SourceModule } from "../types/core-api.ts";
import type { OptionHost, OptionModule } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import { interned, nestedValue } from "../internal/index.ts";
import type { LogLine } from "../types/log.ts";
import type { Replied } from "../internal/index.ts";
import { createLoader, createMounts, createUserPicks, memoryStorage, pickKey, RequestError } from "./index.ts";
import type { LocalStorage, Mounts, UserPicks } from "./index.ts";

// Core's board options, n_rows and dark_mode, and those that the tests define,
// as a package blockr.test lists them.
const N_ROWS = interned("blockr.core", "n_rows");
const DARK_MODE = interned("blockr.core", "dark_mode");
const THEME = interned("blockr.test", "theme");
const BROKEN = interned("blockr.test", "broken");
const ONCE = interned("blockr.test", "once");
const ZOOM = interned("blockr.test", "zoom");

// A UI that keeps each host it is mounted with, and each value its host held
// as it announced one.
function ui(named?: readonly string[]) {
  const mounts: { host: OptionHost; el: HTMLElement; signal: AbortSignal; seen: Json[] }[] = [];
  let cleanups = 0;
  const mod: OptionModule = {
    ...(named === undefined ? {} : { options: named }),
    render({ el, host, signal }) {
      const mount = { host, el, signal, seen: [host.value()] };
      mounts.push(mount);
      el.textContent = JSON.stringify(host.value());
      const off = host.on("value", () => {
        mount.seen.push(host.value());
        el.textContent = JSON.stringify(host.value());
      });
      return () => {
        cleanups++;
        off();
      };
    },
  };
  return {
    mod,
    exports: { api: 1, default: mod },
    mounts,
    cleanups: () => cleanups,
    host(i = 0): OptionHost {
      const mount = mounts[i];
      if (mount === undefined) throw new Error(`The UI has no mount ${String(i)}.`);
      return mount.host;
    },
  };
}

interface Setup {
  r: PlayedR;
  store: Store;
  mounts: Mounts;
  // What the mounts handed on of each of R's replies to a request.
  replies: Parameters<Replied>[];
  // The notifications that modules raised through their hosts, while they
  // hold.
  notified: { module: SourceModule; notification: Raised }[];
  // Each of core's notifications that the mounts raised, while it holds.
  raised: Omit<Notification, "id">[];
  // Ends what core runs for the board, as core does as another board opens.
  end(): void;
}

async function setup(
  options: readonly Option[],
  { reply = hello, userPicks }: { reply?: HelloReply; userPicks?: UserPicks } = {},
): Promise<Setup> {
  const r = playR();
  r.connect();
  const controller = new AbortController();
  const { signal } = controller;
  const store = createStore({ hello: reply, signal });
  for (const option of options) store.options.register(option);
  await store.open();
  const commands = createCommands(store, { signal });
  const scheduler = createScheduler({ store, client: r.client, signal });
  scheduler.start();
  const loader = createLoader({
    importer: (url) => Promise.reject(new TypeError(`Failed to fetch dynamically imported module: ${url}`)),
    stylesheet: () => Promise.resolve(),
  });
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
    listedOptions: reply.options,
    ...(userPicks === undefined ? {} : { userPicks }),
  });
  return {
    r,
    store,
    mounts,
    replies,
    notified,
    raised,
    end: () => {
      controller.abort();
    },
  };
}

async function tick(ms = 0): Promise<void> {
  await vi.advanceTimersByTimeAsync(ms);
}

// The board options n_rows and dark_mode of core, with the UI given for
// n_rows, and a board option theme of blockr.test whose default is a
// function, which core's basic frontend does not require.
function options(nRows: OptionModule, calls: { count: number } = { count: 0 }, dark: OptionModule = nRows): Option[] {
  const [rows, darkMode] = coreOptions;
  if (rows === undefined || darkMode === undefined) {
    throw new Error("The fixtures lack core's board options.");
  }
  return [
    { ...rows, ui: nRows },
    darkMode,
    {
      id: THEME,
      label: "Theme",
      category: "Theme options",
      schema: { enum: ["light", "dark"] },
      default: () => {
        calls.count++;
        return Promise.resolve("light");
      },
      ui: dark,
    },
  ];
}

beforeEach(() => {
  vi.useFakeTimers();
});

afterEach(() => {
  vi.useRealTimers();
});

describe("the host", () => {
  test("gives the value that the board holds, and announces each change of it", async () => {
    const rows = ui();
    const s = await setup(options(rows.mod));
    const el = document.createElement("div");
    s.mounts.mountOption(el, N_ROWS);
    await tick();

    expect(rows.host().option).toBe(N_ROWS);
    expect(rows.host().value()).toBe(50);
    expect(el.textContent).toBe("50");

    s.store.apply({ options: { set: [{ id: N_ROWS, value: 25 }] } });
    s.store.apply({ options: { set: [{ id: N_ROWS, value: 50 }] } });
    expect(rows.mounts[0]?.seen).toEqual([50, 25, 50]);
  });

  test("gives the module the CoreApi of the board through its core", async () => {
    const rows = ui();
    const s = await setup(options(rows.mod));
    s.mounts.mountOption(document.createElement("div"), N_ROWS);
    await tick();

    expect(rows.host().core).toBe(noCore());
  });

  test("adds the board option to the board with its default where the board lacks it, and again once a delta removes it", async () => {
    const calls = { count: 0 };
    const dark = ui();
    const s = await setup(options(ui().mod, calls, dark.mod));
    s.mounts.mountOption(document.createElement("div"), THEME);
    s.mounts.mountOption(document.createElement("div"), THEME);
    await tick();

    // The mounts that add it at once share one call of the default.
    expect(dark.mounts.map(({ host }) => host.value())).toEqual(["light", "light"]);
    expect(s.store.board().options).toMatchObject({ "blockr.test": { theme: "light" } });
    expect(calls.count).toBe(1);

    await dark.host().submit("dark");
    expect(s.store.board().options).toMatchObject({ "blockr.test": { theme: "dark" } });
    // The submit is no undo step, since undo leaves board option values as
    // they are, and neither is what core adds.
    expect(s.store.canUndo()).toBe(false);
    expect(s.store.canUndo("blockr.core")).toBe(false);

    // Core keeps no default, so it calls the default again, and the host
    // keeps the value it gave meanwhile.
    s.store.apply({ options: { unset: [THEME] } });
    await tick();
    expect(s.store.board().options).toMatchObject({ "blockr.test": { theme: "light" } });
    expect(dark.mounts.map(({ seen }) => seen)).toEqual([
      ["light", "dark", "light"],
      ["light", "dark", "light"],
    ]);
    expect(calls.count).toBe(2);
  });

  test("leaves its element empty, and renders nothing, where the board lacks the value and the default fails, which the board option's notification says", async () => {
    const reported = logged();
    const broken = ui();
    const s = await setup([
      ...options(ui().mod),
      {
        id: BROKEN,
        label: "Broken",
        category: "Test options",
        schema: { type: "number" },
        default: () => Promise.reject(new Error("No value today.")),
        ui: broken.mod,
      },
    ]);
    const el = document.createElement("div");
    s.mounts.mountOption(el, BROKEN);
    await tick();
    reported.restore();

    const why =
      'The default of the board option "broken of blockr.test", which the UI of the board option "broken of blockr.test" requires, failed: No value today.';
    expect(el.textContent).toBe("");
    expect(s.raised).toEqual([
      {
        severity: "error",
        message: why,
        source: { kind: "core", code: "board_option_failed", module: { object: { option: BROKEN }, package: "blockr.test" } },
        about: { option: BROKEN },
      },
    ]);
    expect(reported.errors().map((line) => line.message)).toEqual([why]);
    expect(broken.mounts).toHaveLength(0);
    expect(nestedValue(s.store.board().options, BROKEN)).toBeUndefined();
  });

  test("rejects a submit with what refused it", async () => {
    const rows = ui();
    const s = await setup(options(rows.mod));
    s.mounts.mountOption(document.createElement("div"), N_ROWS);
    await tick();

    await expect(rows.host().submit(0)).rejects.toThrow();
    expect(s.store.board().options).toMatchObject({ "blockr.core": { n_rows: 50 } });
  });

  test("sends the board option's requests to R, whose answers core never keeps", async () => {
    const rows = ui();
    const s = await setup(options(rows.mod));
    s.mounts.mountOption(document.createElement("div"), N_ROWS);
    await tick();

    const first = rows.host().request("list_dir", { path: "a" });
    const second = rows.host().request("list_dir", { path: "a" });
    await tick();
    const sent = s.r.asked("request");
    expect(sent).toMatchObject([
      { kind: "request", type: "option", option: N_ROWS, name: "list_dir", args: { path: "a" } },
      { kind: "request", type: "option", option: N_ROWS, name: "list_dir", args: { path: "a" } },
    ]);
    const warning = { severity: "warning" as const, class: ["simpleWarning", "warning", "condition"], phase: "request" as const, message: "NAs introduced by coercion" };
    s.r.reply({ id: sent[0]?.id ?? "", status: "ok", value: ["x"], conditions: [warning] });
    s.r.reply({
      id: sent[1]?.id ?? "",
      status: "error",
      conditions: [{ severity: "error", class: ["simpleError", "error", "condition"], phase: "request", message: "gone" }],
    });
    await expect(first).resolves.toEqual(["x"]);
    await expect(second).rejects.toBeInstanceOf(RequestError);
    // Each reply goes on as R's latest to a request of its name.
    expect(s.replies).toEqual([
      [{ object: { option: N_ROWS }, package: "blockr.core" }, { type: "option", name: "list_dir" }, [warning]],
      [
        { object: { option: N_ROWS }, package: "blockr.core" },
        { type: "option", name: "list_dir" },
        [{ severity: "error", class: ["simpleError", "error", "condition"], phase: "request", message: "gone" }],
      ],
    ]);
  });

  test("raises what the module gives its notify(), naming the board option's module, with the package that lists it, until the mount ends", async () => {
    const rows = ui();
    const s = await setup(options(rows.mod));
    const unmount = s.mounts.mountOption(document.createElement("div"), N_ROWS);
    await tick();
    const given: Raised = { severity: "warning", code: "large", message: "Many rows slow the table.", about: null };
    const withdraw = rows.host().notify(given);
    rows.host().notify({ ...given, code: "other" });
    expect(s.notified).toEqual([
      { module: { object: { option: N_ROWS }, package: "blockr.core" }, notification: given },
      { module: { object: { option: N_ROWS }, package: "blockr.core" }, notification: { ...given, code: "other" } },
    ]);
    withdraw();
    withdraw();
    expect(s.notified.map((n) => n.notification.code)).toEqual(["other"]);
    expect(() => rows.host().notify({ ...given, severity: "fatal" } as unknown as Raised)).toThrow(
      'The severity of a notification is "message", "warning" or "error", not "fatal".',
    );

    unmount();
    await tick();
    expect(s.notified).toEqual([]);
    rows.host().notify(given);
    expect(s.notified).toEqual([]);
  });

  test("logs what the module gives its host's log, naming the package that lists the board option", async () => {
    const rows = ui();
    const s = await setup(options(rows.mod));
    s.mounts.mountOption(document.createElement("div"), N_ROWS);
    await tick();
    const reported = logged();
    rows.host().log.debug("Paged.", { n: 10 });
    reported.restore();
    expect(reported.lines().map(({ level, package: pkg, message, attributes }) => ({ level, package: pkg, message, attributes }))).toEqual([
      { level: "debug", package: "blockr.core", message: "Paged.", attributes: { n: 10 } },
    ]);
  });
});

describe("a mount", () => {
  test("adds no other board option for its module, which reads its own value alone", async () => {
    // A module in plain JS may still name board options, which core ignores.
    const dark = ui(["n_rows"]);
    const s = await setup(options(ui().mod, { count: 0 }, dark.mod), {
      reply: { ...hello, board: { ...hello.board, board: { ...hello.board.board, options: {} } } },
    });
    s.mounts.mountOption(document.createElement("div"), THEME);
    await tick();

    // The board holds the value of theme alone.
    expect(s.store.board().options).toEqual({ "blockr.test": { theme: "light" } });
  });

  test("ends its UI and leaves its element empty once a delta removes the value and the default does not go onto the board again, which the board option's notification says", async () => {
    const reported = logged();
    const shown = ui();
    let calls = 0;
    const once: Option = {
      id: ONCE,
      label: "Once",
      category: "Test options",
      schema: { type: "number" },
      default: () => (++calls === 1 ? Promise.resolve(1) : Promise.reject(new Error("No value any more."))),
      ui: shown.mod,
    };
    const s = await setup([...options(ui().mod), once]);
    const el = document.createElement("div");
    s.mounts.mountOption(el, ONCE);
    await tick();
    expect(shown.host().value()).toBe(1);

    s.store.apply({ options: { unset: [ONCE] } });
    await tick();
    reported.restore();

    const why =
      'The default of the board option "once of blockr.test", which the UI of the board option "once of blockr.test" requires, failed: No value any more.';
    expect(el.textContent).toBe("");
    expect(s.raised.map((n) => [n.source, n.about, n.message])).toEqual([
      [{ kind: "core", code: "board_option_failed", module: { object: { option: ONCE }, package: "blockr.test" } }, { option: ONCE }, why],
    ]);
    expect(shown.cleanups()).toBe(1);
    expect(reported.errors().map((line) => line.message)).toEqual([why]);
  });

  test("names the board option where the UI of its definition fails in render()", async () => {
    const failing: OptionModule = {
      render() {
        throw new Error("boom");
      },
    };
    const reported = logged();
    const s = await setup(options(failing));
    const el = document.createElement("div");
    s.mounts.mountOption(el, N_ROWS);
    await tick();
    reported.restore();

    const message = 'The UI of the board option "n_rows of blockr.core" failed in render(): boom';
    expect(el.textContent).toBe("");
    expect(s.raised).toEqual([
      {
        severity: "error",
        message,
        source: { kind: "core", code: "module_failed", module: { object: { option: N_ROWS }, package: "blockr.core" } },
        about: { option: N_ROWS },
      },
    ]);
    expect(reported.errors().map((line) => line.message)).toEqual([message]);
  });

  test("ends once another board opens, after which submit() rejects and core mounts nothing more", async () => {
    const rows = ui();
    const s = await setup(options(rows.mod));
    const el = document.createElement("div");
    s.mounts.mountOption(el, N_ROWS);
    await tick();
    const host = rows.host();

    s.end();
    expect(rows.cleanups()).toBe(1);
    expect(rows.mounts[0]?.signal.aborted).toBe(true);
    expect(el.textContent).toBe("");
    await expect(host.submit(10)).rejects.toThrow("Another board opened");
    expect(() => s.mounts.mountOption(document.createElement("div"), N_ROWS)).toThrow(
      "Another board opened, so core mounts nothing more of the board before.",
    );
  });

  test("ends once the work in which the frontend called its cleanup is done, and throws at once for a board option that no package registers", async () => {
    const rows = ui();
    const s = await setup(options(rows.mod));
    const unmount = s.mounts.mountOption(document.createElement("div"), N_ROWS);
    await tick();
    unmount();
    expect(rows.cleanups()).toBe(0);
    await tick();
    expect(rows.cleanups()).toBe(1);

    expect(() => s.mounts.mountOption(document.createElement("div"), ZOOM)).toThrow(
      'No package registers the board option "zoom of blockr.test" whose UI to mount.',
    );
  });

  test("lets its UI submit an edit still pending as it unmounts", async () => {
    let submitted: Promise<void> | undefined;
    const pending: OptionModule = {
      render({ host }) {
        return () => {
          submitted = host.submit(60);
        };
      },
    };
    const s = await setup(options(pending));
    const unmount = s.mounts.mountOption(document.createElement("div"), N_ROWS);
    await tick();

    unmount();
    await tick();

    await expect(submitted).resolves.toBeUndefined();
    expect(s.store.board().options).toMatchObject({ "blockr.core": { n_rows: 60 } });
  });
});

describe("a board option that keeps its value with the user", () => {
  const key = pickKey(DARK_MODE);

  // Core's board options, with the UI given for dark_mode, whose value stays
  // with the user, and the local storage given, which keeps the user's picks.
  // R gives the version given of dark_mode's shape, 1 unless given, to which
  // the migrate given converts a value.
  async function picking(
    dark: OptionModule,
    storage = memoryStorage(),
    { version = 1, migrate }: { version?: number; migrate?: Option["migrate"] } = {},
  ) {
    const defs = options(ui().mod).map((def) =>
      def.id === DARK_MODE ? { ...def, ui: dark, ...(migrate === undefined ? {} : { migrate }) } : def,
    );
    const reply = withOptions([DARK_MODE], hello, { "blockr.core": { dark_mode: version } });
    const s = await setup(defs, { reply, userPicks: createUserPicks(storage) });
    return { ...s, storage };
  }

  // A local storage that holds the user's pick given of dark_mode, of the
  // version given of its shape, 1 unless given.
  function holding(value: Json, version = 1) {
    return memoryStorage({ [key]: JSON.stringify({ value, version }) });
  }

  // The user's pick of dark_mode that the local storage keeps, or null for
  // none.
  function kept(storage: LocalStorage): unknown {
    const text = storage.getItem(key);
    return text === null ? null : JSON.parse(text);
  }

  // The messages of what core logged at the level given.
  function at(reported: Logged, level: LogLine["level"]): readonly string[] {
    return reported.lines().filter((line) => line.level === level).map((line) => line.message);
  }

  test("goes onto the board with its default where the user picked none, which core stores nothing for", async () => {
    const dark = ui();
    const s = await picking(dark.mod);
    s.mounts.mountOption(document.createElement("div"), DARK_MODE);
    await tick();

    expect(dark.host().value()).toBe("light");
    expect(s.store.board().options).toMatchObject({ "blockr.core": { dark_mode: "light" } });
    expect(kept(s.storage)).toBeNull();
  });

  test("goes onto the board with the user's pick in place of its default, and keeps what its UI submits as the user's pick, with the version of its shape", async () => {
    const dark = ui();
    const s = await picking(dark.mod, holding("dark"));
    s.mounts.mountOption(document.createElement("div"), DARK_MODE);
    await tick();
    expect(dark.host().value()).toBe("dark");
    expect(s.store.board().options).toMatchObject({ "blockr.core": { dark_mode: "dark" } });

    await dark.host().submit("light");
    expect(dark.mounts[0]?.seen).toEqual(["dark", "light"]);
    expect(kept(s.storage)).toEqual({ value: "light", version: 1 });
  });

  test("takes what a command sets as the user's pick, and forgets the pick once a delta removes the value", async () => {
    const s = await picking(ui().mod);
    s.mounts.mountOption(document.createElement("div"), DARK_MODE);
    await tick();

    s.store.apply({ options: { set: [{ id: DARK_MODE, value: "dark" }] } }, "assistant");
    expect(kept(s.storage)).toEqual({ value: "dark", version: 1 });

    // Core puts the default back, and stores nothing for it.
    s.store.apply({ options: { unset: [DARK_MODE] } });
    await tick();
    expect(s.store.board().options).toMatchObject({ "blockr.core": { dark_mode: "light" } });
    expect(kept(s.storage)).toBeNull();
  });

  test("forgets a pick that the board refuses, and takes the default, which it logs", async () => {
    const reported = logged();
    const dark = ui();
    const s = await picking(dark.mod, holding("blue"));
    s.mounts.mountOption(document.createElement("div"), DARK_MODE);
    await tick();
    reported.restore();

    expect(dark.host().value()).toBe("light");
    expect(kept(s.storage)).toBeNull();
    expect(at(reported, "warn")).toEqual([
      expect.stringMatching(/^Core forgot the user's pick of the board option "dark_mode of blockr.core" and takes its default instead: /),
    ]);
  });

  test("takes a pick of an earlier version of its shape through its migrate, while the browser keeps the pick as it is", async () => {
    const dark = ui();
    const converted: [Json, number][] = [];
    const s = await picking(dark.mod, holding(true), {
      version: 2,
      migrate(value, version) {
        converted.push([value, version]);
        return value === true ? "dark" : "light";
      },
    });
    s.mounts.mountOption(document.createElement("div"), DARK_MODE);
    await tick();

    expect(converted).toEqual([[true, 1]]);
    expect(dark.host().value()).toBe("dark");
    expect(kept(s.storage)).toEqual({ value: true, version: 1 });

    // What its UI submits records the version that R gives.
    await dark.host().submit("light");
    expect(kept(s.storage)).toEqual({ value: "light", version: 2 });
  });

  test("leaves a pick of a later version of its shape alone, as an app that runs a later version of the package stores, and takes the default", async () => {
    const reported = logged();
    const dark = ui();
    const s = await picking(dark.mod, holding("dark", 2));
    s.mounts.mountOption(document.createElement("div"), DARK_MODE);
    await tick();
    reported.restore();

    expect(dark.host().value()).toBe("light");
    expect(kept(s.storage)).toEqual({ value: "dark", version: 2 });
    expect(at(reported, "warn")).toEqual([]);
    expect(at(reported, "debug")).toContain(
      'Core takes the default of the board option "dark_mode of blockr.core" and leaves the user\'s pick of it alone, which records version 2 of its shape, while R gives version 1.',
    );
  });

  test("forgets a pick whose migration fails, and takes the default, which it logs", async () => {
    const reported = logged();
    const dark = ui();
    const s = await picking(dark.mod, holding(true), {
      version: 2,
      migrate() {
        throw new Error("No mode.");
      },
    });
    s.mounts.mountOption(document.createElement("div"), DARK_MODE);
    await tick();
    reported.restore();

    expect(dark.host().value()).toBe("light");
    expect(kept(s.storage)).toBeNull();
    expect(at(reported, "warn")).toEqual([
      'Core forgot the user\'s pick of the board option "dark_mode of blockr.core" and takes its default instead: The migration of the board option "dark_mode of blockr.core" failed: No mode.',
    ]);
  });
});
