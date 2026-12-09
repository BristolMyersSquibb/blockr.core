// How a frontend reads the storage controls of the app's storage plugin
// through core's React SDK, on a CoreApi for tests whose app runs a storage
// plugin of blockr.test in place of core's own, whose controls the test sets.
// Core's basic frontend draws them in its toolbar, which its page tests cover
// (../modules/basic/index.test.tsx).
// A test fails where it logs an error that it does not capture with logged(),
// so a test that captures none checks that nothing logged an error.

import type { ReactElement } from "react";
import { createRoot } from "react-dom/client";
import { afterEach, describe, expect, test } from "vitest";
import { step } from "@blockr/ui/stubs";
import type { PluginClass, Storage, StorageControl } from "../store/index.ts";
import { HELLO, stubCore } from "../stubs/index.ts";
import type { StubCore } from "../stubs/index.ts";
import { createLog } from "../log/index.ts";
import { logged } from "../testing/logged.ts";
import { listedModules } from "../testing/plugins.ts";
import { withoutPlugins, withPlugins } from "../testing/store.ts";
import type { PluginClassId } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";
import type { LogLine } from "../types/log.ts";
import { interned } from "../internal/index.ts";
import { buttonsFromControls, drawnControls, runButton, useStorageControls } from "./index.ts";
import type { DrawnControls, StorageButton } from "./index.ts";

// The class of core's own storage plugin, which the app of the fixture hello
// runs.
const FILE = interned("blockr.core", "file_storage_plugin");

// The class of the storage plugin of blockr.test.
const SESSION = interned("blockr.test", "session_plugin");

// The attributes of a line of the page's log about the storage plugin of
// blockr.test.
const ABOUT_SESSION = { "blockr.plugin.class_id": "session_plugin", "blockr.plugin.package": "blockr.test" };

type Controls = (args: { core: CoreApi; plugin: PluginClassId }) => readonly StorageControl[];

const stops: (() => void)[] = [];

afterEach(() => {
  for (const stop of stops.splice(0)) stop();
});

// A CoreApi for tests, stopped after the test.
async function stubbed(...args: Parameters<typeof stubCore>): Promise<StubCore> {
  const stub = await stubCore(...args);
  stops.push(stub.stop);
  return stub;
}

// A CoreApi for tests whose app runs the storage plugin of blockr.test in
// place of core's own. The plugin's controls() gives what the test sets, and
// its subscribe() calls back whenever the test sets them, unless the test
// gives a subscribe() of its own.
async function withStorage(controls: Controls, subscribe?: Storage["subscribe"]) {
  let current = controls;
  const listeners = new Set<() => void>();
  const cls: PluginClass = {
    id: SESSION,
    storage: {
      controls: (args) => current(args),
      subscribe:
        subscribe ??
        ((listener) => {
          listeners.add(listener);
          return () => {
            listeners.delete(listener);
          };
        }),
    },
  };
  const stub = await stubbed({
    hello: withPlugins({ "blockr.test": { session_plugin: { name: "Session", storage: true } } }, withoutPlugins(HELLO, FILE)),
    ...listedModules([cls]),
  });
  return {
    ...stub,
    set(next: Controls): void {
      current = next;
      for (const listener of [...listeners]) listener();
    },
    listening: () => listeners.size,
  };
}

// What each control shows: a button's label, a status's text, and a menu's
// label with what its items show.
function shown(controls: readonly StorageControl[]): unknown[] {
  return controls.map((control) => {
    if (control.kind === "menu") return { [control.label]: shown(control.items) };
    return control.kind === "button" ? control.label : control.text;
  });
}

// A button whose run() resolves at once.
function button(id: string, label = id, more: Partial<StorageButton> = {}): StorageButton {
  return { kind: "button", id, label, run: () => Promise.resolve(), ...more };
}

// Lines at error of the page's log, each by its package, its message, its
// attributes and the cause of its Error, if any.
function described(lines: readonly LogLine[]): unknown[] {
  return lines.map((line) => [line.package, line.message, line.attributes, line.error?.cause]);
}

// Draws a component that shows the storage controls that useStorageControls()
// gives, and keeps what it gave on each drawing.
async function drawn(core: CoreApi) {
  const given: (DrawnControls | undefined)[] = [];
  function Controls(): ReactElement {
    const controls = useStorageControls(core);
    given.push(controls);
    return <p>{controls === undefined ? "none" : JSON.stringify(shown(controls.controls))}</p>;
  }
  const el = document.createElement("div");
  const root = createRoot(el);
  await step(() => {
    root.render(<Controls />);
  });
  return {
    given,
    text: () => el.textContent,
    unmount: () =>
      step(() => {
        root.unmount();
      }),
  };
}

describe("drawnControls()", () => {
  test("gives undefined where the app runs no storage plugin, and core's own storage plugin by its class where the app runs no other", async () => {
    const none = await stubbed({ hello: withoutPlugins(HELLO, FILE) });
    expect(drawnControls(none.core)).toBeUndefined();

    const own = await stubbed();
    const controls = drawnControls(own.core);
    expect(controls?.plugin).toBe(FILE);
    expect(controls?.failure).toBeUndefined();
  });

  test("calls controls() with the CoreApi and the id of the storage plugin's class, and keeps, in their order, the first of the controls of one list that share an id, of the kinds that a frontend knows, in menus too", async () => {
    const calls: { core: CoreApi; plugin: PluginClassId }[] = [];
    const s = await withStorage((args) => {
      calls.push(args);
      return [
        { kind: "status", id: "user", text: "NS" },
        button("save", "Save"),
        // A kind that a later core may add, which this core does not know.
        { kind: "badge", id: "new", text: "New" } as unknown as StorageControl,
        button("save", "Save again"),
        {
          kind: "menu",
          id: "versions",
          label: "Versions",
          items: [button("restore", "Restore"), button("restore", "Restore again"), button("save", "Save a copy")],
        },
        { kind: "status", id: "user", text: "Nina" },
      ];
    });
    calls.length = 0;

    const controls = drawnControls(s.core);
    expect(calls).toHaveLength(1);
    expect(calls[0]?.core).toBe(s.core);
    expect(calls[0]?.plugin).toBe(SESSION);
    expect(controls?.plugin).toBe(SESSION);
    // A control of a menu may share an id with a control outside it, since
    // the two are in different lists.
    expect(shown(controls?.controls ?? [])).toEqual(["NS", "Save", { Versions: ["Restore", "Save a copy"] }]);
    expect(controls?.sharedIds).toEqual(["save", "restore", "user"]);
    expect(controls?.failure).toBeUndefined();
  });

  test("gives no control and why, naming the storage plugin's class, with what controls() threw as the cause, where controls() throws or gives what a frontend cannot read", async () => {
    const down = new Error("No session.");
    const s = await withStorage(() => {
      throw down;
    });

    const failed = drawnControls(s.core);
    expect(failed?.plugin).toBe(SESSION);
    expect([failed?.controls, failed?.sharedIds]).toEqual([[], []]);
    expect(failed?.failure?.message).toBe('The storage controls of the plugin "session_plugin of blockr.test" failed: No session.');
    expect(failed?.failure?.cause).toBe(down);

    // No list, a control that is no object, and a menu whose items are no
    // list.
    for (const given of [undefined, [null], [{ kind: "menu", id: "versions", label: "Versions", items: 3 }]]) {
      s.set(() => given as unknown as readonly StorageControl[]);
      const unread = drawnControls(s.core);
      expect(unread?.controls, JSON.stringify(given)).toEqual([]);
      expect(unread?.failure?.message).toMatch(/^The storage controls of the plugin "session_plugin of blockr\.test" failed: /);
      expect(unread?.failure?.cause).toBeInstanceOf(TypeError);
    }
  });
});

describe("buttonsFromControls()", () => {
  test("gives the buttons, those in menus too, in the order in which a frontend draws them", () => {
    const controls: StorageControl[] = [
      { kind: "status", id: "user", text: "NS" },
      button("save"),
      {
        kind: "menu",
        id: "versions",
        label: "Versions",
        items: [
          button("restore"),
          { kind: "menu", id: "older", label: "Older", items: [button("v1")] },
          { kind: "status", id: "latest", text: "Version 3" },
        ],
      },
      button("share", "Share", { disabled: true }),
    ];
    expect(buttonsFromControls(controls).map((b) => b.id)).toEqual(["save", "restore", "v1", "share"]);
    expect(buttonsFromControls([])).toEqual([]);
  });
});

describe("runButton()", () => {
  test("calls run() before it awaits anything, and writes a run() that fails to the page's log as a line of blockr.core, with its Error", async () => {
    // What runButton() reads of CoreApi: core's log.
    const core = { log: createLog };
    const ran: string[] = [];
    const down = new Error("Connect is down.");
    const rejecting = button("save", "Save", {
      run: () => {
        ran.push("save");
        return Promise.reject(down);
      },
    });
    const throwing = button("open", "Open", {
      run: () => {
        ran.push("open");
        throw new Error("Not signed in.");
      },
    });

    const reported = logged();
    let lines: readonly LogLine[];
    try {
      const running = runButton(core, rejecting);
      expect(ran).toEqual(["save"]);
      await running;
      await runButton(core, throwing);
      await runButton(core, button("share"));
    } finally {
      reported.restore();
      lines = reported.errors();
    }
    expect(lines.map((line) => [line.package, line.message])).toEqual([
      ["blockr.core", "Connect is down."],
      ["blockr.core", "Not signed in."],
    ]);
    expect(lines[0]?.error).toBe(down);
  });
});

describe("useStorageControls()", () => {
  test("gives undefined where the app runs no storage plugin", async () => {
    const s = await stubbed({ hello: withoutPlugins(HELLO, FILE) });
    const page = await drawn(s.core);
    expect(page.text()).toBe("none");
    await page.unmount();
  });

  test("gives what drawnControls() gives, and draws again as the storage's subscribe() calls back and as the board changes, until the component goes", async () => {
    const named: Controls = ({ core }) => [{ kind: "status", id: "board", text: core.store.board().name }];
    const s = await withStorage(named);
    const page = await drawn(s.core);
    expect(page.text()).toBe(JSON.stringify([s.core.store.board().name]));
    expect(page.given.at(-1)).toEqual(drawnControls(s.core));
    expect(s.listening()).toBe(1);

    await step(() => {
      s.set(() => [{ kind: "status", id: "saved", text: "Saved" }]);
    });
    expect(page.text()).toBe(JSON.stringify(["Saved"]));

    await step(() => {
      s.set(named);
    });
    await step(() => {
      s.core.store.apply({ name: "Renamed" });
    });
    expect(page.text()).toBe(JSON.stringify(["Renamed"]));

    await page.unmount();
    expect(s.listening()).toBe(0);
  });

  test("logs each problem once as it comes, as a line of blockr.core that names the storage plugin's class, and again only after it went", async () => {
    const down = new Error("No session.");
    const throwing: Controls = () => {
      throw down;
    };
    // Two controls share an id.
    const twice: Controls = () => [button("save", "Save"), button("save", "Save again")];
    const s = await withStorage(throwing);
    const reported = logged();
    const seen: unknown[][] = [];
    try {
      const page = await drawn(s.core);
      expect(page.text()).toBe(JSON.stringify([]));
      seen.push(described(reported.errors()));

      // The component draws again with the same problem, which the page's
      // log does not get again.
      await step(() => {
        s.set(throwing);
      });
      await step(() => {
        s.core.store.apply({ name: "Renamed" });
      });
      expect(page.given).toHaveLength(3);
      seen.push(described(reported.errors()));

      // The same two controls share an id, without and then with a third
      // control.
      await step(() => {
        s.set(twice);
      });
      await step(() => {
        s.set(() => [...twice({ core: s.core, plugin: SESSION }), button("share", "Share")]);
      });
      expect(page.text()).toBe(JSON.stringify(["Save", "Share"]));
      seen.push(described(reported.errors()));

      // The failure comes back.
      await step(() => {
        s.set(throwing);
      });
      seen.push(described(reported.errors()));
      await page.unmount();
    } finally {
      reported.restore();
    }
    const failed = ["blockr.core", 'The storage controls of the plugin "session_plugin of blockr.test" failed: No session.', ABOUT_SESSION, down];
    const shared = [
      "blockr.core",
      'Storage controls of one list of the plugin "session_plugin of blockr.test" share the ids "save", so only the first of each draws.',
      ABOUT_SESSION,
      undefined,
    ];
    expect(seen).toEqual([[failed], [failed], [failed, shared], [failed, shared, failed]]);
  });

  test("logs why subscribe() failed as a line of blockr.core that names the storage plugin's class, and still draws the controls", async () => {
    const closed = new Error("No channel.");
    const s = await withStorage(
      () => [button("save", "Save")],
      () => {
        throw closed;
      },
    );
    const reported = logged();
    let lines: readonly LogLine[];
    try {
      const page = await drawn(s.core);
      expect(page.text()).toBe(JSON.stringify(["Save"]));
      await page.unmount();
    } finally {
      reported.restore();
      lines = reported.errors();
    }
    expect(lines.map((line) => [line.package, line.message, line.attributes])).toEqual([["blockr.core", "No channel.", ABOUT_SESSION]]);
    expect(lines[0]?.error).toBe(closed);
  });
});
