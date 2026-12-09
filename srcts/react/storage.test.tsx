// How a frontend reads the storage controls of the app's storage plugin
// through core's React SDK, on a CoreApi for tests whose app runs a storage
// plugin of blockr.test in place of core's own, whose controls the test sets.
// Core's basic frontend draws them in its toolbar, which its page tests cover
// (../modules/basic/index.test.tsx).
// A test fails where it logs an error that it does not capture with logged(),
// so a test that captures none checks that nothing logged an error.

import { act } from "react";
import type { ReactElement } from "react";
import { createRoot } from "react-dom/client";
import { afterEach, describe, expect, test } from "vitest";
import { step } from "@blockr/ui/stubs";
import type { Storage, StorageControl } from "../store/index.ts";
import { HELLO, stubCore } from "../stubs/index.ts";
import type { StubCore } from "../stubs/index.ts";
import { createLog } from "../log/index.ts";
import { logged } from "../testing/logged.ts";
import { storagePlugin } from "../testing/storage.ts";
import type { Controls } from "../testing/storage.ts";
import { withoutPlugins } from "../testing/store.ts";
import type { PluginClassId } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";
import type { LogLine } from "../types/log.ts";
import { interned } from "../internal/index.ts";
import { buttonsFromControls, runButton, storageControls, useStorageControls } from "./index.ts";
import type { DrawnStorageControls, StorageButton } from "./index.ts";

// The class of core's own storage plugin, which the app of the fixture hello
// runs.
const FILE = interned("blockr.core", "file_storage_plugin");

// The class of the storage plugin of blockr.test.
const SESSION = interned("blockr.test", "session_plugin");

// The attributes of a line of the page's log about the storage plugin of
// blockr.test.
const ABOUT_SESSION = { "blockr.plugin.class_id": "session_plugin", "blockr.plugin.package": "blockr.test" };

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

// A CoreApi for tests whose app runs the storage plugin of blockr.test,
// "Session", in place of core's own, with what sets its controls and how many
// listen to them, as storagePlugin() gives them.
async function withStorage(controls: Controls, subscribe?: Storage["subscribe"]) {
  const plugin = storagePlugin(controls, subscribe);
  const stub = await stubbed(plugin.options);
  return {
    // The CoreApi of the board that is open, which core makes anew for each
    // board that opens.
    get core(): CoreApi {
      return stub.core;
    },
    settled: stub.settled,
    set: plugin.set,
    listening: plugin.listening,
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
// gives for a CoreApi, and keeps what it gave on each drawing. Through
// redraw(), the component draws again with another CoreApi, as React draws a
// component whose props change.
async function drawn(core: CoreApi) {
  const given: (DrawnStorageControls | undefined)[] = [];
  function Controls(props: { core: CoreApi }): ReactElement {
    const controls = useStorageControls(props.core);
    given.push(controls);
    return <p>{controls === undefined ? "none" : JSON.stringify(shown(controls.controls))}</p>;
  }
  const el = document.createElement("div");
  const root = createRoot(el);
  const redraw = (next: CoreApi): Promise<void> =>
    step(() => {
      root.render(<Controls core={next} />);
    });
  await redraw(core);
  return {
    given,
    text: () => el.textContent,
    redraw,
    unmount: () =>
      step(() => {
        root.unmount();
      }),
  };
}

describe("storageControls()", () => {
  test("gives undefined where the app runs no storage plugin, and core's own storage plugin by its class where the app runs no other", async () => {
    const none = await stubbed({ hello: withoutPlugins(HELLO, FILE) });
    expect(storageControls(none.core)).toBeUndefined();

    const own = await stubbed();
    const controls = storageControls(own.core);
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

    const controls = storageControls(s.core);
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

  test("gives no control and why, naming the storage plugin by its name, with what controls() threw as the cause, where controls() throws or gives what a frontend cannot read", async () => {
    const down = new Error("No session.");
    const s = await withStorage(() => {
      throw down;
    });

    const failed = storageControls(s.core);
    expect(failed?.plugin).toBe(SESSION);
    expect([failed?.controls, failed?.sharedIds]).toEqual([[], []]);
    expect(failed?.failure?.message).toBe('The storage controls of the plugin "Session" failed: No session.');
    expect(failed?.failure?.cause).toBe(down);

    // No list, a control that is no object, and a menu whose items are no
    // list.
    for (const given of [undefined, [null], [{ kind: "menu", id: "versions", label: "Versions", items: 3 }]]) {
      s.set(() => given as unknown as readonly StorageControl[]);
      const unread = storageControls(s.core);
      expect(unread?.controls, JSON.stringify(given)).toEqual([]);
      expect(unread?.failure?.message).toMatch(/^The storage controls of the plugin "Session" failed: /);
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

  test("gives what storageControls() gives, and draws again as the storage's subscribe() calls back and as the board changes, until the component goes", async () => {
    const named: Controls = ({ core }) => [{ kind: "status", id: "board", text: core.store.board().name }];
    const s = await withStorage(named);
    const page = await drawn(s.core);
    expect(page.text()).toBe(JSON.stringify([s.core.store.board().name]));
    expect(page.given.at(-1)).toEqual(storageControls(s.core));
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

  test("logs each problem once as it comes, as a line of blockr.core whose attributes name the storage plugin's class, and again only after it went", async () => {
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
    const failed = ["blockr.core", 'The storage controls of the plugin "Session" failed: No session.', ABOUT_SESSION, down];
    const shared = [
      "blockr.core",
      'Storage controls of one list of the plugin "session_plugin of blockr.test" share the ids "save", so only the first of each draws.',
      ABOUT_SESSION,
      undefined,
    ];
    expect(seen).toEqual([[failed], [failed], [failed, shared], [failed, shared, failed]]);
  });

  test("gives no control and why where subscribe() throws, naming the storage plugin by its name, and logs why once, with what subscribe() threw as the cause", async () => {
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
      expect(page.text()).toBe(JSON.stringify([]));
      const failed = page.given.at(-1);
      expect(failed?.plugin).toBe(SESSION);
      expect(failed?.failure?.message).toBe('The storage controls of the plugin "Session" failed: No channel.');
      expect(failed?.failure?.cause).toBe(closed);

      // The component draws again as the board changes, with the same failure.
      await step(() => {
        s.core.store.apply({ name: "Renamed" });
      });
      expect(page.text()).toBe(JSON.stringify([]));
      expect(page.given.at(-1)?.failure).toBe(failed?.failure);
      await page.unmount();
    } finally {
      reported.restore();
      lines = reported.errors();
    }
    expect(described(lines)).toEqual([["blockr.core", 'The storage controls of the plugin "Session" failed: No channel.', ABOUT_SESSION, closed]]);
  });

  test("calls subscribe() again as it gets the CoreApi of the next board, so that a failure of subscribe() holds while its board is open", async () => {
    const closed = new Error("No channel.");
    // Who listens to the storage, whose subscribe() throws as it is first
    // called.
    const listeners = new Set<() => void>();
    let refusals = 1;
    const s = await withStorage(
      () => [button("save", "Save")],
      (listener) => {
        if (refusals > 0) {
          refusals--;
          throw closed;
        }
        listeners.add(listener);
        return () => {
          listeners.delete(listener);
        };
      },
    );
    const reported = logged();
    let lines: readonly LogLine[];
    try {
      const page = await drawn(s.core);
      expect(page.given.at(-1)?.failure?.cause).toBe(closed);

      // The next board opens, under another name, which starts core again.
      await act(async () => {
        await s.core.store.open(JSON.stringify({ ...HELLO.board, board: { ...HELLO.board.board, name: "Next" } }));
        await s.settled();
      });
      await page.redraw(s.core);
      expect(page.given.at(-1)?.failure).toBeUndefined();
      expect(page.text()).toBe(JSON.stringify(["Save"]));
      expect(listeners.size).toBe(1);

      await step(() => {
        s.set(() => [{ kind: "status", id: "saved", text: "Saved" }]);
        for (const listener of [...listeners]) listener();
      });
      expect(page.text()).toBe(JSON.stringify(["Saved"]));

      await page.unmount();
      expect(listeners.size).toBe(0);
    } finally {
      reported.restore();
      lines = reported.errors();
    }
    expect(described(lines)).toEqual([["blockr.core", 'The storage controls of the plugin "Session" failed: No channel.', ABOUT_SESSION, closed]]);
  });
});
