// The toasts of a frontend, followed from notifications that the test sets, as
// CoreApi's would hold them, by a rule that the test gives. React Aria's queue
// holds them, and its region, which the page tests of core's basic frontend
// draw, times them (../modules/basic/index.test.tsx).

import { afterEach, describe, expect, test } from "vitest";
import type { Board } from "../types/board.ts";
import type { CoreApi, Notification } from "../types/core-api.ts";
import { holding } from "../testing/notifications.ts";
import { interned } from "../internal/index.ts";
import { concerned, createToasts, isReload } from "./index.ts";
import type { Toasts } from "./index.ts";

// The five seconds for which the guides promise that a message's toast
// shows, in milliseconds.
const SHOWN_FOR = 5000;

// The classes of core's storage plugin and of its Edit board plugin.
const STORAGE = interned("blockr.core", "file_storage_plugin");
const EDIT = interned("blockr.core", "edit_board_plugin");

// A notification that a plugin of core's raised, of the severity given.
function raised(id: string, severity: Notification["severity"], about?: Notification["about"]): Notification {
  return {
    id,
    severity,
    message: `${severity} ${id}`,
    source: { kind: "module", module: { object: { plugin: STORAGE }, package: "blockr.core" }, code: "saved" },
    ...(about === undefined ? {} : { about }),
  };
}

// The ids of the notifications whose toasts show, top to bottom, as the
// region lays out the queue, whose latest toast comes first.
const ids = (toasts: Toasts): string[] => toasts.queue.visibleToasts.map((toast) => toast.content.id).reverse();

// Closes the toast of the notification, as the user or its five seconds do.
function close(toasts: Toasts, id: string): void {
  const toast = toasts.queue.visibleToasts.find((shown) => shown.content.id === id);
  if (toast === undefined) throw new Error(`Found no toast of ${id}.`);
  toasts.queue.close(toast.key);
}

// The toasts of the notifications for which the rule holds, every one unless
// given.
const made: Toasts[] = [];
function toastsFromNotifications(
  notifications: Pick<CoreApi["notifications"], "get" | "subscribe">,
  toasted: (notification: Notification) => boolean = () => true,
): Toasts {
  const toasts = createToasts(notifications, toasted);
  made.push(toasts);
  return toasts;
}

// The rule of core's basic frontend, which shows the Edit board plugin in a
// section of its own: a toast for each notification that concerns neither a
// block nor that plugin.
function basicRule({ about }: Notification): boolean {
  return about === undefined || !("block" in about || ("plugin" in about && about.plugin === EDIT));
}

afterEach(() => {
  for (const toasts of made.splice(0)) toasts.stop();
});

describe("the toasts", () => {
  test("show each notification for which the frontend's rule holds, whatever its severity, in the order they came", () => {
    const given = holding([raised("a", "error"), raised("b", "message", { block: "b" }), raised("c", "warning", { stack: "s" })]);
    const toasts = toastsFromNotifications(given.notifications, basicRule);

    expect(ids(toasts)).toEqual(["a", "c"]);
    const [shown] = toasts.queue.visibleToasts;
    given.set([
      ...given.notifications.get(),
      raised("d", "message", { plugin: STORAGE }),
      raised("e", "error", { plugin: EDIT }),
    ]);
    expect(ids(toasts)).toEqual(["a", "c", "d"]);
    expect(toasts.queue.visibleToasts[1]).toBe(shown);
  });

  test("give a message's toast five seconds, and none to a warning's or an error's, which stay until the user closes them", () => {
    const toasts = toastsFromNotifications(holding([raised("m", "message"), raised("w", "warning"), raised("e", "error")]).notifications);

    expect(toasts.queue.visibleToasts.map((toast) => [toast.content.id, toast.timeout])).toEqual([
      ["e", undefined],
      ["w", undefined],
      ["m", SHOWN_FOR],
    ]);
  });

  test("go as soon as core withdraws their notifications, and do not come back while a notification holds once they faded or the user closed them", () => {
    const given = holding([raised("m", "message"), raised("w", "warning"), raised("e", "error")]);
    const toasts = toastsFromNotifications(given.notifications);

    close(toasts, "w");
    close(toasts, "m");
    expect(ids(toasts)).toEqual(["e"]);
    // Core holds the same notifications in a new array.
    given.set([...given.notifications.get()]);
    expect(ids(toasts)).toEqual(["e"]);

    given.set([raised("w", "warning")]);
    expect(ids(toasts)).toEqual([]);
    // A notification that core raises again once it withdrew it, with the
    // same id, as one of core's own, shows again.
    given.set([raised("m", "message"), raised("e", "error")]);
    expect(ids(toasts)).toEqual(["m", "e"]);
  });

  test("follow the rule again on update(), as what it reads changes: a toast goes where the rule no longer holds, and comes back as the latest where it holds again, unless the user closed it", () => {
    // The rule reads a plugin that the frontend shows, as the dock's reads
    // the panels of the view that it shows.
    let shown: string | undefined;
    const rule = ({ about }: Notification): boolean => about === undefined || !("plugin" in about && about.plugin.id === shown);
    const session = interned("blockr.test", "session_plugin");
    const given = holding([
      raised("a", "error", { plugin: session }),
      raised("b", "warning"),
      raised("c", "message", { plugin: session }),
    ]);
    const toasts = toastsFromNotifications(given.notifications, rule);
    expect(ids(toasts)).toEqual(["a", "b", "c"]);

    // The frontend shows the plugin, without a change to the notifications.
    shown = "session_plugin";
    expect(ids(toasts)).toEqual(["a", "b", "c"]);
    toasts.update();
    expect(ids(toasts)).toEqual(["b"]);

    // The plugin goes, and its toasts come back as the latest, a message's
    // with its five seconds anew.
    shown = undefined;
    toasts.update();
    expect(ids(toasts)).toEqual(["b", "a", "c"]);
    expect(toasts.queue.visibleToasts.find((toast) => toast.content.id === "c")?.timeout).toBe(SHOWN_FOR);

    // A toast that the user closed stays closed as the rule changes back and
    // forth, while its notification holds.
    close(toasts, "a");
    shown = "session_plugin";
    toasts.update();
    shown = undefined;
    toasts.update();
    expect(ids(toasts)).toEqual(["b", "c"]);
  });

  test("stop following the notifications once stopped", () => {
    const given = holding([raised("m", "message")]);
    const toasts = toastsFromNotifications(given.notifications);

    toasts.stop();
    expect(given.listening()).toBe(0);
    given.set([raised("e", "error")]);
    expect(ids(toasts)).toEqual(["m"]);
  });
});

describe("what a toast names", () => {
  const board: Board = {
    id: "board",
    name: "Iris review",
    blocks: {
      a: { registry_id: interned("blockr.core", "dataset_block"), state: {}, name: "Iris", locked: null },
      b: { registry_id: interned("blockr.core", "head_block"), state: {}, name: "Head", locked: null },
    },
    links: { ab: { from: "a", to: "b", input: "data" } },
    stacks: { s: { name: "Inputs", blocks: ["a"], color: null } },
    options: {},
    plugins: {},
  };
  const core = {
    options: {
      registered: () =>
        new Map([[interned("blockr.core", "n_rows"), { label: "Rows shown" }]]) as unknown as ReturnType<
          CoreApi["options"]["registered"]
        >,
    },
    plugins: { appPlugins: () => new Map([[EDIT, { name: "Edit board" }]]) },
  };

  test("is the board object that the notification concerns, by the name the page shows for it, by its id where core no longer knows it, or the board", () => {
    expect(
      [
        undefined,
        { option: interned("blockr.core", "n_rows") },
        { option: interned("blockr.zoom", "zoom") },
        { plugin: EDIT },
        { plugin: interned("blockr.gone", "gone_plugin") },
        { stack: "s" },
        { stack: "gone" },
        { link: "ab" },
        { link: "gone" },
        { block: "b" },
      ].map((about) => concerned(about, core, board)),
    ).toEqual([
      "Board",
      'Board option "Rows shown"',
      'Board option "zoom of blockr.zoom"',
      'Plugin "Edit board"',
      'Plugin "gone_plugin of blockr.gone"',
      'Stack "Inputs"',
      'Stack "gone"',
      'Link from "Iris" to "Head"',
      'Link "gone"',
      'Block "Head"',
    ]);
  });

  test("offers to reload the page for core's page_reload_needed alone, whatever a module's code", () => {
    const reload: Notification = { id: "r", severity: "warning", message: "Reload.", source: { kind: "core", code: "page_reload_needed" } };
    const posing: Notification = {
      ...reload,
      id: "p",
      source: { kind: "module", module: { object: { plugin: STORAGE }, package: "blockr.core" }, code: "page_reload_needed" },
    };
    expect([reload, posing].map(isReload)).toEqual([true, false]);
  });
});
