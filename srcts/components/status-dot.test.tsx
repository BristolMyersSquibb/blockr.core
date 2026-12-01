// The status dot of a block, drawn with React for a block whose status and
// notifications the test gives, as the scheduler and CoreApi's notifications
// would give them.

import { afterEach, describe, expect, test } from "vitest";
import { draw, step, tipOnFocus } from "@blockr/ui/stubs";
import type { BlockStatus, Status } from "../scheduler/index.ts";
import type { Notification } from "../types/core-api.ts";
import { StatusDot } from "./index.ts";
import { statusDot } from "./status-dot.tsx";

// A status of the block, with nothing else of note.
function status(of: Status, running = false): BlockStatus {
  return {
    status: of,
    revision: 1,
    evaluated: of === "unevaluated" ? null : 1,
    running,
    conditions: [],
    stdout: "",
    stderr: "",
    summary: null,
    reason: null,
    keptWaiting: null,
    unsent: null,
  };
}

// An error about the output of the block `b`: R's, of the request output.
const outputError: Notification = {
  id: "o",
  severity: "error",
  message: "Cannot draw the plot",
  source: { kind: "r", class: ["simpleError", "error", "condition"], request: { type: "output" } },
  about: { block: "b" },
};

// An error that core raised about the output of the block `b`, for which R gave
// no answer.
const unanswered: Notification = {
  id: "u",
  severity: "error",
  message: 'R failed to make the output of block "b".',
  source: { kind: "core", code: "output_unanswered" },
  about: { block: "b" },
};

// An error that R raised as it evaluated the block `b`.
const evaluateError: Notification = {
  id: "e",
  severity: "error",
  message: "No rows",
  source: { kind: "r", class: ["simpleError", "error", "condition"], request: { type: "evaluate", phase: "block_eval" } },
  about: { block: "b" },
};

// A core whose scheduler holds the statuses given and whose notifications are
// those given, either of which the test changes and announces.
function stubbed(statuses: Readonly<Record<string, BlockStatus>>, notifications: readonly Notification[] = []) {
  const scheduled = new Set<(changed: readonly string[]) => void>();
  const notified = new Set<(all: readonly Notification[]) => void>();
  let current = { ...statuses };
  let all = notifications;
  return {
    core: {
      scheduler: {
        status: (block: string) => current[block],
        subscribe(fn: (changed: readonly string[]) => void) {
          scheduled.add(fn);
          return () => scheduled.delete(fn);
        },
      },
      notifications: {
        get: () => all,
        subscribe(fn: (all: readonly Notification[]) => void) {
          notified.add(fn);
          return () => notified.delete(fn);
        },
      },
    },
    async set(block: string, next: BlockStatus): Promise<void> {
      current = { ...current, [block]: next };
      await step(() => {
        for (const fn of scheduled) fn([block]);
      });
    },
    async notify(next: readonly Notification[]): Promise<void> {
      all = next;
      await step(() => {
        for (const fn of notified) fn(all);
      });
    },
  };
}

const unmounts: (() => void)[] = [];

afterEach(() => {
  for (const unmount of unmounts.splice(0)) unmount();
});

function drawn(core: ReturnType<typeof stubbed>["core"], className?: string): HTMLElement {
  const { el, unmount } = draw(<StatusDot core={core} block="b" className={className} />);
  unmounts.push(unmount);
  return el;
}

// The dot that the element holds.
function dotIn(el: HTMLElement): HTMLElement | null {
  return el.querySelector<HTMLElement>("[data-status]");
}

// The classes of the dot that give it the colour of a theme variable.
function tone(dot: HTMLElement): string[] {
  return dot.className.split(" ").filter((cls) => cls.startsWith("bc:text-"));
}

describe("statusDot", () => {
  test("gives each status its shape and its tooltip, as the table of the pages has them", () => {
    const table: readonly (readonly [Status, boolean, string])[] = [
      ["stale", false, "Inputs changed since this block last ran"],
      ["waiting", true, "Waiting for a data input"],
      ["invalid", false, "Set this block's inputs"],
      ["failed", false, "Evaluation failed"],
      ["ready", false, "Up to date"],
      ["unevaluated", true, "Not evaluated yet"],
    ];
    for (const [of, ring, tooltip] of table) {
      expect(statusDot(status(of), [])).toMatchObject({ status: of, ring, tooltip });
    }
  });

  test("draws each status in the theme variable that core maps it onto", () => {
    const tones: Readonly<Record<Status, string>> = {
      stale: "bc:text-muted-foreground",
      waiting: "bc:text-warning",
      invalid: "bc:text-warning",
      failed: "bc:text-destructive",
      ready: "bc:text-success",
      unevaluated: "bc:text-muted-foreground",
    };
    for (const [of, colour] of Object.entries(tones) as [Status, string][]) {
      expect(statusDot(status(of), [])?.tone).toBe(colour);
    }
  });

  test("reads failed while an error about the block's output holds, R's or core's, though the block is ready, but not for a stale block", () => {
    expect(statusDot(status("ready"), [outputError])?.status).toBe("failed");
    expect(statusDot(status("ready"), [unanswered])?.status).toBe("failed");
    expect(statusDot(status("waiting"), [unanswered])?.status).toBe("failed");
    // A stale block's errors were raised for inputs that it no longer has.
    expect(statusDot(status("stale"), [outputError])?.status).toBe("stale");
    // An error of the evaluation, or a warning about the output, leaves the
    // status as it is.
    expect(statusDot(status("ready"), [evaluateError])?.status).toBe("ready");
    expect(statusDot(status("ready"), [{ ...outputError, severity: "warning" }])?.status).toBe("ready");
  });

  test("gives no dot while the scheduler holds no status of the block", () => {
    expect(statusDot(undefined, [outputError])).toBeNull();
  });
});

describe("StatusDot", () => {
  test("draws the block's status, 8px across with an edge in the colour of a card, filled or a ring, and follows it as it changes", async () => {
    const stub = stubbed({ b: status("ready") });
    const el = drawn(stub.core);

    const shown = (): HTMLElement => {
      const dot = dotIn(el);
      if (dot === null) throw new Error("No dot");
      return dot;
    };
    expect(shown().dataset.status).toBe("ready");
    expect(shown().dataset.ring).toBeUndefined();
    expect(tone(shown())).toEqual(["bc:text-success"]);
    expect(shown().className).toContain("bc:size-[8px] bc:shrink-0 bc:rounded-full bc:ring-2 bc:ring-card");
    expect(shown().className).toContain("bc:bg-current");

    await stub.set("b", status("waiting"));
    expect(shown().dataset.status).toBe("waiting");
    expect(shown().dataset.ring).toBe("");
    expect(tone(shown())).toEqual(["bc:text-warning"]);
    expect(shown().className).toContain("bc:bg-card bc:inset-ring-[1.5px] bc:inset-ring-current");
    expect(shown().className).not.toContain("bc:bg-current");

    // A status of another block leaves the dot as it is.
    await stub.set("c", status("failed"));
    expect(shown().dataset.status).toBe("waiting");
  });

  test("reads failed as an error about the block's output comes, and its status again as the error goes", async () => {
    const stub = stubbed({ b: status("ready") });
    const el = drawn(stub.core);

    await stub.notify([{ ...outputError, about: { block: "c" } }]);
    expect(dotIn(el)?.dataset.status).toBe("ready");

    await stub.notify([outputError]);
    expect(dotIn(el)?.dataset.status).toBe("failed");
    expect(dotIn(el)?.getAttribute("aria-label")).toBe("Evaluation failed");

    await stub.notify([]);
    expect(dotIn(el)?.dataset.status).toBe("ready");
  });

  test("says what the status means in a tooltip, as the focus reaches the dot, and names itself so to a screen reader", async () => {
    const stub = stubbed({ b: status("unevaluated") });
    const el = drawn(stub.core);

    const dot = dotIn(el);
    expect(dot?.getAttribute("role")).toBe("img");
    expect(dot?.getAttribute("aria-label")).toBe("Not evaluated yet");
    expect(dot?.tabIndex).toBe(0);
    if (dot === null) throw new Error("No dot");
    expect(await tipOnFocus(dot)).toBe("Not evaluated yet");
  });

  test("takes the plugin's classes, which place it", () => {
    const el = drawn(stubbed({ b: status("ready") }).core, "bc:absolute bc:top-0");

    expect(dotIn(el)?.className).toContain("bc:absolute bc:top-0");
  });

  test("draws nothing while the scheduler holds no status of the block", () => {
    const el = drawn(stubbed({}).core);

    expect(el.innerHTML).toBe("");
  });
});
