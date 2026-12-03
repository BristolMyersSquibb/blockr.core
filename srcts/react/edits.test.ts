// How a UI runs an edit of the user through runCommand(): a command alone or a
// batch, as one step that undo takes back, which resolves whether it ran,
// while core tells the user why where the store or the command registry
// refused it.
// The fixture's board holds the blocks a, Iris, and b, Head, among others.

import { act } from "react";
import { afterEach, describe, expect, test } from "vitest";
import { stubCore } from "../stubs/index.ts";
import { held, notificationCode } from "../testing/notifications.ts";
import type { CoreApi } from "../types/core-api.ts";
import { interned } from "../internal/index.ts";
import { runCommand } from "./index.ts";

// Core's command that removes a block, by its package and its id.
const removeBlock = interned("blockr.core", "remove_block");

const stops: (() => void)[] = [];

afterEach(() => {
  for (const stop of stops.splice(0)) stop();
});

async function stubbed(): Promise<CoreApi> {
  const s = await act(() => stubCore());
  stops.push(s.stop);
  return s.core;
}

// The codes of the notifications that hold.
function codes(core: CoreApi): string[] {
  return held(core).map((notification) => notificationCode(notification));
}

describe("runCommand()", () => {
  test("runs a command as a step of the user, which undo takes back, and resolves that it ran", async () => {
    const core = await stubbed();

    expect(await runCommand(core, removeBlock, { id: "b" })).toBe(true);
    expect(Object.keys(core.store.board().blocks)).not.toContain("b");
    expect(codes(core)).toEqual([]);

    core.store.undo("user");
    expect(Object.keys(core.store.board().blocks)).toContain("b");
  });

  test("runs the commands of a batch in order, as one step of the user, and resolves that they ran", async () => {
    const core = await stubbed();

    const batch = [
      { id: removeBlock, args: { id: "a" } },
      { id: removeBlock, args: { id: "b" } },
    ];
    expect(await runCommand(core, batch)).toBe(true);
    expect(Object.keys(core.store.board().blocks)).not.toContain("a");
    expect(Object.keys(core.store.board().blocks)).not.toContain("b");

    core.store.undo("user");
    expect(Object.keys(core.store.board().blocks)).toEqual(expect.arrayContaining(["a", "b"]));
  });

  test("resolves that a command did not run where the board refused it, which core tells the user", async () => {
    const core = await stubbed();
    const before = core.store.board();

    expect(await runCommand(core, removeBlock, { id: "nowhere" })).toBe(false);
    expect(core.store.board()).toBe(before);
    expect(codes(core)).toEqual(["board_edit_failed"]);
  });

  test("resolves that a batch did not run where one of its commands refused, and applies none of them", async () => {
    const core = await stubbed();
    const before = core.store.board();

    const batch = [
      { id: removeBlock, args: { id: "a" } },
      { id: removeBlock, args: { id: "nowhere" } },
    ];
    expect(await runCommand(core, batch)).toBe(false);
    expect(core.store.board()).toBe(before);
    expect(codes(core)).toEqual(["board_edit_failed"]);
  });
});
