// The user's picks of the board options that keep their value with the user,
// in the browser's local storage, or for the page where the browser keeps
// none.

import { afterEach, describe, expect, test, vi } from "vitest";
import { logged } from "../testing/logged.ts";
import { interned } from "../util/index.ts";
import { createUserPicks, memoryStorage, pageLocalStorage, pickKey } from "./index.ts";
import type { LocalStorage } from "./index.ts";

// Core's board option dark_mode, which keeps its value with the user.
const DARK_MODE = interned("blockr.core", "dark_mode");

afterEach(() => {
  vi.unstubAllGlobals();
});

// The lines at warn that `fn` logs.
function warnings(fn: () => void): readonly string[] {
  const reported = logged();
  try {
    fn();
  } finally {
    reported.restore();
  }
  return reported.lines().filter((line) => line.level === "warn").map((line) => line.message);
}

describe("the user's picks", () => {
  test("keep each pick as JSON under the package and the id of the board option, under blockr's prefix, and forget it again", () => {
    const storage = memoryStorage();
    const picks = createUserPicks(storage);
    expect(picks.get(DARK_MODE)).toBeUndefined();

    picks.set(DARK_MODE, "dark");
    expect(storage.getItem("blockr/board_option/blockr.core/dark_mode")).toBe('"dark"');
    expect(pickKey(DARK_MODE)).toBe("blockr/board_option/blockr.core/dark_mode");
    // A later page reads it from the browser.
    expect(createUserPicks(storage).get(DARK_MODE)).toBe("dark");

    picks.remove(DARK_MODE);
    expect(storage.getItem(pickKey(DARK_MODE))).toBeNull();
    expect(picks.get(DARK_MODE)).toBeUndefined();
  });

  test("keep apart the picks of two board options of one id that two packages list", () => {
    const storage = memoryStorage();
    const picks = createUserPicks(storage);
    const dock = interned("blockr.dock", "compact");
    const other = interned("blockr.other", "compact");
    picks.set(dock, true);
    picks.set(other, false);

    expect(createUserPicks(storage).get(dock)).toBe(true);
    expect(createUserPicks(storage).get(other)).toBe(false);

    picks.remove(other);
    expect(createUserPicks(storage).get(dock)).toBe(true);
  });

  test("read a pick that is no JSON as none", () => {
    const picks = createUserPicks(memoryStorage({ [pickKey(DARK_MODE)]: "dark" }));
    expect(picks.get(DARK_MODE)).toBeUndefined();
  });

  test("keep a pick for the page alone where the browser refuses it, or gives no local storage, and warn of it", () => {
    const refusing: LocalStorage = {
      getItem: () => null,
      setItem: () => {
        throw new DOMException("The quota has been exceeded.", "QuotaExceededError");
      },
      removeItem: () => undefined,
    };
    const full = createUserPicks(refusing);
    expect(
      warnings(() => {
        full.set(DARK_MODE, "dark");
      }),
    ).toEqual([
      'The browser did not keep the pick of the board option "dark_mode of blockr.core", which holds for this page alone: The quota has been exceeded.',
    ]);
    expect(full.get(DARK_MODE)).toBe("dark");

    const none = createUserPicks(undefined);
    expect(
      warnings(() => {
        none.set(DARK_MODE, "light");
      }),
    ).toEqual([
      'The browser did not keep the pick of the board option "dark_mode of blockr.core", which holds for this page alone: The browser gives no local storage.',
    ]);
    expect(none.get(DARK_MODE)).toBe("light");
  });

  test("read none where the browser refuses to read its local storage", () => {
    const blocked: LocalStorage = {
      getItem: () => {
        throw new DOMException("Access is denied.", "SecurityError");
      },
      setItem: () => undefined,
      removeItem: () => {
        throw new DOMException("Access is denied.", "SecurityError");
      },
    };
    const picks = createUserPicks(blocked);
    expect(picks.get(DARK_MODE)).toBeUndefined();
    expect(() => {
      picks.remove(DARK_MODE);
    }).not.toThrow();
  });
});

describe("the page's local storage", () => {
  test("is the browser's, or none where reading it throws, as a browser that blocks storage has it", () => {
    expect(pageLocalStorage()).toBe(globalThis.localStorage);

    vi.stubGlobal("localStorage", undefined);
    Object.defineProperty(globalThis, "localStorage", {
      configurable: true,
      get() {
        throw new DOMException("Access is denied.", "SecurityError");
      },
    });
    expect(pageLocalStorage()).toBeUndefined();
  });
});
