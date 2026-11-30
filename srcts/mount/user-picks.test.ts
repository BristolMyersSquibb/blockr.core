// The user's picks of the board options that keep their value with the user,
// in the browser's local storage, or for the page where the browser keeps
// none.

import { afterEach, describe, expect, test, vi } from "vitest";
import { logged } from "../testing/logged.ts";
import { createUserPicks, memoryStorage, pageLocalStorage, pickKey } from "./index.ts";
import type { LocalStorage } from "./index.ts";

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
  test("keep each pick as JSON, its value with the version of its shape, under the package and the id of the board option, under blockr's prefix, and forget it again", () => {
    const storage = memoryStorage();
    const picks = createUserPicks(storage);
    expect(picks.get("blockr.core", "dark_mode")).toBeUndefined();

    picks.set("blockr.core", "dark_mode", { value: "dark", version: 1 });
    expect(storage.getItem("blockr/board_option/blockr.core/dark_mode")).toBe('{"value":"dark","version":1}');
    expect(pickKey("blockr.core", "dark_mode")).toBe("blockr/board_option/blockr.core/dark_mode");
    // A later page reads it from the browser.
    expect(createUserPicks(storage).get("blockr.core", "dark_mode")).toEqual({ value: "dark", version: 1 });

    picks.remove("blockr.core", "dark_mode");
    expect(storage.getItem(pickKey("blockr.core", "dark_mode"))).toBeNull();
    expect(picks.get("blockr.core", "dark_mode")).toBeUndefined();
  });

  test("keep apart the picks of two board options of one id that two packages list, as two apps on one origin may have", () => {
    const storage = memoryStorage();
    const picks = createUserPicks(storage);
    picks.set("blockr.dock", "compact", { value: true, version: 1 });
    picks.set("blockr.other", "compact", { value: false, version: 2 });

    expect(createUserPicks(storage).get("blockr.dock", "compact")).toEqual({ value: true, version: 1 });
    expect(createUserPicks(storage).get("blockr.other", "compact")).toEqual({ value: false, version: 2 });

    picks.remove("blockr.other", "compact");
    expect(createUserPicks(storage).get("blockr.dock", "compact")).toEqual({ value: true, version: 1 });
  });

  test("read as none what is no JSON, or no value with a version of its shape", () => {
    const key = pickKey("blockr.core", "dark_mode");
    const read = (text: string) => createUserPicks(memoryStorage({ [key]: text })).get("blockr.core", "dark_mode");
    for (const text of ["dark", '"dark"', "null", '{"value":"dark"}', '{"version":1}', '{"value":"dark","version":0}', '{"value":"dark","version":1.5}']) {
      expect(read(text)).toBeUndefined();
    }
    expect(read('{"value":null,"version":2}')).toEqual({ value: null, version: 2 });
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
        full.set("blockr.core", "dark_mode", { value: "dark", version: 1 });
      }),
    ).toEqual([
      'The browser did not keep the pick of the board option "dark_mode", which holds for this page alone: The quota has been exceeded.',
    ]);
    expect(full.get("blockr.core", "dark_mode")).toEqual({ value: "dark", version: 1 });

    const none = createUserPicks(undefined);
    expect(
      warnings(() => {
        none.set("blockr.core", "dark_mode", { value: "light", version: 1 });
      }),
    ).toEqual([
      'The browser did not keep the pick of the board option "dark_mode", which holds for this page alone: The browser gives no local storage.',
    ]);
    expect(none.get("blockr.core", "dark_mode")).toEqual({ value: "light", version: 1 });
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
    expect(picks.get("blockr.core", "dark_mode")).toBeUndefined();
    expect(() => {
      picks.remove("blockr.core", "dark_mode");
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
