// The user's picks of the board options that keep their value with the user,
// those whose definition has `scope: "user"`, as Board options that stay with
// the user has it
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.13#board-options-that-stay-with-the-user).
// Core keeps each pick in the browser's local storage, so that it holds for
// every board that the user opens in that browser, and across reloads, while no
// file saves it.
// A pick is JSON that holds the value with the version of the board option's
// shape that the app gave as the user picked it, as
// `{ "value": "dark", "version": 1 }`, as a JSON board records a value beside
// its version, since the apps on one origin may run different versions of the
// board option's package.
// The key names the package that lists the board option and the board
// option's id, under the prefix `blockr/board_option/`, as
// `blockr/board_option/blockr.core/dark_mode`.
// Every app on the page's origin shares its local storage, as the apps on one
// Connect server do, so the prefix keeps the picks apart from what other apps
// store there.
// R stops an app in which two packages list one id, but each app reads the
// packages of its own library, so two apps on one origin may each have a
// package that lists a board option of one id. The package keeps their picks
// apart.
// A package's name holds no `/`, so a key names one package and one id even
// where the id holds a `/`, while a `.` would leave `a.b.c` to name the
// package `a.b` or `a`.
// The line that R writes into the page's head reads the pick of dark_mode
// under the same key, before the page first paints (R/utils-serve.R).
//
// Core keeps the picks once per page. Where the browser gives no local
// storage, or refuses to keep a pick, as a browser that blocks storage does,
// core keeps the pick for the page alone, so that it holds for every board
// that opens on the page, and logs a warning.
// A pick holds whatever value the board option took. The mounts keep it as
// anything but core sets the board option's value, and put it on the board as
// the board opens, in place of the default, where the board takes it, through
// the board option's `migrate` for a pick from an earlier version. They leave
// a pick from a later version alone, and forget one that the board refuses
// (./block.ts).

import { log } from "../log/index.ts";
import { isVersion } from "../store/index.ts";
import type { OptionId } from "../types/board.ts";
import type { Json } from "../types/json.ts";
import { errorMessage, isObject } from "../util/index.ts";

// What core reads and writes of the browser's local storage.
export type LocalStorage = Pick<WindowLocalStorage["localStorage"], "getItem" | "setItem" | "removeItem">;

// The user's pick of a board option: the value, with the version of the board
// option's shape that R's reply to `hello` gave as the user picked it.
export interface UserPick {
  readonly value: Json;
  readonly version: number;
}

// Each function takes the package that lists the board option, as R's reply to
// `hello` names it, and the board option's id.
export interface UserPicks {
  // The user's pick of the board option, or undefined where they picked none.
  get(pkg: string, id: OptionId): UserPick | undefined;
  // Keeps the user's pick of the board option.
  set(pkg: string, id: OptionId, pick: UserPick): void;
  // Forgets the user's pick of the board option.
  remove(pkg: string, id: OptionId): void;
}

// The key under which the browser's local storage keeps the user's pick of the
// board option that the package lists under the id, which R's line in the
// page's head reads too.
export function pickKey(pkg: string, id: OptionId): string {
  return `blockr/board_option/${pkg}/${id}`;
}

// The picks, which the local storage given keeps. Where none is given, as
// where the browser gives none, core keeps each pick for the page alone.
export function createUserPicks(storage: LocalStorage | undefined): UserPicks {
  // The picks that the user made on the page, by key, which hold for the page
  // where the browser did not keep them.
  const made = new Map<string, UserPick>();

  // The pick under the key, where the browser holds JSON there that is a value
  // with its version, and undefined otherwise.
  function stored(key: string): UserPick | undefined {
    let text: string | null;
    try {
      text = storage?.getItem(key) ?? null;
    } catch {
      return undefined;
    }
    if (text === null) return undefined;
    let pick: unknown;
    try {
      pick = JSON.parse(text);
    } catch {
      return undefined;
    }
    if (!isObject(pick) || !Object.hasOwn(pick, "value") || !isVersion(pick.version)) return undefined;
    return { value: pick.value as Json, version: pick.version };
  }

  return {
    get(pkg, id) {
      const key = pickKey(pkg, id);
      return made.has(key) ? made.get(key) : stored(key);
    },
    set(pkg, id, pick) {
      const key = pickKey(pkg, id);
      made.set(key, pick);
      try {
        if (storage === undefined) throw new Error("The browser gives no local storage.");
        storage.setItem(key, JSON.stringify({ value: pick.value, version: pick.version }));
      } catch (error) {
        log.warn(
          `The browser did not keep the pick of the board option "${id}", which holds for this page alone: ${errorMessage(error)}`,
        );
      }
    },
    remove(pkg, id) {
      const key = pickKey(pkg, id);
      made.delete(key);
      try {
        storage?.removeItem(key);
      } catch {
        // Where the browser cannot remove the pick, the mounts refuse it
        // again as the next board opens.
      }
    },
  };
}

// The page's local storage, or undefined where the browser gives none, as
// where reading it throws, which a browser that blocks storage does.
export function pageLocalStorage(): LocalStorage | undefined {
  try {
    return globalThis.localStorage;
  } catch {
    return undefined;
  }
}

// A local storage that holds its items in memory, as the CoreApi for tests
// gives core, so that each starts with no picks.
export function memoryStorage(items: Readonly<Record<string, string>> = {}): LocalStorage {
  const held = new Map(Object.entries(items));
  return {
    getItem: (key) => held.get(key) ?? null,
    setItem: (key, value) => {
      held.set(key, value);
    },
    removeItem: (key) => {
      held.delete(key);
    },
  };
}
