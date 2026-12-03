// Core's board options, n_rows and dark_mode: what each
// defines, the module of each, the default each reads from its blockr option,
// what dark_mode does on the page, and their UI modules, mounted with the stub
// of their host.

import { afterEach, describe, expect, test, vi } from "vitest";
import { labelled, press, step, toggleButton, toggles, type } from "@blockr/ui/stubs";
import type { Option } from "../store/index.ts";
import { createStore } from "../store/index.ts";
import { PAUSE } from "../binding/index.ts";
// The modules of core's board options, which the build bundles on their own.
// eslint-disable-next-line no-restricted-imports
import darkModeModule, * as darkModeExports from "../modules/dark-mode-option/index.ts";
// eslint-disable-next-line no-restricted-imports
import nRowsModule, * as nRowsExports from "../modules/n-rows-option/index.ts";
import { stubOptionHost } from "../stubs/index.ts";
import { mountReact } from "../testing/react.ts";
import type { CoreApi } from "../types/core-api.ts";
import type { Json } from "../types/json.ts";
import { idText, interned } from "../internal/index.ts";
import { coreOptions, darkMode, nRows, optionSchemas, setTheme } from "./index.ts";

// CoreApi with its blockrOption(), with the values that R holds, which records
// what it is asked for.
function blockr(values: Readonly<Record<string, Json>> = {}) {
  const asked: string[] = [];
  const core = {
    blockrOption(name: string): Promise<Json | undefined> {
      asked.push(name);
      return Promise.resolve(Object.hasOwn(values, name) ? values[name] : undefined);
    },
  } as CoreApi;
  return { core, asked };
}

// The value that the board option's default resolves with, as core calls it
// with CoreApi.
function resolveDefault(option: Omit<Option, "id">, core: CoreApi): Promise<Json> {
  const given = option.default;
  return typeof given === "function" ? given(core) : Promise.resolve(given);
}

// The user's system, as preferring a dark theme or not.
function prefers(theme: "light" | "dark"): void {
  vi.stubGlobal("matchMedia", (query: string) => ({
    matches: query === "(prefers-color-scheme: dark)" && theme === "dark",
  }));
}

afterEach(() => {
  vi.unstubAllGlobals();
  vi.useRealTimers();
  document.documentElement.removeAttribute("data-bk-mode");
});

describe("core's board options", () => {
  test("are defined as today's R constructors define them, with the schemas that R writes values by", () => {
    const options = Object.entries(coreOptions);

    expect(options.map(([id, { label, category }]) => ({ id, label, category }))).toEqual([
      { id: "n_rows", label: "Preview rows", category: "Table options" },
      { id: "dark_mode", label: "Light/dark mode", category: "Theme options" },
    ]);
    expect(Object.fromEntries(options.map(([id, { schema }]) => [id, schema]))).toEqual(optionSchemas);
    for (const [, { schema }] of options) expect(schema.description).toEqual(expect.any(String));
  });

  test("are each the default export of a module of its own", () => {
    const modules = [
      [nRowsExports, nRowsModule, nRows],
      [darkModeExports, darkModeModule, darkMode],
    ] as const;

    for (const [exports, def, option] of modules) {
      expect(exports.api).toBe(1);
      expect(def).toBe(option);
      // The module gives no id, which R names, and which core adds as it
      // registers the board option.
      expect("id" in def).toBe(false);
    }
  });

  test("register with the store under the ids that R gives them, blockr.core and their ids within core, which reads no default as they do", () => {
    const { asked } = blockr();
    const store = createStore();

    for (const [id, def] of Object.entries(coreOptions)) store.options.register({ ...def, id: interned("blockr.core", id) });

    expect([...store.options.registered().keys()].map(idText)).toEqual(["n_rows of blockr.core", "dark_mode of blockr.core"]);
    expect(asked).toEqual([]);
  });

  test("take as their defaults the blockr options of their names, else their fallbacks", async () => {
    prefers("light");
    const { core, asked } = blockr();

    expect(await resolveDefault(nRows, core)).toBe(10);
    expect(await resolveDefault(darkMode, core)).toBe("light");
    expect(asked).toEqual(["n_rows", "dark_mode"]);

    const set = blockr({ n_rows: 25, dark_mode: "dark" }).core;
    expect(await resolveDefault(nRows, set)).toBe(25);
    expect(await resolveDefault(darkMode, set)).toBe("dark");
  });

  test("read TRUE and FALSE for dark and light, as today's R constructors do", async () => {
    const { core } = blockr({ dark_mode: true });
    expect(await resolveDefault(darkMode, core)).toBe("dark");
    expect(await resolveDefault(darkMode, blockr({ dark_mode: false }).core)).toBe("light");
  });

  test("read the string that an environment variable sets as the number or the logical that it holds", async () => {
    const { core } = blockr({ n_rows: " 25 ", dark_mode: "TRUE" });
    expect(await resolveDefault(nRows, core)).toBe(25);
    expect(await resolveDefault(darkMode, core)).toBe("dark");
    expect(await resolveDefault(darkMode, blockr({ dark_mode: "F" }).core)).toBe("light");
    expect(await resolveDefault(darkMode, blockr({ dark_mode: "light" }).core)).toBe("light");
  });

  test("take the theme the user's system prefers where no blockr option sets dark_mode, as today's NULL does", async () => {
    prefers("dark");
    expect(await resolveDefault(darkMode, blockr().core)).toBe("dark");
    prefers("light");
    expect(await resolveDefault(darkMode, blockr().core)).toBe("light");
  });

  test("fail where a blockr option holds a value that the schema refuses", async () => {
    prefers("dark");
    const { core } = blockr({ n_rows: 0, dark_mode: "blue" });

    await expect(resolveDefault(nRows, core)).rejects.toThrow(
      "The blockr option n_rows is 0, which the board option n_rows of blockr.core does not take.",
    );
    await expect(resolveDefault(darkMode, core)).rejects.toThrow(
      'The blockr option dark_mode is "blue", which the board option dark_mode of blockr.core does not take.',
    );

    const strings = blockr({ n_rows: "many", dark_mode: "yes" }).core;
    await expect(resolveDefault(nRows, strings)).rejects.toThrow(
      'The blockr option n_rows is "many", which the board option n_rows of blockr.core does not take.',
    );
    await expect(resolveDefault(nRows, blockr({ n_rows: "Inf" }).core)).rejects.toThrow(
      'The blockr option n_rows is "Inf", which the board option n_rows of blockr.core does not take.',
    );
    await expect(resolveDefault(darkMode, strings)).rejects.toThrow(
      'The blockr option dark_mode is "yes", which the board option dark_mode of blockr.core does not take.',
    );
    await expect(resolveDefault(darkMode, blockr({ dark_mode: null }).core)).rejects.toThrow(
      "The blockr option dark_mode is null, which the board option dark_mode of blockr.core does not take.",
    );
  });
});

describe("dark_mode", () => {
  test("switches the page's theme as its value changes, in an attribute of core's own", () => {
    const core = {} as Parameters<NonNullable<Option["onChange"]>>[1];

    const notify = (): (() => void) => () => undefined;

    darkMode.onChange?.("dark", core, notify);
    expect(document.documentElement.getAttribute("data-bk-mode")).toBe("dark");
    darkMode.onChange?.("light", core, notify);
    expect(document.documentElement.getAttribute("data-bk-mode")).toBe("light");

    setTheme("dark");
    setTheme(null);
    expect(document.documentElement.getAttribute("data-bk-mode")).toBe("light");
  });

  test("leaves n_rows without anything to do on the page", () => {
    expect("onChange" in nRows).toBe(false);
  });

  test("keeps its value with the user, while n_rows keeps its value on the board", () => {
    expect(darkMode.scope).toBe("user");
    expect(nRows.scope).toBeUndefined();
  });
});

describe("the UIs of core's board options", () => {
  // Mounts a board option's UI module as core mounts it, with the stub of its
  // host holding the value.
  async function mounted<V extends Json>(id: string, option: Omit<Option, "id">, value: V) {
    const host = stubOptionHost<V>({ option: interned("blockr.core", id), value });
    const { el } = await mountReact({ api: 1, default: option.ui }, host);
    return { el, host };
  }

  test("n_rows is a number field under its label that submits a whole number of rows from one, on Enter rather than as the user pauses", async () => {
    vi.useFakeTimers();
    const { el, host } = await mounted("n_rows", nRows, 50);
    const input = labelled(el, "Preview rows");
    expect([input.getAttribute("aria-roledescription"), input.value]).toEqual(["Number field", "50"]);

    await step(() => {
      type(input, "0");
    });
    expect(input.getAttribute("aria-invalid")).toBe("true");
    await step(() => {
      type(input, "2.5");
    });
    expect(input.getAttribute("aria-invalid")).toBe("true");
    await step(() => {
      type(input, "25");
    });
    await step(() => {
      vi.advanceTimersByTime(PAUSE);
    });
    expect(host.submitted).toEqual([]);
    await step(() => {
      press(input, "Enter");
    });

    expect(host.submitted).toEqual([25]);
  });

  test("dark_mode is a toggle button of light and of dark, which submits the user's choice and keeps one picked", async () => {
    const { el, host } = await mounted("dark_mode", darkMode, "light");
    expect(toggles(el, "Light/dark mode")).toEqual([
      { label: "Light", picked: true },
      { label: "Dark", picked: false },
    ]);

    await step(() => {
      toggleButton(el, "Light/dark mode", "Dark").click();
    });
    await step(() => {
      toggleButton(el, "Light/dark mode", "Dark").click();
    });

    expect(host.submitted).toEqual(["dark"]);
  });
});
