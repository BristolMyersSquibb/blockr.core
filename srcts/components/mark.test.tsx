// The mark of a block class, drawn with React for classes of a block registry
// that the test gives, as core.blockRegistry() would give it.

import { afterEach, describe, expect, test } from "vitest";
import { draw, tipOnFocus } from "@blockr/ui/stubs";
import type { RegistryId } from "../types/board.ts";
import type { BlockRegistry } from "../types/core-api.ts";
import type { RegistryEntry } from "../types/registry.ts";
import { interned } from "../util/index.ts";
import { BlockMark } from "./index.ts";
import type { BlockMarkProps } from "./index.ts";
import { categoryVariable } from "./mark.tsx";

const ICON = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 16 16"><path d="M0 0h16v16H0z"/></svg>';

const HEAD: RegistryId = interned("blockr.core", "head_block");
const SCRIPTED: RegistryId = interned(null, "my_block");
const MISSING: RegistryId = interned("mypkg", "gone_block");

// An entry of the block registry, of which the mark reads the name, the
// category and the icon.
function entry(id: RegistryId, name: string, category: string): RegistryEntry {
  return {
    package: id.package,
    id: id.id,
    name,
    description: "",
    keywords: [],
    category,
    icon: ICON,
    inputs: [],
    module: "",
    version: 1,
    schema: {},
    block_name: name,
    state: {},
    requests: {},
  };
}

const registry: BlockRegistry = new Map([
  [HEAD, entry(HEAD, "head/tail block", "transform")],
  [SCRIPTED, entry(SCRIPTED, "my block", "clinical data")],
]);

const core = { blockRegistry: () => registry };

const unmounts: (() => void)[] = [];

afterEach(() => {
  for (const unmount of unmounts.splice(0)) unmount();
});

function drawn(props: Omit<BlockMarkProps, "core">): HTMLElement {
  const { el, unmount } = draw(<BlockMark core={core} {...props} />);
  unmounts.push(unmount);
  const mark = el.querySelector<HTMLElement>("[data-category]");
  if (mark === null) throw new Error("No mark");
  return mark;
}

describe("BlockMark", () => {
  test("draws the class's icon in the colour of its category, on a tint of that colour", () => {
    const mark = drawn({ registryId: HEAD, size: 24 });

    expect(mark.dataset.category).toBe("transform");
    expect(mark.style.color).toBe("var(--bc-color-category-transform, var(--bc-color-category-uncategorized))");
    expect(mark.querySelector("svg > path")).not.toBeNull();
    expect(mark.className).toContain("bc:bg-current/18");
    // The icon takes 1em, which the mark's size of text sizes.
    expect(mark.className).toContain("bc:*:size-[1em]");
  });

  test("comes in the four sizes of the design system, the icon half the side plus 2px and the corners a quarter of it", () => {
    const sizes = {
      16: ["bc:size-[16px]", "bc:rounded-[4px]", "bc:text-[10px]"],
      20: ["bc:size-[20px]", "bc:rounded-[5px]", "bc:text-[12px]"],
      24: ["bc:size-[24px]", "bc:rounded-[6px]", "bc:text-[14px]"],
      32: ["bc:size-[32px]", "bc:rounded-[8px]", "bc:text-[18px]"],
    } as const;
    for (const [size, classes] of Object.entries(sizes)) {
      const mark = drawn({ registryId: HEAD, size: Number(size) as BlockMarkProps["size"] });
      expect(mark.dataset.size).toBe(size);
      expect(mark.className.split(" ")).toEqual(expect.arrayContaining([...classes]));
    }
  });

  test("draws a class that the registry lacks in the colour of uncategorized, with no icon", () => {
    const mark = drawn({ registryId: MISSING, size: 32 });

    expect(mark.dataset.category).toBe("uncategorized");
    expect(mark.style.color).toBe("var(--bc-color-category-uncategorized, var(--bc-color-category-uncategorized))");
    expect(mark.innerHTML).toBe("");
  });

  test("is hidden from a screen reader and takes no focus, unless it names the class in a tooltip", () => {
    const mark = drawn({ registryId: HEAD, size: 32 });

    expect(mark.getAttribute("aria-hidden")).toBe("true");
    expect(mark.getAttribute("role")).toBeNull();
    expect(mark.tabIndex).toBe(-1);
  });

  test("names the class in a tooltip, with its package as a badge, and to a screen reader, as the focus reaches it", async () => {
    const mark = drawn({ registryId: HEAD, size: 32, tooltip: true });

    expect(mark.getAttribute("aria-hidden")).toBeNull();
    expect(mark.getAttribute("role")).toBe("img");
    expect(mark.getAttribute("aria-label")).toBe("head/tail block, blockr.core");
    expect(mark.tabIndex).toBe(0);
    expect(await tipOnFocus(mark)).toBe("head/tail block blockr.core");
    expect(document.querySelector('[role="tooltip"] span')?.textContent).toBe("blockr.core");
  });

  test("names a class of an app script by its name alone, and a class that the registry lacks by its id", async () => {
    const scripted = drawn({ registryId: SCRIPTED, size: 32, tooltip: true });
    expect(scripted.getAttribute("aria-label")).toBe("my block");
    expect(await tipOnFocus(scripted)).toBe("my block");

    const missing = drawn({ registryId: MISSING, size: 32, tooltip: true });
    expect(missing.getAttribute("aria-label")).toBe("gone_block, mypkg");
  });

  test("takes the plugin's classes, which place it", () => {
    const mark = drawn({ registryId: HEAD, size: 20, className: "bc:ml-2" });

    expect(mark.className).toContain("bc:ml-2");
  });
});

describe("categoryVariable", () => {
  test("names the variable of a category, escaping each character but an ASCII letter, a digit, - and _ by its code point, as R does", () => {
    expect(categoryVariable("input")).toBe("--bc-color-category-input");
    expect(categoryVariable("data_IO-2")).toBe("--bc-color-category-data_IO-2");
    expect(categoryVariable("a b")).toBe("--bc-color-category-a\\20 b");
    expect(categoryVariable("Données/éco")).toBe("--bc-color-category-Donn\\e9 es\\2f \\e9 co");
  });
});
