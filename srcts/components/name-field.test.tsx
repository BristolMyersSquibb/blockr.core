// The field that renames in place, drawn with React as a frontend or a plugin
// draws it, with the functions that it calls recorded.

import { afterEach, describe, expect, test } from "vitest";
import { draw, fieldError, find, press, step, type } from "@blockr/ui/stubs";
import { NameField } from "./index.ts";
import type { NameFieldProps } from "./index.ts";

let unmounts: (() => void)[] = [];

afterEach(() => {
  for (const unmount of unmounts) unmount();
  unmounts = [];
});

// The field over the name "Board", with what it submitted and how each edit
// ended.
function field(props: Partial<NameFieldProps> = {}): { el: HTMLElement; input: HTMLInputElement; submitted: string[]; done: boolean[] } {
  const submitted: string[] = [];
  const done: boolean[] = [];
  const { el, unmount } = draw(
    <NameField
      label="Board name"
      name="Board"
      onSubmit={(name) => {
        submitted.push(name);
      }}
      onDone={(keyboard) => {
        done.push(keyboard);
      }}
      {...props}
    />,
  );
  unmounts.push(unmount);
  return { el, input: find(el, "input", HTMLInputElement), submitted, done };
}

// Presses the key on the input as a browser fires it, and gives whether a
// handler cancelled its default.
async function cancelled(input: HTMLInputElement, key: string): Promise<boolean> {
  const event = new KeyboardEvent("keydown", { key, bubbles: true, cancelable: true });
  await step(() => {
    input.dispatchEvent(event);
  });
  return event.defaultPrevented;
}

describe("NameField", () => {
  test("takes the focus as it shows, with the name selected, named by its label", () => {
    const { input } = field();

    expect(document.activeElement).toBe(input);
    expect(input.value).toBe("Board");
    expect([input.selectionStart, input.selectionEnd]).toEqual([0, 5]);
    expect(input.getAttribute("aria-label")).toBe("Board name");
  });

  test("submits the name, trimmed, on Enter, and says that the keyboard ended the edit", async () => {
    const { input, submitted, done } = field();

    await step(() => {
      type(input, "  Renamed  ");
    });
    await step(() => {
      press(input, "Enter");
    });

    expect(submitted).toEqual(["Renamed"]);
    expect(done).toEqual([true]);
  });

  test("submits nothing where the name is the one that it showed", async () => {
    const { input, submitted, done } = field();

    await step(() => {
      press(input, "Enter");
    });

    expect(submitted).toEqual([]);
    expect(done).toEqual([true]);
  });

  test("gives up the edit on Escape", async () => {
    const { input, submitted, done } = field();

    await step(() => {
      type(input, "Other");
    });
    await step(() => {
      press(input, "Escape");
    });

    expect(submitted).toEqual([]);
    expect(done).toEqual([true]);
  });

  test("submits as it loses the focus, and says that the keyboard did not end the edit", async () => {
    const { input, submitted, done } = field();

    await step(() => {
      type(input, "Other");
    });
    await step(() => {
      input.blur();
    });

    expect(submitted).toEqual(["Other"]);
    expect(done).toEqual([false]);
  });

  test("refuses an empty name on Enter, and says why until the user types a name", async () => {
    const { el, input, submitted, done } = field();

    await step(() => {
      type(input, "   ");
    });
    await step(() => {
      press(input, "Enter");
    });

    expect(done).toEqual([]);
    expect(fieldError(el)).toBe("A name cannot be empty.");
    expect(input.getAttribute("aria-invalid")).toBe("true");

    await step(() => {
      type(input, "Named");
    });
    expect(fieldError(el)).toBeNull();

    await step(() => {
      press(input, "Enter");
    });
    expect(submitted).toEqual(["Named"]);
    expect(done).toEqual([true]);
  });

  test("gives up an empty name as it loses the focus", async () => {
    const { input, submitted, done } = field();

    await step(() => {
      type(input, "");
    });
    await step(() => {
      input.blur();
    });

    expect(submitted).toEqual([]);
    expect(done).toEqual([false]);
  });

  test("ends no edit on an Enter or an Escape that ends the composition of an input method", async () => {
    const { input, submitted, done } = field();

    await step(() => {
      type(input, "Other");
    });
    await step(() => {
      press(input, "Enter", { isComposing: true });
      press(input, "Escape", { isComposing: true });
    });

    expect(submitted).toEqual([]);
    expect(done).toEqual([]);
  });

  test("keeps Enter and Escape from the elements around it, which hear other keys, and cancels their defaults", async () => {
    const heard: string[] = [];
    const listen = (event: KeyboardEvent): void => {
      heard.push(event.key);
    };
    document.body.addEventListener("keydown", listen);
    try {
      const { input } = field();
      await step(() => {
        press(input, "a");
      });
      expect(await cancelled(input, "Escape")).toBe(true);

      const again = field();
      expect(await cancelled(again.input, "Enter")).toBe(true);
    } finally {
      document.body.removeEventListener("keydown", listen);
    }

    expect(heard).toEqual(["a"]);
  });

  test("ends the edit once, though the field loses the focus after Enter", async () => {
    const { input, submitted, done } = field();

    await step(() => {
      type(input, "Other");
    });
    await step(() => {
      press(input, "Enter");
    });
    await step(() => {
      input.blur();
    });

    expect(submitted).toEqual(["Other"]);
    expect(done).toEqual([true]);
  });

  test("takes the classes given in place of its own, and keeps the look of blockr.ui's text field", () => {
    const own = field().input.closest(".bc\\:min-w-40");
    expect(own).not.toBeNull();

    const given = field({ className: "views-field" });
    const wrapper = given.input.closest(".views-field");
    expect(wrapper).not.toBeNull();
    expect(wrapper?.classList.contains("bc:min-w-40")).toBe(false);
    expect(wrapper?.classList.length).toBeGreaterThan(1);
  });
});
