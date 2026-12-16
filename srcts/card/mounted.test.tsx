// Core's Mounted component, the element in which core mounts a module.
// Core mounts the module as React commits the element, and unmounts it once
// React has finished the work in which the component went.

import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import type { Root } from "react-dom/client";
import { describe, expect, test } from "vitest";
import { step } from "@blockr/ui/stubs";
import { Mounted } from "./mounted.tsx";

// A module that draws a field in a React root of its own as core mounts it.
// It keeps each element that it is mounted in, and how many times its cleanup
// ran.
function module() {
  const mounts: HTMLElement[] = [];
  let cleanups = 0;
  const mount = (el: HTMLElement): (() => void) => {
    mounts.push(el);
    const root = createRoot(el);
    root.render(<input aria-label="Name" />);
    return () => {
      cleanups++;
      root.unmount();
    };
  };
  return { mount, mounts, cleanups: () => cleanups };
}

// A React root in an element of its own on the page.
function page(): Root {
  const el = document.createElement("div");
  document.body.append(el);
  return createRoot(el);
}

describe("Mounted", () => {
  test("mounts the module as React commits the element, so that a component that React draws within flushSync() has mounted it once flushSync() returns", async () => {
    const m = module();
    const root = page();
    await step(() => {
      flushSync(() => {
        root.render(<Mounted mount={m.mount} />);
      });
      expect(m.mounts).toHaveLength(1);
    });
  });

  test("unmounts the module once React has finished the work in which the component went, so that the module's own root removes what it drew", async () => {
    const m = module();
    const root = page();
    await step(() => {
      root.render(<Mounted mount={m.mount} />);
    });
    expect(m.mounts[0]?.querySelector("input")).not.toBeNull();
    await step(() => {
      flushSync(() => {
        root.render(null);
      });
      expect(m.cleanups()).toBe(0);
    });
    expect(m.cleanups()).toBe(1);
    expect(m.mounts[0]?.childNodes).toHaveLength(0);
  });
});
