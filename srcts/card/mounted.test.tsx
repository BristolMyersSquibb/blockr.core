// Core's Mounted component, the element in which core mounts a module.
// The component calls the mount as React commits the element, and the cleanup
// as the component goes. Core mounts and unmounts the module once React has
// finished the work in which the component called them.

import { act } from "react";
import type { ReactElement } from "react";
import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import type { Root } from "react-dom/client";
import { describe, expect, onTestFinished, test, vi } from "vitest";
import { step } from "@blockr/ui/stubs";
import { reactModule } from "../react/index.ts";
import { stubCore } from "../stubs/index.ts";
import "../testing/react.ts";
import { Mounted } from "./mounted.tsx";

const HEAD = "blockr.core/head-block.js?v=9a41f2c7";

// The UI of the head block's class, drawn with React in a root of its own.
function Field(): ReactElement {
  return <input aria-label="Name" />;
}

// A React root in an element of its own on the page.
function page(): Root {
  const el = document.createElement("div");
  document.body.append(el);
  return createRoot(el);
}

describe("Mounted", () => {
  test("calls the mount as React commits the element, and the cleanup at once as the component goes", async () => {
    const calls: string[] = [];
    const mount = (): (() => void) => {
      calls.push("mount");
      return () => {
        calls.push("cleanup");
      };
    };
    const root = page();
    await step(() => {
      flushSync(() => {
        root.render(<Mounted mount={mount} />);
      });
      expect(calls).toEqual(["mount"]);
      flushSync(() => {
        root.render(null);
      });
      expect(calls).toEqual(["mount", "cleanup"]);
    });
  });

  test("lets core unmount a module drawn with React once React has finished the work in which the component went, so that the module's root removes what it drew, and React logs no error", async () => {
    const error = vi.spyOn(console, "error");
    onTestFinished(() => {
      error.mockRestore();
    });
    const { core, settled, stop } = await stubCore({ modules: { [HEAD]: { api: 1, default: reactModule(Field) } } });
    onTestFinished(stop);
    const els: HTMLElement[] = [];
    const mount = (el: HTMLElement): (() => void) => {
      els.push(el);
      return core.mountBlock(el, "b");
    };
    const root = page();
    await step(() => {
      root.render(<Mounted mount={mount} />);
    });
    await act(() => settled());
    expect(els[0]?.querySelector("input")).not.toBeNull();

    await step(() => {
      root.render(null);
    });
    await act(() => settled());

    expect(els[0]?.childNodes).toHaveLength(0);
    expect(error).not.toHaveBeenCalled();
  });
});
