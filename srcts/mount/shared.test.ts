// How every mount of core waits for the frontend's work to be done, through
// deferMount(): it starts once the work in which the frontend called the mount
// is done, and ends once the work in which the frontend called the cleanup is
// done.

import { describe, expect, test } from "vitest";
import { pick, seeded } from "../testing/random.ts";
import { turn } from "../testing/turn.ts";
import { deferMount } from "./shared.ts";

// A mount that writes its name into the element as it starts, and empties the
// element as it ends, as core's mounts do. It counts how often it started and
// how often it ended.
function named(el: HTMLElement, name: string) {
  let starts = 0;
  let ends = 0;
  return {
    name,
    start: (): (() => void) => {
      starts++;
      el.textContent = name;
      return () => {
        ends++;
        el.replaceChildren();
      };
    },
    starts: () => starts,
    ends: () => ends,
  };
}

describe("deferMount()", () => {
  test("starts a mount once the work in which the frontend called it is done, and ends it once the work in which the frontend called the cleanup is done, once however often the frontend calls the cleanup", async () => {
    const el = document.createElement("div");
    const a = named(el, "a");

    const cleanup = deferMount(a.start);
    expect(a.starts()).toBe(0);
    await turn();
    expect([a.starts(), el.textContent]).toEqual([1, "a"]);

    cleanup();
    cleanup();
    expect([a.ends(), el.textContent]).toEqual([0, "a"]);
    await turn();
    expect([a.ends(), el.textContent]).toEqual([1, ""]);
  });

  test("starts no mount whose cleanup the frontend called within the work in which it mounted", async () => {
    const el = document.createElement("div");
    const a = named(el, "a");

    deferMount(a.start)();
    await turn();

    expect([a.starts(), a.ends(), el.textContent]).toEqual([0, 0, ""]);
  });

  test("ends a mount before it starts the next in the same element, where the frontend calls the cleanup and mounts again within one work", async () => {
    const el = document.createElement("div");
    const a = named(el, "a");
    const b = named(el, "b");
    const cleanup = deferMount(a.start);
    await turn();

    cleanup();
    deferMount(b.start);
    await turn();

    expect([a.ends(), b.starts(), el.textContent]).toEqual([1, 1, "b"]);
  });

  test("leaves each element with the mount that the frontend has not ended in it, and starts and ends each mount at most once, through mounts, cleanups and turns in random orders", async () => {
    for (let seed = 1; seed <= 100; seed++) {
      const draw = seeded(seed);
      const elements: [HTMLElement, ...HTMLElement[]] = [document.createElement("div"), document.createElement("div"), document.createElement("div")];
      // Each mount that the frontend called: its element, the mount, its
      // cleanup, and whether the frontend has called the cleanup.
      const mounts: { readonly at: HTMLElement; readonly mount: ReturnType<typeof named>; readonly cleanup: () => void; ended: boolean }[] = [];
      const steps: string[] = [];
      const check = (): void => {
        const where = `seed ${String(seed)}: ${steps.join(", ")}`;
        expect(
          elements.map((at) => at.textContent),
          where,
        ).toEqual(elements.map((at) => mounts.find((each) => each.at === at && !each.ended)?.mount.name ?? ""));
        for (const { mount, ended } of mounts) {
          const which = `${where}, mount ${mount.name}`;
          if (ended) {
            // A mount that the frontend ended before it started never starts.
            expect(mount.ends(), which).toBe(mount.starts());
            expect(mount.starts(), which).toBeLessThanOrEqual(1);
          } else {
            expect([mount.starts(), mount.ends()], which).toEqual([1, 0]);
          }
        }
      };

      for (let i = 0; i < 30; i++) {
        const op = pick(draw, ["mount", "mount", "cleanup", "turn"] as const);
        if (op === "turn") {
          await turn();
          steps.push("turn");
          check();
          continue;
        }
        if (op === "mount") {
          // A frontend mounts in an element that holds no mount that it has
          // not ended, as a React effect does once the cleanup of the effect
          // before has run.
          const [one, ...more] = elements.filter((at) => mounts.every((each) => each.at !== at || each.ended));
          if (one === undefined) continue;
          const at = pick(draw, [one, ...more]);
          const mount = named(at, String(mounts.length));
          mounts.push({ at, mount, cleanup: deferMount(mount.start), ended: false });
          steps.push(`mount ${mount.name} in element ${String(elements.indexOf(at))}`);
        } else {
          const [one, ...more] = mounts.filter((each) => !each.ended);
          if (one === undefined) continue;
          const which = pick(draw, [one, ...more]);
          which.ended = true;
          which.cleanup();
          steps.push(`cleanup of mount ${which.mount.name}`);
        }
      }

      await turn();
      steps.push("turn");
      check();
    }
  });
});
