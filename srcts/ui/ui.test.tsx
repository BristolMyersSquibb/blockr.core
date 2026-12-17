// Core's basic frontend, its Edit board plugin and the table renderer draw
// with these pieces: the search and the pages of a table.

import { act } from "react";
import type { ReactElement } from "react";
import { createRoot } from "react-dom/client";
import { describe, expect, test } from "vitest";
import { find, step, texts, type } from "@blockr/ui/stubs";
import { pageOf, Pager, TableSearch, useTableView } from "./index.ts";
import type { Page } from "./index.ts";

// Draws the element in an element on the page, as React does on the page.
function drawn(ui: ReactElement): HTMLElement {
  const el = document.createElement("div");
  document.body.append(el);
  const root = createRoot(el);
  act(() => {
    root.render(ui);
  });
  return el;
}

// A table of rows, each found by its texts, three rows to a page.
function Rows({ rows }: { rows: readonly (readonly string[])[] }): ReactElement {
  const view = useTableView(rows, (row) => row, 3);
  return (
    <div>
      <TableSearch label="Search rows" view={view} />
      <ul aria-label="Rows">
        {view.rows.map((row) => (
          <li key={row.join(" ")}>{row[0]}</li>
        ))}
      </ul>
      <Pager label="Pages of rows" page={view.page} onPage={view.setPage} />
    </div>
  );
}

// What the pager says of the rows.
function said(el: HTMLElement): string | null | undefined {
  return el.querySelector('nav[aria-label="Pages of rows"] [aria-live="polite"]')?.textContent;
}

describe("a table's search and pages", () => {
  const ROWS = ["alpha", "beta", "gamma", "delta", "epsilon", "zeta", "eta"].map((name) => [name]);

  test("show a page of rows at a time, which the pager moves between", async () => {
    const el = drawn(<Rows rows={ROWS} />);
    const shown = (): string[] => texts(el, 'ul[aria-label="Rows"] li');
    const pager = (): HTMLElement => find(el, 'nav[aria-label="Pages of rows"]');
    const button = (text: string): HTMLButtonElement => find(pager(), `button:${text === "Previous" ? "first-of-type" : "last-of-type"}`, HTMLButtonElement);

    expect(shown()).toEqual(["alpha", "beta", "gamma"]);
    expect(said(el)).toBe("Rows 1–3 of 7");
    expect(button("Previous").disabled).toBe(true);
    expect(button("Previous").nextElementSibling?.textContent).toBe("Page 1 of 3");

    await step(() => {
      button("Next").click();
    });
    await step(() => {
      button("Next").click();
    });
    expect(shown()).toEqual(["eta"]);
    expect(said(el)).toBe("Rows 7–7 of 7");
    expect(button("Next").disabled).toBe(true);
  });

  test("narrow the rows by the search, from the first page, and do not draw buttons while one page holds them all", async () => {
    const el = drawn(<Rows rows={ROWS} />);
    await step(() => {
      find(el, 'nav[aria-label="Pages of rows"] button:last-of-type').click();
    });
    await step(() => {
      type(find(el, "search input", HTMLInputElement), "ETA");
    });
    expect(texts(el, 'ul[aria-label="Rows"] li')).toEqual(["beta", "zeta", "eta"]);
    expect(said(el)).toBe("3 rows");
    expect(el.querySelector("nav button")).toBeNull();
  });

  test("find a row if one of its texts holds the search, without regard to case or accents", async () => {
    const rows = [
      ["Head", "b · head/tail block"],
      ["Rows 7", "h7 · head/tail block"],
      ["Café", "c · dataset block"],
    ];
    const el = drawn(<Rows rows={rows} />);
    const found = async (search: string): Promise<string[]> => {
      await step(() => {
        type(find(el, "search input", HTMLInputElement), search);
      });
      return texts(el, 'ul[aria-label="Rows"] li');
    };
    expect(await found("TAIL BLOCK")).toEqual(["Head", "Rows 7"]);
    expect(await found("h7 ·")).toEqual(["Rows 7"]);
    expect(await found("cafe")).toEqual(["Café"]);
    // Spaces around the search do not count.
    expect(await found(" cafe ")).toEqual(["Café"]);
    expect(await found("   ")).toEqual(["Head", "Rows 7", "Café"]);
    // One of a row's texts must hold the whole search, as one text.
    expect(await found("block head")).toEqual([]);
    expect(await found("rows h7")).toEqual([]);
  });

  test("show the last page where the rows of the page shown are gone", async () => {
    const el = document.createElement("div");
    document.body.append(el);
    const root = createRoot(el);
    act(() => {
      root.render(<Rows rows={ROWS} />);
    });
    for (let i = 0; i < 2; i++) {
      await step(() => {
        find(el, 'nav[aria-label="Pages of rows"] button:last-of-type').click();
      });
    }
    await step(() => {
      root.render(<Rows rows={ROWS.slice(0, 4)} />);
    });
    expect(texts(el, 'ul[aria-label="Rows"] li')).toEqual(["delta"]);
  });
});

describe("where a page sits", () => {
  test("follows from the page, the most rows of a page, the rows of the page and the total", () => {
    expect(pageOf(2, 3, 3, 7)).toEqual({ page: 2, first: 4, rows: 3, total: 7, last: 3, more: true });
    expect(pageOf(2, 2, 2, 7)).toEqual({ page: 2, first: 3, rows: 2, total: 7, last: 4, more: true });
    expect(pageOf(3, 3, 1, 7)).toEqual({ page: 3, first: 7, rows: 1, total: 7, last: 3, more: false });
    expect(pageOf(1, 7, 7, 7)).toMatchObject({ rows: 7, last: 1, more: false });
    expect(pageOf(1, 10, 0, 0)).toMatchObject({ rows: 0, last: 1, more: false });
  });

  test("takes a page with fewer rows than a page holds for the last if the total is unknown", () => {
    expect(pageOf(1, 3, 3, null)).toMatchObject({ last: null, more: true });
    expect(pageOf(2, 3, 2, null)).toMatchObject({ first: 4, last: null, more: false });
    expect(pageOf(2, 3, 0, null)).toMatchObject({ rows: 0, more: false });
  });
});

describe("the pager", () => {
  // Draws the pager of a page, and records each page that the pager asks for
  // when the test presses one of its buttons.
  function pager(page: Page): { el: HTMLElement; asked: number[] } {
    const asked: number[] = [];
    const el = drawn(
      <Pager
        label="Pages of rows"
        page={page}
        onPage={(to) => {
          asked.push(to);
        }}
      />,
    );
    return { el, asked };
  }

  test("sits in a navigation landmark of the name given, with its text of the rows in a polite live region", () => {
    const { el } = pager(pageOf(2, 3, 3, 7));
    const nav = find(el, "nav");
    expect(nav.getAttribute("aria-label")).toBe("Pages of rows");
    expect(find(nav, "span").getAttribute("aria-live")).toBe("polite");
  });

  test("says which rows the page holds of how many, or how many rows there are if one page holds them all, and which page it is", () => {
    const of = (page: Page): string | null | undefined => said(pager(page).el);
    expect(of(pageOf(2, 3, 3, 7))).toBe("Rows 4–6 of 7");
    expect(of(pageOf(1, 50, 5, 5))).toBe("5 rows");
    expect(of(pageOf(1, 50, 1, 1))).toBe("1 row");
    expect(of(pageOf(1, 50, 0, 0))).toBe("No rows");
    expect(of(pageOf(1, 3, 3, null))).toBe("Rows 1–3");
    expect(of(pageOf(3, 50, 50, 1532000))).toBe("Rows 101–150 of 1,532,000");
    const page = (p: Page): string | null | undefined => find(pager(p).el, "button").nextElementSibling?.textContent;
    expect(page(pageOf(2, 3, 3, 7))).toBe("Page 2 of 3");
    expect(page(pageOf(2, 3, 3, null))).toBe("Page 2");
  });

  test("asks for the page before and the page after, and does not draw buttons if one page holds every row", async () => {
    const { el, asked } = pager(pageOf(2, 3, 3, 7));
    const [previous, next] = [...el.querySelectorAll("button")];
    await step(() => {
      previous?.click();
    });
    await step(() => {
      next?.click();
    });
    expect(asked).toEqual([1, 3]);
    expect(pager(pageOf(1, 50, 5, 5)).el.querySelector("button")).toBeNull();
    expect(pager(pageOf(1, 50, 0, 0)).el.querySelector("button")).toBeNull();
  });
});
