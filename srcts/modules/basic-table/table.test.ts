// What the plain table renderer computes: which parameters it asks for and
// what it asks for again.
// The pager computes where a page sits and what it says, and the tests in
// ../../ui/ui.test.tsx cover both.

import { describe, expect, test } from "vitest";
import type { TableOutput } from "../../types/outputs.ts";
import { cellText, nextSort, paramsFor, retry, sortedColumn } from "./table.ts";

describe("what it asks for", () => {
  test("asks for a page, sorted as given, keeping the rows of a page that the parameters give", () => {
    expect(paramsFor(3, undefined, {})).toEqual({ page: 3 });
    expect(paramsFor(1, { column: "x" }, { page: 4 })).toEqual({ sort: { column: "x" } });
    expect(paramsFor(2, { column: "x", desc: true }, { page_size: 2 })).toEqual({
      page: 2,
      page_size: 2,
      sort: { column: "x", desc: true },
    });
  });

  test("sorts by a column from the smallest value, then from the largest, then not at all", () => {
    expect(nextSort(undefined, "x")).toEqual({ column: "x" });
    expect(nextSort({ column: "x" }, "x")).toEqual({ column: "x", desc: true });
    expect(nextSort({ column: "x", desc: true }, "x")).toBeUndefined();
    expect(nextSort({ column: "y", desc: true }, "x")).toEqual({ column: "x" });
  });

  test("marks the first column of the name that the table is sorted by, as R sorts by it", () => {
    const repeated: TableOutput = {
      renderer: { package: "blockr.core", id: "table_output", module: "blockr.core/js/basic-table.js" },
      columns: [{ name: "a", class: "integer" }, { name: "b", class: "character" }, { name: "b", class: "integer" }],
      rows: [],
      total: 0,
      page: 1,
      page_size: 1,
    };
    expect(sortedColumn(repeated, { column: "b" })).toBe(1);
    expect(sortedColumn(repeated, { column: "c" })).toBe(-1);
    expect(sortedColumn(repeated, undefined)).toBe(-1);
  });

  test("asks again once an ask failed, for the first page with its sort and then unsorted, each once", () => {
    const sorted = { page: 4, sort: { column: "x", desc: true } };
    expect(retry(sorted, 0)).toEqual({ tried: 1, sort: { column: "x", desc: true } });
    expect(retry(sorted, 1)).toEqual({ tried: 2, sort: undefined });
    expect(retry(sorted, 2)).toBeUndefined();
    expect(retry({ page: 2 }, 0)).toEqual({ tried: 1, sort: undefined });
    expect(retry({ page: 2 }, 1)).toBeUndefined();
    expect(retry({ sort: { column: "x" } }, 0)).toEqual({ tried: 2, sort: undefined });
    expect(retry({}, 0)).toBeUndefined();
  });
});

test("shows a cell as R prints it, and a missing value as none", () => {
  expect([1.5, "a", true, false, null].map(cellText)).toEqual(["1.5", "a", "TRUE", "FALSE", null]);
});
