// What a table needs to stay usable as its rows grow: the pager under it,
// which shows a page of rows at a time and moves between the pages, and, for
// a table of the board's blocks, links or stacks, a search that narrows its
// rows.
// The table renderer draws the pager too, under each table output, with the
// page that R made.

import { useState } from "react";
import type { ReactElement } from "react";
import { Button, SearchField, useFilter } from "@blockr/ui";

// How many rows a table of the board's objects shows on a page.
export const PAGE_SIZE = 10;

// Where a page sits in its table.
export interface Page {
  // The page, counted from 1.
  readonly page: number;
  // The number of the page's first row, counted from 1.
  readonly first: number;
  // How many rows the page holds.
  readonly rows: number;
  // How many rows the table holds, or null if that is unknown.
  readonly total: number | null;
  // The last page, or null if the total is unknown.
  readonly last: number | null;
  // Whether a page follows.
  readonly more: boolean;
}

// Where a page sits, by its number, the most rows that a page holds, the rows
// that the page holds and the rows that the table holds, if known.
// If the total is unknown, a page with fewer rows than a page holds is the
// last.
export function pageOf(page: number, size: number, rows: number, total: number | null): Page {
  const last = total === null ? null : Math.max(1, Math.ceil(total / size));
  return {
    page,
    first: (page - 1) * size + 1,
    rows,
    total,
    last,
    more: last === null ? rows > 0 && rows >= size : page < last,
  };
}

export interface TableView<T> {
  // The rows of the page shown.
  readonly rows: readonly T[];
  readonly query: string;
  readonly setQuery: (query: string) => void;
  // How many rows the search finds.
  readonly found: number;
  // Where the page shown sits among the rows that the search finds.
  readonly page: Page;
  // Shows a page, counted from 1.
  readonly setPage: (page: number) => void;
}

// The page of the rows that the search finds: those one of whose texts holds
// what the user typed, as one text, by `contains()` of React Aria's
// `useFilter()`, which ignores case and accents.
// A new search shows the first page again.
// A page past the last, as when rows have gone, gives way to the last.
export function useTableView<T>(rows: readonly T[], texts: (row: T) => readonly string[], size = PAGE_SIZE): TableView<T> {
  const { contains } = useFilter({ sensitivity: "base" });
  const [query, setQueryState] = useState("");
  const [page, setPage] = useState(1);
  const needle = query.trim();
  const matching = needle === "" ? rows : rows.filter((row) => texts(row).some((text) => contains(text, needle)));
  const shown = Math.min(page, Math.max(1, Math.ceil(matching.length / size)));
  const first = (shown - 1) * size;
  const onPage = matching.slice(first, first + size);
  return {
    rows: onPage,
    query,
    setQuery: (next) => {
      setQueryState(next);
      setPage(1);
    },
    found: matching.length,
    page: pageOf(shown, size, onPage.length, matching.length),
    setPage,
  };
}

// The search over a table's rows, blockr.ui's SearchField, in a search
// landmark.
// Its button clears the search, and so does Escape, which goes on to the
// elements around the field where the search is empty already.
export function TableSearch({ label, view }: { label: string; view: TableView<unknown> }): ReactElement {
  return (
    <search>
      <SearchField label={label} spellCheck="false" autoComplete="off" value={view.query} onChange={view.setQuery} />
    </search>
  );
}

// The pager under a table, in a navigation landmark of the name given:
// - It says which rows the page holds of how many, as "Rows 11–20 of 1,234".
//   If the total is unknown, as for a lazy table, it says only which rows the
//   page holds, as "Rows 11–20".
//   If the total is known and one page holds every row, it says how many rows
//   there are, as "7 rows".
//   That text is a polite live region, so that a screen reader reads it out
//   once the user has moved to another page.
// - If the table has more than one page, it draws the buttons to the page
//   before and the page after, with the page's number between them, and the
//   number of pages if the total is known, as "Page 2 of 124".
// A few pixels above the pager set it off from the table's last row.
export function Pager({ label, page, onPage }: { label: string; page: Page; onPage: (page: number) => void }): ReactElement {
  return (
    <nav aria-label={label} className="bc:flex bc:items-center bc:justify-between bc:gap-2 bc:pt-1 bc:text-xs bc:text-muted-foreground">
      <span aria-live="polite">{rowsText(page)}</span>
      {(page.page > 1 || page.more) && (
        <span className="bc:flex bc:items-center bc:gap-2">
          <Button
            variant="secondary"
            isDisabled={page.page <= 1}
            onPress={() => {
              onPage(page.page - 1);
            }}
          >
            Previous
          </Button>
          <span>{pageText(page)}</span>
          <Button
            variant="secondary"
            isDisabled={!page.more}
            onPress={() => {
              onPage(page.page + 1);
            }}
          >
            Next
          </Button>
        </span>
      )}
    </nav>
  );
}

// What the pager says of the rows on the page, as "Rows 4–6 of 7".
function rowsText(page: Page): string {
  if (page.rows === 0) return "No rows";
  if (page.total !== null && page.last === 1) {
    return `${count(page.total)} ${page.total === 1 ? "row" : "rows"}`;
  }
  const of = page.total === null ? "" : ` of ${count(page.total)}`;
  return `Rows ${count(page.first)}–${count(page.first + page.rows - 1)}${of}`;
}

function pageText(page: Page): string {
  return page.last === null ? `Page ${String(page.page)}` : `Page ${String(page.page)} of ${String(page.last)}`;
}

function count(n: number): string {
  return n.toLocaleString("en-US");
}
