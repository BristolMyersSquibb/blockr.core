// srcts/modules/basic-table/index.tsx
import { useEffect, useRef as useRef3 } from "react";
import { Cell, Column, Row, Table as SdkTable, TableBody, TableHeader } from "@blockr/ui";
import { outputRenderer } from "@blockr/core/react";

// srcts/ui/blocks.tsx
import { ComboBoxItem, Text } from "@blockr/ui";
import { jsx, jsxs } from "react/jsx-runtime";

// srcts/ui/edits.ts
import { useMemo, useState } from "react";

// srcts/ui/search.ts
import { useState as useState2 } from "react";
import { useFilter } from "@blockr/ui";

// srcts/ui/table.tsx
import { useState as useState3 } from "react";
import { Button, SearchField, useFilter as useFilter2 } from "@blockr/ui";
import { jsx as jsx2, jsxs as jsxs2 } from "react/jsx-runtime";
function pageOf(page, size, rows, total) {
  const last = total === null ? null : Math.max(1, Math.ceil(total / size));
  return {
    page,
    first: (page - 1) * size + 1,
    rows,
    total,
    last,
    more: last === null ? rows > 0 && rows >= size : page < last
  };
}
function Pager({ label, page, onPage }) {
  return /* @__PURE__ */ jsxs2("nav", { "aria-label": label, className: "bc:flex bc:items-center bc:justify-between bc:gap-2 bc:pt-1 bc:text-xs bc:text-muted-foreground", children: [
    /* @__PURE__ */ jsx2("span", { "aria-live": "polite", children: rowsText(page) }),
    (page.page > 1 || page.more) && /* @__PURE__ */ jsxs2("span", { className: "bc:flex bc:items-center bc:gap-2", children: [
      /* @__PURE__ */ jsx2(
        Button,
        {
          variant: "secondary",
          isDisabled: page.page <= 1,
          onPress: () => {
            onPage(page.page - 1);
          },
          children: "Previous"
        }
      ),
      /* @__PURE__ */ jsx2("span", { children: pageText(page) }),
      /* @__PURE__ */ jsx2(
        Button,
        {
          variant: "secondary",
          isDisabled: !page.more,
          onPress: () => {
            onPage(page.page + 1);
          },
          children: "Next"
        }
      )
    ] })
  ] });
}
function rowsText(page) {
  if (page.rows === 0) return "No rows";
  if (page.total !== null && page.last === 1) {
    return `${count(page.total)} ${page.total === 1 ? "row" : "rows"}`;
  }
  const of = page.total === null ? "" : ` of ${count(page.total)}`;
  return `Rows ${count(page.first)}\u2013${count(page.first + page.rows - 1)}${of}`;
}
function pageText(page) {
  return page.last === null ? `Page ${String(page.page)}` : `Page ${String(page.page)} of ${String(page.last)}`;
}
function count(n) {
  return n.toLocaleString("en-US");
}

// srcts/ui/ui.tsx
import { useRef as useRef2, useState as useState6 } from "react";
import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import { Button as Button2, Icon as Icon2 } from "@blockr/ui";

// srcts/card/footer.tsx
import { useCallback, useId, useState as useState4 } from "react";
import { Icon } from "@blockr/ui";
import { jsx as jsx3, jsxs as jsxs3 } from "react/jsx-runtime";

// srcts/card/mounted.tsx
import { useLayoutEffect, useRef } from "react";
import { jsx as jsx4 } from "react/jsx-runtime";

// srcts/card/status.ts
import { useState as useState5 } from "react";

// srcts/ui/ui.tsx
import { jsx as jsx5, jsxs as jsxs4 } from "react/jsx-runtime";

// srcts/modules/basic-table/table.ts
var NUMBERS = /* @__PURE__ */ new Set(["numeric", "integer"]);
function isNumber(column) {
  return NUMBERS.has(column.class);
}
function paramsFor(page, sort, params) {
  const asked = {};
  if (page > 1) asked.page = page;
  if (params.page_size !== void 0) asked.page_size = params.page_size;
  if (sort !== void 0) asked.sort = createSort(sort.column, sort.desc === true);
  return asked;
}
function nextSort(sort, column) {
  if (sort?.column !== column) return createSort(column, false);
  return sort.desc === true ? void 0 : createSort(column, true);
}
function sortedColumn(table, sort) {
  return sort === void 0 ? -1 : table.columns.findIndex((column) => column.name === sort.column);
}
function retry(params, tried) {
  if (tried < 1 && (params.page ?? 1) > 1) return { tried: 1, sort: params.sort };
  if (tried < 2 && params.sort !== void 0) return { tried: 2, sort: void 0 };
  return void 0;
}
function cellText(value) {
  if (value === null) return null;
  if (typeof value === "boolean") return value ? "TRUE" : "FALSE";
  return typeof value === "object" ? JSON.stringify(value) : String(value);
}
function createSort(column, desc) {
  return desc ? { column, desc: true } : { column };
}

// srcts/modules/basic-table/index.tsx
import { jsx as jsx6, jsxs as jsxs5 } from "react/jsx-runtime";
var api = 1;
var basic_table_default = outputRenderer(Table);
function Table({ output, params, error, host }) {
  const page = pageOf(output.page, output.page_size, output.rows.length, output.total);
  const sorted = sortedColumn(output, params.sort);
  const ask = (to, sort) => {
    host.setParams(paramsFor(to, sort, params));
  };
  const tried = useRef3(0);
  useEffect(() => {
    if (error === null) {
      tried.current = 0;
      return;
    }
    const again = retry(params, tried.current);
    if (again === void 0) return;
    tried.current = again.tried;
    host.setParams(paramsFor(1, again.sort, params));
  }, [host, error, params]);
  const sortBy = (next) => {
    const j = Number(String(next.column).slice("column ".length));
    const column = output.columns[j];
    if (column !== void 0) ask(1, nextSort(j === sorted ? params.sort : void 0, column.name));
  };
  return /* @__PURE__ */ jsxs5("div", { className: "bc:flex bc:min-h-0 bc:flex-col bc:gap-2", children: [
    /* @__PURE__ */ jsxs5(SdkTable, { "aria-label": "Table", className: "bc:min-h-0", sortDescriptor: descriptor(sorted, params.sort), onSortChange: sortBy, children: [
      /* @__PURE__ */ jsx6(TableHeader, { className: "bc:bg-card", children: output.columns.map((column, j) => /* @__PURE__ */ jsx6(Column, { id: columnId(j), textValue: column.name, align: isNumber(column) ? "end" : "start", allowsSorting: true, isRowHeader: j === 0, children: /* @__PURE__ */ jsx6(Heading, { column }) }, j)) }),
      /* @__PURE__ */ jsx6(TableBody, { children: output.rows.map((row, i) => /* @__PURE__ */ jsx6(Row, { id: `row ${String(i)}`, children: output.columns.map((column, j) => {
        const text = cellText(row[j] ?? null);
        return /* @__PURE__ */ jsx6(Cell, { textValue: text ?? "NA", className: isNumber(column) ? "bc:text-right bc:tabular-nums" : "", children: text ?? /* @__PURE__ */ jsx6("span", { className: "bc:italic bc:text-muted-foreground", children: "NA" }) }, j);
      }) }, i)) })
    ] }),
    /* @__PURE__ */ jsx6(
      Pager,
      {
        label: "Pages of the table",
        page,
        onPage: (to) => {
          ask(to, params.sort);
        }
      }
    )
  ] });
}
function columnId(j) {
  return `column ${String(j)}`;
}
function descriptor(sorted, sort) {
  if (sort === void 0 || sorted < 0) return void 0;
  return { column: columnId(sorted), direction: sort.desc === true ? "descending" : "ascending" };
}
function Heading({ column }) {
  return /* @__PURE__ */ jsxs5("span", { className: `bc:flex bc:flex-col ${isNumber(column) ? "bc:items-end" : ""}`, children: [
    /* @__PURE__ */ jsx6("span", { className: "bc:max-w-full bc:truncate bc:font-medium", children: column.name }),
    /* @__PURE__ */ jsx6("span", { className: "bc:max-w-full bc:truncate bc:text-xs bc:font-normal bc:text-muted-foreground", children: column.class })
  ] });
}
export {
  api,
  basic_table_default as default
};
