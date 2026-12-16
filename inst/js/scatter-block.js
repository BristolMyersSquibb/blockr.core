// srcts/modules/scatter-block/index.tsx
import { ComboBox, ComboBoxItem, FormLayout } from "@blockr/ui";
import { strings } from "@blockr/core/binding";

// srcts/internal/index.ts
import {
  ariaShortcuts,
  asError,
  asLogical,
  asNumber,
  download,
  errorMessage,
  isObject,
  jsonEqual,
  listing,
  matchesSearch,
  matchesShortcut,
  onMac,
  own,
  pickFile,
  shortcutLabel
} from "@blockr/core/util";

// srcts/modules/scatter-block/index.tsx
import { reactModule, useRequest, useValue } from "@blockr/core/react";
import { jsx, jsxs } from "react/jsx-runtime";
var api = 1;
function ScatterBlock({ host }) {
  const columns = useRequest(host, "columns");
  const items = strings(columns.answer).map((id) => ({ id }));
  const outdated = columns.loading || columns.error !== null;
  return /* @__PURE__ */ jsxs(FormLayout, { children: [
    /* @__PURE__ */ jsx(
      ComboBox,
      {
        bound: useValue(host, "x"),
        label: "X-axis",
        placeholder: "Choose a column",
        defaultItems: items,
        defaultFilter: (text, query) => matchesSearch(query, [text]),
        outdated,
        children: (item) => /* @__PURE__ */ jsx(ComboBoxItem, { id: item.id, children: item.id })
      }
    ),
    /* @__PURE__ */ jsx(
      ComboBox,
      {
        bound: useValue(host, "y"),
        label: "Y-axis",
        placeholder: "Choose a column",
        defaultItems: items,
        defaultFilter: (text, query) => matchesSearch(query, [text]),
        outdated,
        children: (item) => /* @__PURE__ */ jsx(ComboBoxItem, { id: item.id, children: item.id })
      }
    )
  ] });
}
var scatter_block_default = reactModule(ScatterBlock);
export {
  api,
  scatter_block_default as default
};
