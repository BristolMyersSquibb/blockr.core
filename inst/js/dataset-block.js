// srcts/modules/dataset-block/index.tsx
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

// srcts/modules/dataset-block/index.tsx
import { reactModule, useRequest, useValue } from "@blockr/core/react";
import { jsx } from "react/jsx-runtime";
var api = 1;
function DatasetBlock({ host }) {
  const pkg = useValue(host, "package").value;
  const datasets = useRequest(host, "datasets", { reads: pkg ?? null });
  return /* @__PURE__ */ jsx(FormLayout, { children: /* @__PURE__ */ jsx(
    ComboBox,
    {
      bound: useValue(host, "dataset"),
      label: "Dataset",
      placeholder: "Choose a dataset",
      defaultItems: strings(datasets.answer).map((id) => ({ id })),
      defaultFilter: (text, query) => matchesSearch(query, [text]),
      outdated: datasets.loading || datasets.error !== null,
      children: (item) => /* @__PURE__ */ jsx(ComboBoxItem, { id: item.id, children: item.id })
    }
  ) });
}
var dataset_block_default = reactModule(DatasetBlock);
export {
  api,
  dataset_block_default as default
};
