// srcts/actions/dialog.tsx
import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import { Button, Dialog, Heading, Modal } from "@blockr/ui";

// srcts/card/footer.tsx
import { useCallback, useId, useState } from "react";
import { Icon } from "@blockr/ui";
import { CircleX, Info, TriangleExclamationPoint } from "./vendor-7a7e87af.js";
import { jsx, jsxs } from "react/jsx-runtime";
var MARKS = {
  error: {
    label: "Error",
    noun: "error",
    text: "bc:text-destructive-text",
    tint: "bc:bg-destructive/10",
    border: "bc:border-destructive"
  },
  warning: {
    label: "Warning",
    noun: "warning",
    text: "bc:text-warning-text",
    tint: "bc:bg-warning/10",
    border: "bc:border-warning"
  },
  message: {
    label: "Message",
    noun: "message",
    text: "bc:text-primary-text",
    tint: "bc:bg-primary/10",
    border: "bc:border-primary"
  }
};
function SeverityIcon({ severity }) {
  return /* @__PURE__ */ jsx(Icon, { icon: SEVERITY_ICONS[severity], size: 12 });
}
var SEVERITY_ICONS = {
  error: CircleX,
  warning: TriangleExclamationPoint,
  message: Info
};

// srcts/card/mounted.tsx
import { useLayoutEffect, useRef } from "react";
import { jsx as jsx2 } from "react/jsx-runtime";
function Mounted({
  mount,
  label,
  className,
  data,
  deferred = false
}) {
  const ref = useRef(null);
  useLayoutEffect(() => {
    const el = ref.current;
    if (el === null) return;
    let cleanup;
    let gone = false;
    const start = () => {
      if (!gone) cleanup = mount(el);
    };
    if (deferred) queueMicrotask(start);
    else start();
    return () => {
      gone = true;
      queueMicrotask(() => {
        cleanup?.();
      });
    };
  }, [mount, deferred]);
  return /* @__PURE__ */ jsx2("div", { ref, role: label === void 0 ? void 0 : "region", "aria-label": label, className, ...data });
}

// srcts/card/status.ts
import { useState as useState2 } from "react";

// srcts/actions/dialog.tsx
import { jsx as jsx3, jsxs as jsxs2 } from "react/jsx-runtime";
function drawDialog(el, args, onClose) {
  const root = createRoot(el);
  flushSync(() => {
    root.render(/* @__PURE__ */ jsx3(CoreDialog, { args, onClose }));
  });
  return () => {
    root.unmount();
  };
}
function CoreDialog({ args, onClose }) {
  const { mount } = args;
  return /* @__PURE__ */ jsx3(
    Modal,
    {
      isOpen: true,
      onOpenChange: (isOpen) => {
        if (!isOpen) onClose();
      },
      className: WIDTH,
      children: /* @__PURE__ */ jsx3(Dialog, { children: /* @__PURE__ */ jsxs2("div", { className: "bc:grid bc:gap-3", children: [
        /* @__PURE__ */ jsxs2("div", { className: "bc:flex bc:items-center bc:justify-between bc:gap-2", children: [
          /* @__PURE__ */ jsx3(Heading, { slot: "title", className: "bc:m-0 bc:font-sans bc:text-base bc:font-semibold", children: args.title }),
          /* @__PURE__ */ jsx3(Button, { variant: "secondary", onPress: onClose, children: "Close" })
        ] }),
        /* @__PURE__ */ jsx3(Mounted, { mount, deferred: true, className: "bc:min-w-0" })
      ] }) })
    }
  );
}
var WIDTH = "bc:min-w-[min(420px,100%)]";

// srcts/actions/inputs.tsx
import { useState as useState8 } from "react";
import { flushSync as flushSync4 } from "react-dom";
import { Button as Button5, ComboBox as ComboBox2, Form as Form2, GridList, GridListItem, Icon as Icon3, TextField as TextField3, useDragAndDrop } from "@blockr/ui";

// srcts/util/util.ts
function own(record, key) {
  return Object.hasOwn(record, key) ? record[key] : void 0;
}
function errorMessage(error) {
  return error instanceof Error ? error.message : String(error);
}
function isObject(x) {
  return typeof x === "object" && x !== null && !Array.isArray(x);
}
function listing(items) {
  if (items.length <= 1) return items.join("");
  return `${items.slice(0, -1).join(", ")} and ${items.at(-1) ?? ""}`;
}
function quoted(items) {
  return listing(items.map((item) => `"${item}"`));
}

// srcts/util/ids.ts
import { idText, isIdRecord } from "@blockr/core/ids";
var numbers = /* @__PURE__ */ new Map();
function idNumber(x) {
  let number = numbers.get(x);
  if (number === void 0) {
    number = numbers.size;
    numbers.set(x, number);
  }
  return number;
}

// srcts/util/blocks.ts
function blockName(board, block) {
  return own(board.blocks, block)?.name ?? block;
}
function classInputs(board, registry, block) {
  const held2 = own(board.blocks, block);
  return (held2 === void 0 ? void 0 : registry.get(held2.registry_id)?.inputs) ?? [];
}
function isVariadicBlock(board, registry, block) {
  return classInputs(board, registry, block).includes("...");
}
function namesInto(board, to, except) {
  return Object.entries(board.links).filter(([id2, link]) => id2 !== except && link.to === to && link.input !== "").map(([, link]) => link.input);
}
function inputNameError(value2, taken) {
  const trimmed = value2.trim();
  if (trimmed === "") return void 0;
  if (taken.includes(trimmed)) return `Another link gives the input the name "${trimmed}" already.`;
  return void 0;
}
function blockClasses(registry, keep = () => true) {
  return [...registry].filter(([, entry]) => keep(entry)).map(([registryId2, entry]) => classItem(registryId2, entry)).sort(byGroupAndName);
}
function classItem(registryId2, entry) {
  return {
    registryId: registryId2,
    key: idNumber(registryId2),
    name: entry.name,
    description: entry.description,
    icon: entry.icon,
    pkg: entry.package,
    category: entry.category === "" ? UNCATEGORIZED : entry.category,
    keywords: entry.keywords
  };
}
var UNCATEGORIZED = "uncategorized";
function byGroupAndName(a, b) {
  const last = (item) => item.category.toLowerCase() === UNCATEGORIZED ? 1 : 0;
  return last(a) - last(b) || a.category.localeCompare(b.category) || a.name.localeCompare(b.name);
}

// srcts/graph/graph.ts
function createGraph(board) {
  const blocks = Object.keys(board.blocks);
  const into = /* @__PURE__ */ new Map();
  const sources = /* @__PURE__ */ new Map();
  const targets = /* @__PURE__ */ new Map();
  for (const id2 of blocks) {
    into.set(id2, []);
    sources.set(id2, []);
    targets.set(id2, []);
  }
  for (const [id2, link] of Object.entries(board.links)) {
    const linksIn = into.get(link.to);
    const from = sources.get(link.to);
    const to = targets.get(link.from);
    if (linksIn === void 0 || from === void 0 || to === void 0) continue;
    linksIn.push(id2);
    from.push(link.from);
    to.push(link.to);
  }
  const upstream = once(sources);
  const downstream = once(targets);
  const order = topological(blocks, sources, targets);
  let cycle;
  return {
    order,
    linksInto: (id2) => into.get(id2) ?? [],
    upstream: (id2) => upstream.get(id2) ?? [],
    downstream: (id2) => downstream.get(id2) ?? [],
    withUpstream: (ids) => closure(ids, upstream),
    withDownstream: (ids) => closure(ids, downstream),
    cycle() {
      cycle ??= { found: findCycle(board, targets) };
      return cycle.found;
    },
    path: (from, to) => findPath(from, to, downstream)
  };
}
function once(ends2) {
  return new Map([...ends2].map(([id2, blocks]) => [id2, [...new Set(blocks)]]));
}
function closure(ids, steps2) {
  const reached = /* @__PURE__ */ new Set();
  const todo = [...ids].filter((id2) => steps2.has(id2));
  for (const id2 of todo) reached.add(id2);
  for (const id2 of todo) {
    for (const next of steps2.get(id2) ?? []) {
      if (reached.has(next)) continue;
      reached.add(next);
      todo.push(next);
    }
  }
  return reached;
}
function topological(blocks, sources, targets) {
  const left = new Map(blocks.map((id2) => [id2, sources.get(id2)?.length ?? 0]));
  const order = blocks.filter((id2) => left.get(id2) === 0);
  for (const id2 of order) {
    for (const next of targets.get(id2) ?? []) {
      const count = (left.get(next) ?? 0) - 1;
      left.set(next, count);
      if (count === 0) order.push(next);
    }
  }
  const placed = new Set(order);
  return [...order, ...blocks.filter((id2) => !placed.has(id2))];
}
function findCycle(board, targets) {
  const done = /* @__PURE__ */ new Set();
  const path = [];
  const onPath = /* @__PURE__ */ new Set();
  function visit(block) {
    if (onPath.has(block)) return path.slice(path.indexOf(block));
    if (done.has(block)) return void 0;
    path.push(block);
    onPath.add(block);
    for (const next of targets.get(block) ?? []) {
      const cycle = visit(next);
      if (cycle !== void 0) return cycle;
    }
    path.pop();
    onPath.delete(block);
    done.add(block);
    return void 0;
  }
  const starts = new Set(Object.values(board.links).map((link) => link.from));
  for (const block of starts) {
    if (!targets.has(block)) continue;
    const cycle = visit(block);
    if (cycle !== void 0) return cycle;
  }
  return void 0;
}
function findPath(from, to, downstream) {
  if (!downstream.has(from)) return void 0;
  const before = /* @__PURE__ */ new Map([[from, void 0]]);
  const todo = [from];
  for (const block of todo) {
    if (block === to) {
      const path = [block];
      for (let at = before.get(block); at !== void 0; at = before.get(at)) path.unshift(at);
      return path;
    }
    for (const next of downstream.get(block) ?? []) {
      if (before.has(next)) continue;
      before.set(next, block);
      todo.push(next);
    }
  }
  return void 0;
}

// srcts/store/check.ts
var HEX_COLOR = "^#[0-9a-fA-F]{6}$";
var hexColor = new RegExp(HEX_COLOR);

// srcts/store/commit.ts
var ID_EXAMPLE = '{ package: "blockr.core", id: "n_rows" }';
var SET_EXAMPLE = `{ id: ${ID_EXAMPLE}, value: 50 }`;

// srcts/store/open.ts
var COLLECTIONS = ["blocks", "links", "stacks", "options", "plugins"];
var PROPERTIES = ["id", "name", ...COLLECTIONS];

// srcts/commands/schemas.ts
var id = { type: "string", pattern: "\\D" };
var blockId = {
  ...id,
  description: "The id of a block, unique among the board's blocks."
};
var linkId = {
  ...id,
  description: "The id of a link, unique among the board's links."
};
var stackId = {
  ...id,
  description: "The id of a stack, unique among the board's stacks."
};
var packageName = { type: "string", minLength: 1 };
var registryId = {
  type: "object",
  properties: {
    package: {
      anyOf: [packageName, { type: "null" }],
      description: "The package that defines the class, or null for a class that the app script defines."
    },
    id: { type: "string", minLength: 1, description: "The class's id within its package." }
  },
  required: ["package", "id"],
  additionalProperties: false,
  description: `A block class's id in the block registry, its package and its id within the package, such as { "package": "blockr.core", "id": "head_block" }.`
};
var name = {
  type: "string",
  description: "A name that the user sees and may change, which nothing refers to."
};
var state = {
  type: "object",
  description: "Values of a block's state args, which the schema of its class types."
};
var optionId = {
  type: "object",
  properties: {
    package: { ...packageName, description: "The package that lists the board option." },
    id: { type: "string", minLength: 1, description: "The board option's id within its package." }
  },
  required: ["package", "id"],
  additionalProperties: false,
  description: 'The id of a board option, its package and its id within the package, such as { "package": "blockr.core", "id": "n_rows" }.'
};
var pluginClassId = {
  type: "object",
  properties: {
    package: { ...packageName, description: "The package that lists the class." },
    id: { type: "string", minLength: 1, description: "The class's id within its package." }
  },
  required: ["package", "id"],
  additionalProperties: false,
  description: `The id of a plugin's class, its package and its id within the package, such as { "package": "blockr.dag", "id": "dag_plugin" }, which identifies the plugin, since an app runs at most one plugin of each class.`
};

// srcts/commands/core.ts
var CORE = "blockr.core";
var newBlock = {
  registry_id: { ...registryId, description: "The class of the new block." },
  id: {
    ...blockId,
    description: "The new block's id, which is minted where it is left out."
  },
  name: {
    ...name,
    description: "The new block's name, which its class gives where it is left out."
  },
  state: {
    ...state,
    description: "Values of the new block's state args, which the schema of its class types, in place of those its class starts a block with."
  }
};
function freeInputs(board, registry, to, except) {
  const block = own(board.blocks, to);
  if (block === void 0) return void 0;
  const inputs = registry.get(block.registry_id)?.inputs;
  if (inputs === void 0) return void 0;
  if (inputs.includes("...")) return [""];
  const fed = new Set(
    Object.entries(board.links).filter(([id2, link]) => id2 !== except && link.to === to).map(([, link]) => link.input)
  );
  return inputs.filter((input2) => !fed.has(input2));
}
function takesLink(board, registry, to) {
  return (freeInputs(board, registry, to)?.length ?? 0) > 0;
}
function linkFeeding(board, registry, to, input2, except) {
  const block = own(board.blocks, to);
  const inputs = block === void 0 ? void 0 : registry.get(block.registry_id)?.inputs;
  if (inputs === void 0 || inputs.includes("...")) return void 0;
  return Object.entries(board.links).find(([id2, link]) => id2 !== except && link.to === to && link.input === input2)?.[0];
}
function suggestedName(stacks) {
  const names = new Set(stacks.map((stack) => stack.name));
  let n = 1;
  while (names.has(`Stack ${String(n)}`)) n++;
  return `Stack ${String(n)}`;
}

// srcts/actions/inputs.tsx
import { X } from "./vendor-7a7e87af.js";

// srcts/picker/picker.tsx
import { useMemo as useMemo2, useState as useState7 } from "react";
import { flushSync as flushSync3 } from "react-dom";
import { Button as Button4, ComboBox, ComboBoxItem as ComboBoxItem2, ComboBoxSection, Form, Select, SelectItem, Text as Text2, TextField as TextField2 } from "@blockr/ui";
import { useBoard } from "@blockr/core/react";

// srcts/ui/blocks.tsx
import { ComboBoxItem, Text } from "@blockr/ui";
import { jsx as jsx4, jsxs as jsxs3 } from "react/jsx-runtime";
function blockItem(board, registry, id2) {
  const block = own(board.blocks, id2);
  const cls = block === void 0 ? void 0 : registry.get(block.registry_id)?.name ?? idText(block.registry_id);
  return { id: id2, name: block?.name ?? id2, detail: cls === void 0 ? id2 : `${id2} \xB7 ${cls}` };
}
function blockTexts(item) {
  return [item.name, item.detail, item.id];
}
function blockRow(item) {
  return /* @__PURE__ */ jsxs3(ComboBoxItem, { id: item.id, textValue: item.name, children: [
    /* @__PURE__ */ jsx4(Text, { slot: "label", className: "bc:shrink-0 bc:truncate", children: item.name }),
    /* @__PURE__ */ jsx4(Text, { slot: "description", children: item.detail })
  ] });
}

// srcts/ui/edits.ts
import { useMemo, useState as useState3 } from "react";
function useEdits(core) {
  const [refusal2, setRefusal] = useState3(null);
  return useMemo(() => {
    const opts = { notifier: () => void 0 };
    function run(title, target2, given) {
      setRefusal(null);
      const running = isCommandName(target2) ? core.commands.run(target2, given, "user", opts) : typeof given === "function" ? given(target2, opts) : core.commands.run(target2, "user", opts);
      return running.then(
        () => true,
        (error) => {
          setRefusal({ title, reasons: reasons(error) });
          return false;
        }
      );
    }
    return {
      refusal: refusal2,
      run,
      clear: () => {
        setRefusal(null);
      }
    };
  }, [core, refusal2]);
}
function reasons(error) {
  const failures = error instanceof Error && "failures" in error ? error.failures : void 0;
  return isSentences(failures) ? failures : [errorMessage(error)];
}
function isSentences(x) {
  return Array.isArray(x) && x.length > 0 && x.every((item) => typeof item === "string");
}
function isCommandName(target2) {
  return !Array.isArray(target2);
}

// srcts/ui/hooks.ts
import { useCallback as useCallback2, useSyncExternalStore } from "react";

// srcts/ui/search.ts
import { useState as useState4 } from "react";
import { useFilter } from "@blockr/ui";
function useSearch(all, texts, none = "No options", start = "") {
  const { contains } = useFilter({ sensitivity: "base" });
  const [query, setQuery] = useState4(start);
  const [started, setStarted] = useState4(start !== "");
  return {
    items: query === "" ? all : all.filter((item) => texts(item).some((text) => contains(text, query))),
    onInputChange: (text) => {
      setStarted(false);
      setQuery(text);
    },
    onOpenChange: (isOpen, trigger) => {
      if (isOpen && trigger === "manual" && !started) setQuery("");
    },
    renderEmptyState: () => all.length === 0 ? none : "No matches"
  };
}

// srcts/ui/table.tsx
import { useState as useState5 } from "react";
import { Button as Button2, SearchField } from "@blockr/ui";
import { jsx as jsx5, jsxs as jsxs4 } from "react/jsx-runtime";

// srcts/ui/ui.tsx
import { useRef as useRef2, useState as useState6 } from "react";
import { flushSync as flushSync2 } from "react-dom";
import { createRoot as createRoot2 } from "react-dom/client";
import { Button as Button3, Icon as Icon2, TextField } from "@blockr/ui";
import { jsx as jsx6, jsxs as jsxs5 } from "react/jsx-runtime";
var classes = {
  // The board's page, in the page's colour and the colour of its text,
  // `background` and `foreground`
  // (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.2#the-defaults).
  page: "bc:bg-background bc:text-foreground",
  // What sits over the board, as a dialog or a menu does, in the colours of
  // every overlay, `popover`.
  surface: "bc:bg-popover bc:text-popover-foreground",
  // A card on the page, in the colours of a card, `card`.
  card: "bc:bg-card bc:text-card-foreground",
  heading: "bc:m-0 bc:font-sans bc:text-base bc:font-semibold",
  list: "bc:m-0 bc:grid bc:list-none bc:gap-2 bc:p-0",
  // A hint beside the fields of a form or in place of a list, in the colour
  // of secondary text, as blockr.ui draws a field's description.
  hint: "bc:m-0 bc:text-sm bc:text-muted-foreground",
  // A line that says why something cannot happen, in the colour of an error's
  // text, as blockr.ui draws a field's error.
  alert: "bc:m-0 bc:text-sm bc:text-destructive-text bc:whitespace-pre-wrap",
  // A group of controls under a legend, which takes the look of a field's
  // label, as blockr.ui draws it.
  fieldset: "bc:m-0 bc:grid bc:min-w-0 bc:gap-1 bc:border-0 bc:p-0 bc:font-sans",
  legend: "bc:mb-1 bc:p-0 bc:text-sm bc:font-medium"
};
function drawForm(el, form) {
  const root = createRoot2(el);
  flushSync2(() => {
    root.render(form);
  });
  return () => {
    root.unmount();
  };
}
var identifier = { spellCheck: "false", autoCapitalize: "none", autoCorrect: "off" };
function Refusal({ refusal: refusal2 }) {
  if (refusal2 === null) return null;
  const mark = MARKS.error;
  const { title, reasons: reasons2 } = refusal2;
  return /* @__PURE__ */ jsxs5(
    "div",
    {
      role: "alert",
      className: `bc:flex bc:items-start bc:gap-2 bc:rounded-md bc:border-0 bc:border-l-4 bc:px-3 bc:py-2 ${mark.border} ${mark.tint}`,
      children: [
        /* @__PURE__ */ jsx6("span", { className: `bc:mt-0.5 ${mark.text}`, children: /* @__PURE__ */ jsx6(SeverityIcon, { severity: "error" }) }),
        /* @__PURE__ */ jsxs5("div", { className: "bc:grid bc:min-w-0 bc:flex-1 bc:gap-1 bc:text-sm bc:break-words", children: [
          /* @__PURE__ */ jsx6("p", { className: `bc:m-0 bc:font-semibold ${mark.text}`, children: title }),
          reasons2.length === 1 ? /* @__PURE__ */ jsx6("p", { className: "bc:m-0 bc:whitespace-pre-wrap", children: reasons2[0] }) : /* @__PURE__ */ jsx6("ul", { className: "bc:m-0 bc:list-disc bc:pl-5", children: reasons2.map((reason, i) => /* @__PURE__ */ jsx6("li", { className: "bc:whitespace-pre-wrap", children: reason }, i)) })
        ] })
      ]
    }
  );
}

// srcts/picker/picker.tsx
import { jsx as jsx7, jsxs as jsxs6 } from "react/jsx-runtime";
function drawPicker(el, props) {
  return drawForm(el, /* @__PURE__ */ jsx7(BlockPicker, { ...props }));
}
function BlockPicker({ core, mode, done, filter = "", autofocus = false }) {
  const registry = core.blockRegistry();
  const edits = useEdits(core);
  const [picked, setPicked] = useState7(void 0);
  const [input2, setInput] = useState7(void 0);
  const [inputName, setInputName] = useState7("");
  const [place, setPlace] = useState7(void 0);
  const [id2, setId] = useState7("");
  const [name2, setName] = useState7("");
  const [errors, setErrors] = useState7({});
  const [busy, setBusy] = useState7(false);
  const takes = mode.kind === "after" || mode.kind === "on";
  const options = useMemo2(() => blockClasses(registry, (entry2) => !takes || entry2.inputs.length > 0), [registry, takes]);
  const search = useSearch(
    options,
    (item) => [item.name, item.description, item.registryId.id, item.category, item.pkg ?? "", ...item.keywords],
    "No block class to pick.",
    filter
  );
  const pickedItem = picked === void 0 ? void 0 : options.find((item) => item.key === picked);
  const entry = pickedItem === void 0 ? void 0 : registry.get(pickedItem.registryId);
  const link = useBoard(core, (board) => linkChoice(mode, board, core.blockRegistry(), entry));
  const chosen = link.kind === "pick" ? input2 !== void 0 && link.inputs.includes(input2) ? input2 : link.inputs[0] : void 0;
  const places = link.kind === "name" ? link.places : void 0;
  const position = places === void 0 ? void 0 : place !== void 0 && place <= places.length ? place : places.length + 1;
  const on = useBoard(core, (board) => mode.kind === "on" ? own(board.links, mode.link) : void 0);
  if (mode.kind === "on" && on === void 0) return null;
  function check2() {
    return {
      ...entry === void 0 ? { registry: "Pick the class of the new block." } : {},
      ...optional("id", blockIdError(id2, core.store.board())),
      ...link.kind === "name" ? optional("input", inputNameError(inputName, link.taken)) : {}
    };
  }
  async function submit(event) {
    event.preventDefault();
    const form = event.currentTarget;
    const found = check2();
    flushSync3(() => {
      setErrors(found);
      edits.clear();
    });
    if (Object.keys(found).length > 0 || entry === void 0 || busy) {
      focusFirstInvalid(form);
      return;
    }
    const args = {
      registry_id: { package: entry.package, id: entry.id },
      ...filled("id", id2),
      ...filled("name", name2)
    };
    const into = {
      ...chosen === void 0 ? {} : { input: chosen },
      ...link.kind === "name" ? filled("input", inputName) : {},
      ...link.kind === "fixed" ? { input: link.input } : {}
    };
    const before = places === void 0 || position === void 0 ? void 0 : places[position - 1];
    setBusy(true);
    await edits.run("Could not add the block.", pickedBatch(core, mode, on, args, into, before), done);
    setBusy(false);
  }
  return /* @__PURE__ */ jsxs6(
    Form,
    {
      "aria-label": "Add block",
      validationBehavior: "aria",
      onSubmit: (event) => {
        void submit(event);
      },
      children: [
        /* @__PURE__ */ jsx7(
          ComboBox,
          {
            label: "Block class",
            autoFocus: autofocus,
            defaultInputValue: filter,
            ...search,
            items: byCategory(search.items),
            value: picked ?? null,
            placeholder: options.length === 0 ? "No block class to pick" : "Search by name, description or keyword",
            isInvalid: errors.registry !== void 0,
            errorMessage: errors.registry,
            description: entry?.description === "" ? void 0 : entry?.description,
            onChange: (key) => {
              setPicked(key === null ? void 0 : Number(key));
              if (takes) setInput(void 0);
              setErrors((now) => without2(now, "registry"));
            },
            children: (category) => /* @__PURE__ */ jsx7(ComboBoxSection, { id: category.id, title: category.name, items: category.items, children: (item) => /* @__PURE__ */ jsxs6(ComboBoxItem2, { id: item.key, textValue: item.name, children: [
              /* @__PURE__ */ jsx7(Text2, { slot: "label", className: "bc:shrink-0 bc:truncate", children: item.name }),
              item.description === "" ? null : /* @__PURE__ */ jsx7(Text2, { slot: "description", children: item.description }),
              item.pkg === null ? null : /* @__PURE__ */ jsx7("span", { className: BADGE, children: item.pkg })
            ] }) })
          }
        ),
        link.kind === "pick" ? /* @__PURE__ */ jsx7(
          Select,
          {
            label: link.label,
            isRequired: true,
            items: link.inputs.map((input3) => ({ id: input3 })),
            value: chosen ?? null,
            onChange: (key) => {
              if (key !== null) setInput(String(key));
            },
            children: (item) => /* @__PURE__ */ jsx7(SelectItem, { id: item.id, children: item.id })
          }
        ) : null,
        link.kind === "name" ? /* @__PURE__ */ jsxs6("div", { className: places === void 0 ? "bc:grid" : "bc:grid bc:grid-cols-2 bc:items-start bc:gap-2", children: [
          /* @__PURE__ */ jsx7(
            TextField2,
            {
              label: link.label,
              value: inputName,
              description: "Optional. Leave it empty for an input without a name, which the block takes in the order of its links.",
              errorMessage: errors.input,
              isInvalid: errors.input !== void 0,
              autoComplete: "off",
              onChange: (value2) => {
                setInputName(value2);
                setErrors((now) => without2(now, "input"));
              },
              onBlur: () => {
                setErrors((now) => ({ ...now, ...optional("input", inputNameError(inputName, link.taken)) }));
              }
            }
          ),
          places === void 0 ? null : /* @__PURE__ */ jsx7(
            Select,
            {
              label: "Position",
              isRequired: true,
              items: Array.from({ length: places.length + 1 }, (_, i) => ({ id: String(i + 1) })),
              value: position === void 0 ? null : String(position),
              isDisabled: places.length === 0,
              onChange: (key) => {
                if (key !== null) setPlace(Number(key));
              },
              children: (item) => /* @__PURE__ */ jsx7(SelectItem, { id: item.id, children: item.id })
            }
          )
        ] }) : null,
        link.kind === "fixed" ? /* @__PURE__ */ jsx7("p", { className: classes.hint, children: link.line }) : null,
        link.kind === "no_free_inputs" ? /* @__PURE__ */ jsx7("p", { className: classes.alert, children: link.why }) : null,
        /* @__PURE__ */ jsxs6("div", { className: "bc:grid bc:grid-cols-2 bc:items-start bc:gap-2", children: [
          /* @__PURE__ */ jsx7(
            TextField2,
            {
              label: "ID",
              value: id2,
              description: "Optional. Made up where left empty.",
              errorMessage: errors.id,
              isInvalid: errors.id !== void 0,
              autoComplete: "off",
              ...identifier,
              onChange: (value2) => {
                setId(value2);
                setErrors((now) => without2(now, "id"));
              },
              onBlur: () => {
                setErrors((now) => ({ ...now, ...optional("id", blockIdError(id2, core.store.board())) }));
              }
            }
          ),
          /* @__PURE__ */ jsx7(
            TextField2,
            {
              label: "Name",
              value: name2,
              placeholder: entry?.block_name,
              description: "Optional. The class's name where left empty.",
              autoComplete: "off",
              onChange: setName
            }
          )
        ] }),
        /* @__PURE__ */ jsx7("div", { children: /* @__PURE__ */ jsx7(Button4, { type: "submit", variant: "primary", isDisabled: busy || link.kind === "no_free_inputs", children: "Add block" }) }),
        /* @__PURE__ */ jsx7(Refusal, { refusal: edits.refusal })
      ]
    }
  );
}
function linkChoice(mode, board, registry, entry) {
  if (mode.kind === "before") {
    const target2 = own(board.blocks, mode.to);
    const free = freeInputs(board, registry, mode.to) ?? [];
    const name2 = target2?.name ?? mode.to;
    const of = `of "${name2}"`;
    if (mode.input !== void 0 && mode.input !== "") return fixedInput(free, mode.input, name2);
    if (isVariadic(free)) return { kind: "name", label: `Input name ${of}`, taken: namesInto(board, mode.to), places: linksInto(board, mode.to) };
    if (free.length === 0) return { kind: "no_free_inputs", why: `Every input ${of} takes a link already.` };
    return free.length > 1 ? { kind: "pick", label: `Input ${of}`, inputs: free } : { kind: "none" };
  }
  if ((mode.kind === "after" || mode.kind === "on") && entry !== void 0) {
    if (entry.inputs.includes("...")) return { kind: "name", label: `Input name of the new ${entry.name}`, taken: [] };
    if (entry.inputs.length > 1) return { kind: "pick", label: `Input of the new ${entry.name}`, inputs: entry.inputs };
  }
  return { kind: "none" };
}
function fixedInput(free, input2, name2) {
  const named = `the input "${input2}" of "${name2}"`;
  if (free.includes(input2)) return { kind: "fixed", input: input2, line: `The new block feeds ${named}.` };
  return { kind: "no_free_inputs", why: `A link feeds ${named} already.` };
}
function pickedBatch(core, mode, on, args, into, before) {
  const block = typeof args.id === "string" ? args.id : core.mintId((id2) => Object.hasOwn(core.store.board().blocks, id2));
  const add = { id: core.id(CORE, "add_block"), args: { ...args, id: block } };
  const linked = (from, to, id2) => ({
    id: core.id(CORE, "add_link"),
    args: { ...id2 === void 0 ? {} : { id: id2 }, from, to, ...into }
  });
  switch (mode.kind) {
    case "add":
      return [add];
    case "after":
      return [add, linked(mode.from, block)];
    case "before": {
      if (before === void 0) return [add, linked(block, mode.to)];
      const link = core.mintId((id2) => Object.hasOwn(core.store.board().links, id2));
      return [add, linked(block, mode.to, link), { id: core.id(CORE, "change_link"), args: { id: link, before } }];
    }
    case "on":
      return on === void 0 ? [] : [add, linked(on.from, block), { id: core.id(CORE, "change_link"), args: { id: mode.link, from: block } }];
  }
}
function linksInto(board, to) {
  return Object.keys(board.links).filter((id2) => own(board.links, id2)?.to === to);
}
function isVariadic(free) {
  return free.length === 1 && free[0] === "";
}
function byCategory(items) {
  const categories = /* @__PURE__ */ new Map();
  for (const item of items) {
    const members = categories.get(item.category) ?? [];
    members.push(item);
    categories.set(item.category, members);
  }
  return [...categories].map(([name2, members]) => ({ id: `category:${name2}`, name: name2, items: members }));
}
var BADGE = "bc:ml-auto bc:shrink-0 bc:rounded-sm bc:border bc:border-border bc:px-1 bc:text-xs bc:text-muted-foreground";
function filled(arg, value2) {
  const trimmed = value2.trim();
  return trimmed === "" ? {} : { [arg]: trimmed };
}
function optional(key, error) {
  return error === void 0 ? {} : { [key]: error };
}
function focusFirstInvalid(form) {
  form.querySelector('[aria-invalid="true"]')?.focus();
}
function blockIdError(value2, board) {
  return idError(value2, "block", (id2) => own(board.blocks, id2) !== void 0);
}
function idError(value2, what, taken) {
  const id2 = value2.trim();
  if (id2 === "") return void 0;
  if (/^\d+$/.test(id2)) return `An ID needs a character other than a digit, such as "${what}_${id2}".`;
  if (taken(id2)) return `The board holds a ${what} "${id2}" already.`;
  return void 0;
}
function without2(errors, key) {
  return Object.fromEntries(Object.entries(errors).filter(([field]) => field !== key));
}

// srcts/actions/inputs.tsx
import { useBoard as useBoard2 } from "@blockr/core/react";
import { jsx as jsx8, jsxs as jsxs7 } from "react/jsx-runtime";
var editInputs = {
  render({ el, core, target: target2, done }) {
    if (!("block" in target2)) return void 0;
    return drawForm(el, /* @__PURE__ */ jsx8(EditInputs, { core, block: target2.block, done }));
  }
};
function EditInputs({ core, block, done }) {
  const board = useBoard2(core);
  if (own(board.blocks, block) === void 0) return null;
  const registry = core.blockRegistry();
  const parts = { core, done, board, registry, block, sources: sourcesOf(board, registry, block) };
  return isVariadicBlock(board, registry, block) ? /* @__PURE__ */ jsx8(VariadicInputs, { ...parts }) : /* @__PURE__ */ jsx8(FixedInputs, { ...parts });
}
function sourcesOf(board, registry, block) {
  const downstream = createGraph(board).withDownstream([block]);
  return Object.keys(board.blocks).filter((id2) => !downstream.has(id2)).map((id2) => blockItem(board, registry, id2));
}
function InputsForm({
  core,
  done,
  board,
  block,
  variadic,
  prepare,
  children
}) {
  const edits = useEdits(core);
  const [busy, setBusy] = useState8(false);
  const name2 = blockName(board, block);
  async function submit(event) {
    event.preventDefault();
    if (busy) return;
    const form = event.currentTarget;
    const calls = prepare();
    if (calls === void 0) {
      edits.clear();
      focusFirstInvalid(form);
      return;
    }
    setBusy(true);
    await edits.run(`Could not change the inputs of the block "${name2}".`, calls, done);
    setBusy(false);
  }
  return /* @__PURE__ */ jsxs7(
    Form2,
    {
      "aria-label": "Change inputs",
      validationBehavior: "aria",
      className: "bc:font-sans bc:text-sm",
      onSubmit: (event) => {
        void submit(event);
      },
      children: [
        /* @__PURE__ */ jsx8("p", { className: classes.hint, children: variadic ? `The inputs of the block "${name2}", which it takes in this order.` : `The inputs of the block "${name2}".` }),
        children,
        /* @__PURE__ */ jsx8("div", { className: "bc:flex bc:gap-2", children: /* @__PURE__ */ jsx8(Button5, { type: "submit", variant: "primary", isDisabled: busy, children: "Apply" }) }),
        /* @__PURE__ */ jsx8(Refusal, { refusal: edits.refusal })
      ]
    }
  );
}
function FixedInputs(parts) {
  const { core, board, registry, block, sources } = parts;
  const [given, setGiven] = useState8({});
  const inputs = classInputs(board, registry, block);
  return /* @__PURE__ */ jsx8(InputsForm, { ...parts, variadic: false, prepare: () => fixedBatch(core, board, registry, block, given), children: /* @__PURE__ */ jsx8("div", { className: "bc:grid bc:gap-2", children: inputs.map((input2) => /* @__PURE__ */ jsx8(
    FixedInput,
    {
      sources,
      input: input2,
      source: shownSource(board, registry, block, input2, given),
      onChange: (source) => {
        setGiven((now) => ({ ...now, [input2]: source }));
      }
    },
    input2
  )) }) });
}
function shownSource(board, registry, block, input2, given) {
  const source = own(given, input2);
  if (source === null || source !== void 0 && Object.hasOwn(board.blocks, source)) return source;
  const id2 = linkFeeding(board, registry, block, input2);
  return (id2 === void 0 ? void 0 : own(board.links, id2)?.from) ?? null;
}
function fixedBatch(core, board, registry, block, given) {
  const removes = [];
  const changes = [];
  const adds = [];
  const minted = /* @__PURE__ */ new Set();
  for (const input2 of classInputs(board, registry, block)) {
    const source = shownSource(board, registry, block, input2, given);
    const id2 = linkFeeding(board, registry, block, input2);
    const from = id2 === void 0 ? void 0 : own(board.links, id2)?.from;
    if (id2 === void 0) {
      if (source !== null) adds.push({ id: core.id(CORE, "add_link"), args: { id: mint(core, minted), from: source, to: block, input: input2 } });
    } else if (source === null) {
      removes.push({ id: core.id(CORE, "remove_link"), args: { id: id2 } });
    } else if (source !== from) {
      changes.push({ id: core.id(CORE, "change_link"), args: { id: id2, from: source } });
    }
  }
  return [...removes, ...changes, ...adds];
}
function mint(core, minted) {
  const id2 = core.mintId((taken) => minted.has(taken) || Object.hasOwn(core.store.board().links, taken));
  minted.add(id2);
  return id2;
}
function FixedInput({
  sources,
  input: input2,
  source,
  onChange
}) {
  const search = useSearch(sources, blockTexts, "No block can feed the input.");
  return /* @__PURE__ */ jsxs7("div", { className: "bc:flex bc:items-end bc:gap-2", children: [
    /* @__PURE__ */ jsx8(
      ComboBox2,
      {
        label: input2,
        ...search,
        value: source,
        placeholder: "Search blocks",
        isRequired: source !== null,
        className: "bc:min-w-0 bc:flex-1",
        onChange: (key) => {
          if (key !== null) onChange(String(key));
        },
        children: blockRow
      }
    ),
    /* @__PURE__ */ jsx8("div", { className: "bc:flex bc:w-7 bc:shrink-0 bc:justify-center bc:pb-1", children: source === null ? null : /* @__PURE__ */ jsx8(
      RemoveButton,
      {
        label: `Remove the source of ${input2}`,
        onPress: () => {
          onChange(null);
        }
      }
    ) })
  ] });
}
var UNCHANGED = { links: {}, removed: [], added: [], next: 1 };
function VariadicInputs(parts) {
  const { core, board, block, sources } = parts;
  const [changes, setChanges] = useState8(UNCHANGED);
  const [checked, setChecked] = useState8(/* @__PURE__ */ new Set());
  const shown = shownInputs(board, block, changes);
  const { dragAndDropHooks } = useDragAndDrop({
    getItems: (keys) => [...keys].map((key) => ({ "text/plain": String(key) })),
    onReorder(event) {
      const [moved] = [...event.keys];
      if (moved === void 0) return;
      const keys = shown.map(({ key }) => key);
      const order = reordered(keys, String(moved), String(event.target.key), event.target.dropPosition);
      if (order !== null) {
        setChanges((now) => ({ ...now, order }));
      }
    }
  });
  const rows = shown.map((input2, i) => ({
    id: input2.key,
    input: input2,
    place: i + 1,
    error: checked.has(input2.key) ? nameError(board, shown, input2.key) : void 0
  }));
  function prepare() {
    flushSync4(() => {
      setChecked(new Set(shown.map(({ key }) => key)));
    });
    return shown.some(({ key }) => nameError(board, shown, key) !== void 0) ? void 0 : variadicBatch(core, board, block, shown);
  }
  return /* @__PURE__ */ jsxs7(InputsForm, { ...parts, variadic: true, prepare, children: [
    /* @__PURE__ */ jsx8(
      GridList,
      {
        "aria-label": `Inputs of ${blockName(board, block)}`,
        items: rows,
        dragAndDropHooks,
        keyboardNavigationBehavior: "tab",
        renderEmptyState: () => "No link feeds the block yet.",
        className: "bc:gap-1.5",
        children: (row) => /* @__PURE__ */ jsx8(GridListItem, { id: row.id, textValue: inputText(board, row.input, row.place), className: ROW, children: /* @__PURE__ */ jsx8(
          VariadicInput,
          {
            sources,
            input: row.input,
            place: row.place,
            error: row.error,
            onChange: (change) => {
              setChanges((now) => withChange(now, row.id, change));
            },
            onCheck: () => {
              setChecked((now) => /* @__PURE__ */ new Set([...now, row.id]));
            },
            onRemove: () => {
              setChanges((now) => withRemoved(now, row.id));
            }
          }
        ) })
      }
    ),
    /* @__PURE__ */ jsx8(
      AddInput,
      {
        sources,
        onAdd: (from) => {
          setChanges((now) => ({ ...now, added: [...now.added, { key: String(now.next), from, input: "" }], next: now.next + 1 }));
        }
      }
    )
  ] });
}
function shownInputs(board, block, changes) {
  const removed = new Set(changes.removed);
  const held2 = (from) => from !== void 0 && Object.hasOwn(board.blocks, from);
  const links = createGraph(board).linksInto(block).flatMap((id2) => {
    const link = own(board.links, id2);
    if (link === void 0 || removed.has(id2)) return [];
    const change = own(changes.links, id2);
    const from = change?.from;
    return [{ key: id2, from: held2(from) ? from : link.from, input: change?.input ?? link.input }];
  });
  const inputs = [...links, ...changes.added.filter(({ from }) => held2(from))];
  const { order } = changes;
  if (order === void 0) return inputs;
  const place = ({ key }) => {
    const at = order.indexOf(key);
    return at === -1 ? order.length : at;
  };
  return inputs.sort((a, b) => place(a) - place(b));
}
function withChange(changes, key, change) {
  if (changes.added.some((input2) => input2.key === key)) {
    return { ...changes, added: changes.added.map((input2) => input2.key === key ? { ...input2, ...change } : input2) };
  }
  return { ...changes, links: { ...changes.links, [key]: { ...own(changes.links, key), ...change } } };
}
function withRemoved(changes, key) {
  if (changes.added.some((input2) => input2.key === key)) {
    return { ...changes, added: changes.added.filter((input2) => input2.key !== key) };
  }
  return { ...changes, removed: [...changes.removed, key] };
}
function reordered(keys, moved, target2, position) {
  const others = keys.filter((key) => key !== moved);
  const at = others.indexOf(target2);
  if (moved === target2 || position === "on" || at === -1) return null;
  const index = position === "before" ? at : at + 1;
  const next = [...others.slice(0, index), moved, ...others.slice(index)];
  return next.every((key, i) => key === keys[i]) ? null : next;
}
function nameError(board, shown, key) {
  const input2 = shown.find((other) => other.key === key);
  if (input2 === void 0 || input2.input.trim() === own(board.links, key)?.input) return void 0;
  const taken = shown.flatMap((other) => other.key === key ? [] : [other.input.trim()]);
  return inputNameError(input2.input, taken);
}
function variadicBatch(core, board, block, shown) {
  const into = createGraph(board).linksInto(block);
  const minted = /* @__PURE__ */ new Set();
  const order = [];
  const changes = [];
  const adds = [];
  for (const { key, from, input: input2 } of shown) {
    const name2 = input2.trim();
    const link = own(board.links, key);
    if (link === void 0) {
      const id2 = mint(core, minted);
      order.push(id2);
      adds.push({ id: core.id(CORE, "add_link"), args: { id: id2, from, to: block, ...name2 === "" ? {} : { input: name2 } } });
      continue;
    }
    order.push(key);
    const args = { ...from === link.from ? {} : { from }, ...name2 === link.input ? {} : { input: name2 } };
    if (Object.keys(args).length > 0) changes.push({ id: core.id(CORE, "change_link"), args: { id: key, ...args } });
  }
  const kept = into.filter((id2) => order.includes(id2));
  return [
    ...into.filter((id2) => !order.includes(id2)).map((id2) => ({ id: core.id(CORE, "remove_link"), args: { id: id2 } })),
    ...changes,
    ...adds,
    ...moves(core, [...kept, ...minted], order)
  ];
}
function moves(core, from, to) {
  if (from.length === to.length && from.every((id2, i) => id2 === to[i])) return [];
  return to.map((id2) => ({ id: core.id(CORE, "change_link"), args: { id: id2, before: null } }));
}
function inputText(board, { from, input: input2 }, place) {
  const source = blockName(board, from);
  const name2 = input2.trim();
  return name2 === "" ? `Input ${String(place)}, from ${source}` : `Input ${String(place)}, ${name2}, from ${source}`;
}
function VariadicInput({
  sources,
  input: input2,
  place,
  error,
  onChange,
  onCheck,
  onRemove
}) {
  const search = useSearch(sources, blockTexts, "No block can feed the block.");
  const what = `input ${String(place)}`;
  return /* @__PURE__ */ jsxs7("div", { className: "bc:flex bc:min-w-0 bc:flex-1 bc:items-center bc:gap-2", onPointerDownCapture: holdStill, children: [
    /* @__PURE__ */ jsx8(
      ComboBox2,
      {
        "aria-label": `Source of ${what}`,
        ...search,
        value: input2.from,
        placeholder: "Search blocks",
        isRequired: true,
        className: "bc:min-w-0 bc:flex-1",
        onChange: (key) => {
          if (key !== null && String(key) !== input2.from) onChange({ from: String(key) });
        },
        children: blockRow
      }
    ),
    /* @__PURE__ */ jsx8(
      TextField3,
      {
        "aria-label": `Name of ${what}`,
        value: input2.input,
        placeholder: "No name",
        isInvalid: error !== void 0,
        errorMessage: error,
        autoComplete: "off",
        ...identifier,
        className: "bc:w-1/3 bc:shrink-0",
        onChange: (value2) => {
          onChange({ input: value2 });
        },
        onBlur: onCheck
      }
    ),
    /* @__PURE__ */ jsx8(RemoveButton, { label: `Remove ${what}`, onPress: onRemove })
  ] });
}
function holdStill(event) {
  const item = event.currentTarget.closest('[role="row"][draggable="true"]');
  if (item === null) return;
  item.setAttribute("draggable", "false");
  const doc = item.ownerDocument;
  const release = () => {
    item.setAttribute("draggable", "true");
    doc.removeEventListener("pointerup", release, true);
    doc.removeEventListener("pointercancel", release, true);
  };
  doc.addEventListener("pointerup", release, true);
  doc.addEventListener("pointercancel", release, true);
}
function AddInput({ sources, onAdd }) {
  const search = useSearch(sources, blockTexts, "No block can feed the block.");
  return /* @__PURE__ */ jsx8(
    ComboBox2,
    {
      label: "Add input",
      ...search,
      value: null,
      placeholder: "Search blocks",
      onChange: (key) => {
        if (key !== null) onAdd(String(key));
      },
      children: blockRow
    }
  );
}
function RemoveButton({ label, onPress }) {
  return /* @__PURE__ */ jsx8(Button5, { variant: "quiet", "aria-label": label, onPress, className: "bc:size-7 bc:shrink-0 bc:justify-center bc:p-0", children: /* @__PURE__ */ jsx8("span", { title: label, className: "bc:flex bc:size-full bc:items-center bc:justify-center", children: /* @__PURE__ */ jsx8(Icon3, { icon: X, size: 10 }) }) });
}
var ROW = "bc:rounded-md bc:border bc:border-border bc:bg-muted bc:py-1 bc:data-dragging:opacity-60";

// srcts/actions/link-form.tsx
import { useState as useState9 } from "react";
import { flushSync as flushSync5 } from "react-dom";
import { Button as Button6, ComboBox as ComboBox3, Form as Form3, Select as Select2, SelectItem as SelectItem2, TextField as TextField4 } from "@blockr/ui";
import { useBoard as useBoard3 } from "@blockr/core/react";
import { jsx as jsx9, jsxs as jsxs8 } from "react/jsx-runtime";
var createLinkForm = {
  render({ el, core, target: target2, picked, done }) {
    const given = picked === void 0 ? {} : startOf(picked);
    if ("input" in target2) {
      const input2 = target2.input === "" ? {} : { input: target2.input };
      const fixedInput2 = target2.input === "" ? {} : { fixedInput: target2.input };
      return drawForm(el, /* @__PURE__ */ jsx9(LinkForm, { core, start: { ...given, to: target2.block, ...input2 }, fixed: "to", ...fixedInput2, done }));
    }
    if (!("block" in target2)) return drawForm(el, /* @__PURE__ */ jsx9(LinkForm, { core, start: given, done }));
    const { block } = target2;
    const fixed = given.to === block ? "to" : "from";
    const start = fixed === "to" ? { ...given, to: block } : { ...given, from: block };
    return drawForm(el, /* @__PURE__ */ jsx9(LinkForm, { core, start, fixed, done }));
  }
};
var editLinkForm = {
  render({ el, core, target: target2, done }) {
    if (!("link" in target2)) return void 0;
    return drawForm(el, /* @__PURE__ */ jsx9(EditLink, { core, id: target2.link, done }));
  }
};
function startOf(picked) {
  if (!isObject(picked)) return {};
  const { from, to, input: input2 } = picked;
  return {
    ...typeof from === "string" ? { from } : {},
    ...typeof to === "string" ? { to } : {},
    ...typeof input2 === "string" ? { input: input2 } : {}
  };
}
function fixedEnd(board, end, block, input2) {
  const name2 = block === void 0 ? "" : blockName(board, block);
  if (end === "from") return `A link from "${name2}".`;
  return input2 === void 0 ? `A link into "${name2}".` : `A link into the input "${input2}" of "${name2}".`;
}
function EditLink({ core, id: id2, done }) {
  const link = useBoard3(core, (board) => own(board.links, id2));
  return link === void 0 ? null : /* @__PURE__ */ jsx9(LinkForm, { core, editing: { id: id2, link }, done });
}
function LinkForm({
  core,
  start = {},
  fixed,
  fixedInput: fixedInput2,
  editing,
  done
}) {
  const except = editing?.id;
  const [from, setFrom] = useState9(editing?.link.from ?? start.from);
  const [to, setTo] = useState9(editing?.link.to ?? start.to);
  const [input2, setInput] = useState9(editing?.link.input ?? start.input);
  const [name2, setName] = useState9(
    () => editing !== void 0 && isVariadicBlock(core.store.board(), core.blockRegistry(), editing.link.to) ? editing.link.input : ""
  );
  const [place, setPlace] = useState9(void 0);
  const [errors, setErrors] = useState9({});
  const [busy, setBusy] = useState9(false);
  const edits = useEdits(core);
  const { source, target: target2, fromOptions, toOptions, variadic, offered, chosen, hint, taken, among, fixedLine, targetName, few } = useBoard3(
    core,
    (board) => {
      const registry = core.blockRegistry();
      const others = withoutLink(board, except);
      const held2 = (block) => block !== void 0 && own(board.blocks, block) !== void 0;
      const source2 = held2(from) ? from : void 0;
      const target3 = held2(to) ? to : void 0;
      const free = target3 === void 0 ? [] : freeInputs(others, registry, target3) ?? [];
      const variadic2 = isVariadic(free);
      const offered2 = !variadic2 && editing !== void 0 && target3 === editing.link.to ? classInputs(board, registry, target3) : free;
      const chosen2 = variadic2 ? void 0 : input2 !== void 0 && offered2.includes(input2) ? input2 : free[0];
      return {
        source: source2,
        target: target3,
        ...ends(others, registry, source2, target3),
        variadic: variadic2,
        offered: offered2,
        chosen: chosen2,
        // What the form says below the input where another link feeds the one
        // picked, so that applying the form swaps the inputs of the two links.
        hint: editing !== void 0 && target3 === editing.link.to && chosen2 !== void 0 ? swapHint(board, registry, editing, chosen2) : void 0,
        taken: target3 === void 0 ? [] : namesInto(board, target3, except),
        // Where the link goes into a variadic block, the block's other links
        // and the place that the link falls in where nothing moves it, which
        // the form offers until the user picks another.
        among: target3 === void 0 || !variadic2 ? void 0 : placeAmong(board, target3, except),
        fixedLine: fixed === void 0 ? void 0 : fixedEnd(board, fixed, fixed === "from" ? from : to, fixedInput2),
        targetName: target3 === void 0 ? "" : blockName(board, target3),
        // Whether the board holds fewer blocks than a link joins.
        few: Object.keys(board.blocks).length < 2
      };
    }
  );
  const fromSearch = useSearch(fromOptions, blockTexts);
  const toSearch = useSearch(toOptions, blockTexts);
  const position = among === void 0 ? void 0 : place !== void 0 && place <= among.others.length + 1 ? place : among.place;
  function check2() {
    return {
      ...source === void 0 ? { from: "Pick the block that the link comes from." } : {},
      ...target2 === void 0 ? { to: "Pick the block that the link goes to." } : {},
      ...variadic ? optional2("input", inputNameError(name2, taken)) : {}
    };
  }
  function batch(source2, target3) {
    const linkInput = fixedInput2 ?? (variadic ? name2.trim() : chosen);
    const link = { from: source2, to: target3, ...linkInput === void 0 ? {} : { input: linkInput } };
    const moved = among !== void 0 && position !== void 0 && position !== among.place;
    const before = moved ? among.others[position - 1] ?? null : void 0;
    if (editing === void 0) {
      const id2 = core.mintId((minted) => Object.hasOwn(core.store.board().links, minted));
      const added = { id: core.id(CORE, "add_link"), args: { id: id2, ...link } };
      return before === void 0 ? [added] : [added, { id: core.id(CORE, "change_link"), args: { id: id2, before } }];
    }
    return [{ id: core.id(CORE, "change_link"), args: { id: editing.id, ...link, ...before === void 0 ? {} : { before } } }];
  }
  async function submit(event) {
    event.preventDefault();
    const form = event.currentTarget;
    const found = check2();
    flushSync5(() => {
      setErrors(found);
      edits.clear();
    });
    if (Object.keys(found).length > 0 || source === void 0 || target2 === void 0 || busy) {
      focusFirstInvalid(form);
      return;
    }
    const board = core.store.board();
    const title = editing === void 0 ? "Could not add the link." : `Could not change the link from "${blockName(board, editing.link.from)}" to "${blockName(board, editing.link.to)}".`;
    const calls = batch(source, target2);
    setBusy(true);
    await edits.run(title, calls, done);
    setBusy(false);
  }
  return /* @__PURE__ */ jsxs8(
    Form3,
    {
      "aria-label": editing === void 0 ? "Add link" : "Change link",
      validationBehavior: "aria",
      onSubmit: (event) => {
        void submit(event);
      },
      children: [
        fixedLine === void 0 ? null : /* @__PURE__ */ jsx9("p", { className: classes.hint, children: fixedLine }),
        /* @__PURE__ */ jsxs8("div", { className: fixed === void 0 ? "bc:grid bc:grid-cols-2 bc:items-start bc:gap-2" : "bc:grid", children: [
          fixed === "from" ? null : /* @__PURE__ */ jsx9(
            ComboBox3,
            {
              label: "From",
              ...fromSearch,
              value: source ?? null,
              placeholder: "Search blocks",
              isInvalid: errors.from !== void 0,
              errorMessage: errors.from,
              onChange: (key) => {
                setFrom(key === null ? void 0 : String(key));
                setErrors((now) => without2(now, "from"));
              },
              children: blockRow
            }
          ),
          fixed === "to" ? null : /* @__PURE__ */ jsx9(
            ComboBox3,
            {
              label: "To",
              ...toSearch,
              value: target2 ?? null,
              placeholder: "Search blocks",
              isInvalid: errors.to !== void 0,
              errorMessage: errors.to,
              description: toOptions.length === 0 ? "No block takes a link from this block." : void 0,
              onChange: (key) => {
                setTo(key === null ? void 0 : String(key));
                setInput(void 0);
                setPlace(void 0);
                setErrors((now) => without2(without2(now, "to"), "input"));
              },
              children: blockRow
            }
          )
        ] }),
        target2 === void 0 || fixedInput2 !== void 0 ? null : variadic ? /* @__PURE__ */ jsxs8("div", { className: among === void 0 ? "bc:grid" : "bc:grid bc:grid-cols-2 bc:items-start bc:gap-2", children: [
          /* @__PURE__ */ jsx9(
            TextField4,
            {
              label: "Input name",
              value: name2,
              description: `Optional. The block "${targetName}" takes any number of links, each by its name or, where it has none, by its position.`,
              errorMessage: errors.input,
              isInvalid: errors.input !== void 0,
              autoComplete: "off",
              ...identifier,
              onChange: (value2) => {
                setName(value2);
                setErrors((now) => without2(now, "input"));
              },
              onBlur: () => {
                setErrors((now) => ({ ...now, ...optional2("input", inputNameError(name2, taken)) }));
              }
            }
          ),
          among === void 0 ? null : /* @__PURE__ */ jsx9(
            Select2,
            {
              label: "Position",
              isRequired: true,
              items: Array.from({ length: among.others.length + 1 }, (_, i) => ({ id: String(i + 1) })),
              value: position === void 0 ? null : String(position),
              isDisabled: among.others.length === 0,
              onChange: (key) => {
                if (key !== null) setPlace(Number(key));
              },
              children: (item) => /* @__PURE__ */ jsx9(SelectItem2, { id: item.id, children: item.id })
            }
          )
        ] }) : /* @__PURE__ */ jsx9(
          Select2,
          {
            label: "Input",
            isRequired: true,
            items: offered.map((id2) => ({ id: id2 })),
            value: chosen ?? null,
            isDisabled: offered.length < 2,
            description: hint,
            onChange: (key) => {
              if (key !== null) setInput(String(key));
            },
            children: (item) => /* @__PURE__ */ jsx9(SelectItem2, { id: item.id, children: item.id })
          }
        ),
        editing === void 0 && few ? /* @__PURE__ */ jsx9("p", { className: classes.hint, children: "A link joins two blocks, so the board needs two blocks first." }) : null,
        /* @__PURE__ */ jsx9("div", { className: "bc:flex bc:gap-2", children: /* @__PURE__ */ jsx9(Button6, { type: "submit", variant: "primary", isDisabled: busy, children: editing === void 0 ? "Add link" : "Apply" }) }),
        /* @__PURE__ */ jsx9(Refusal, { refusal: edits.refusal })
      ]
    }
  );
}
function ends(board, registry, source, target2) {
  const graph = createGraph(board);
  const upstream = source === void 0 ? /* @__PURE__ */ new Set() : graph.withUpstream([source]);
  const downstream = target2 === void 0 ? /* @__PURE__ */ new Set() : graph.withDownstream([target2]);
  const ids = Object.keys(board.blocks);
  return {
    fromOptions: ids.filter((id2) => !downstream.has(id2)).map((id2) => blockItem(board, registry, id2)),
    toOptions: ids.filter((id2) => !upstream.has(id2) && takesLink(board, registry, id2)).map((id2) => blockItem(board, registry, id2))
  };
}
function swapHint(board, registry, editing, input2) {
  const other = linkFeeding(board, registry, editing.link.to, input2, editing.id);
  const from = other === void 0 ? void 0 : own(board.links, other)?.from;
  if (from === void 0) return void 0;
  return `The link from "${blockName(board, from)}" feeds "${input2}". Applying gives that link "${editing.link.input}", so the two links swap their inputs.`;
}
function placeAmong(board, to, id2) {
  const ids = Object.keys(board.links).filter((other) => other === id2 || own(board.links, other)?.to === to);
  const others = ids.filter((other) => other !== id2);
  return { others, place: id2 === void 0 ? others.length + 1 : ids.indexOf(id2) + 1 };
}
function withoutLink(board, id2) {
  if (id2 === void 0 || !Object.hasOwn(board.links, id2)) return board;
  const links = Object.fromEntries(Object.entries(board.links).filter(([other]) => other !== id2));
  return { ...board, links };
}
function optional2(key, error) {
  return error === void 0 ? {} : { [key]: error };
}

// srcts/actions/stack-form.tsx
import { useState as useState10 } from "react";
import {
  Button as Button7,
  Checkbox,
  ColorArea,
  ColorField,
  ColorPicker,
  ColorSlider,
  ColorSwatchPicker,
  ColorSwatchPickerItem,
  ComboBox as ComboBox4,
  ComboBoxSection as ComboBoxSection2,
  Form as Form4,
  TextField as TextField5
} from "@blockr/ui";
import { useBoard as useBoard4 } from "@blockr/core/react";

// srcts/actions/palette.ts
var PALETTE = ["#66c2a5", "#fc8d62", "#8da0cb", "#e78ac3", "#a6d854", "#ffd92f", "#e5c494", "#b3b3b3"];
function suggestedColor(stacks) {
  const used = new Set(stacks.map((stack) => stack.color?.toLowerCase()));
  return PALETTE.find((color2) => !used.has(color2)) ?? PALETTE[stacks.length % PALETTE.length] ?? PALETTE[0];
}

// srcts/actions/targets.ts
function idOf(target2, kind) {
  if (kind === "block") return "block" in target2 ? target2.block : void 0;
  if (kind === "link") return "link" in target2 ? target2.link : void 0;
  return "stack" in target2 ? target2.stack : void 0;
}
function held(board, target2, kind) {
  const objects = "selection" in target2 ? target2.selection : [target2];
  const kept = { block: board.blocks, link: board.links, stack: board.stacks }[kind];
  const ids = objects.flatMap((object) => {
    const id2 = idOf(object, kind);
    return id2 !== void 0 && Object.hasOwn(kept, id2) ? [id2] : [];
  });
  return [...new Set(ids)];
}
function heldBlocks(board, target2) {
  return held(board, target2, "block");
}

// srcts/actions/stack-form.tsx
import { jsx as jsx10, jsxs as jsxs9 } from "react/jsx-runtime";
var createStackForm = {
  render({ el, core, target: target2, done }) {
    return drawForm(el, /* @__PURE__ */ jsx10(StackForm, { core, given: heldBlocks(core.store.board(), target2), done }));
  }
};
var editStackForm = {
  render({ el, core, target: target2, done }) {
    if (!("stack" in target2)) return void 0;
    return drawForm(el, /* @__PURE__ */ jsx10(EditStack, { core, id: target2.stack, done }));
  }
};
function EditStack({ core, id: id2, done }) {
  const stack = useBoard4(core, (board) => own(board.stacks, id2));
  return stack === void 0 ? null : /* @__PURE__ */ jsx10(StackForm, { core, editing: { id: id2, stack }, done });
}
function stackColor(color2) {
  return typeof color2 === "string" ? color2 : color2.toString("hex");
}
function sameColor(a, b) {
  return a === null || b === null ? a === b : a.toLowerCase() === b.toLowerCase();
}
function StackForm({
  core,
  given = [],
  editing,
  done
}) {
  const [name2, setName] = useState10(editing?.stack.name ?? "");
  const [color2, setColor] = useState10(
    () => editing === void 0 ? suggestedColor(Object.values(core.store.board().stacks)) : editing.stack.color
  );
  const [blocks, setBlocks] = useState10(editing?.stack.blocks ?? given);
  const fixed = editing === void 0 && given.length > 0;
  const [busy, setBusy] = useState10(false);
  const edits = useEdits(core);
  const { options, kept, fallbackName, line } = useBoard4(core, (board) => {
    const registry = core.blockRegistry();
    const holder = /* @__PURE__ */ new Map();
    for (const [id2, stack] of Object.entries(board.stacks)) {
      if (id2 === editing?.id) continue;
      for (const block of stack.blocks) holder.set(block, stack.name);
    }
    const kept2 = blocks.filter((block) => Object.hasOwn(board.blocks, block));
    return {
      // The blocks, those in no stack first, and those in another stack, which
      // say that they leave it.
      options: Object.keys(board.blocks).map((id2) => {
        const item = blockItem(board, registry, id2);
        const other = holder.get(id2);
        return other === void 0 ? { ...item, free: true } : { ...item, free: false, detail: `${item.detail} \xB7 leaves the stack ${other}` };
      }),
      kept: kept2,
      fallbackName: editing === void 0 ? suggestedName(Object.values(board.stacks)) : editing.stack.name,
      // The line that names the new stack's blocks, where the target fixes
      // them.
      line: fixed ? stackOf(board, kept2) : void 0
    };
  });
  const search = useSearch(options, blockTexts, "The board holds no block.");
  const sections = [
    { id: "free", title: "In no stack", items: search.items.filter((item) => item.free) },
    { id: "held", title: "In another stack", items: search.items.filter((item) => !item.free) }
  ].filter((section) => section.items.length > 0);
  function batch() {
    const trimmed = name2.trim();
    const hex = color2 === null ? null : stackColor(color2);
    if (editing === void 0) {
      const id3 = core.mintId((minted) => Object.hasOwn(core.store.board().stacks, minted));
      return [{ id: core.id(CORE, "add_stack"), args: { id: id3, blocks: kept, color: hex, ...trimmed === "" ? {} : { name: trimmed } } }];
    }
    const { id: id2, stack } = editing;
    const changed = {
      ...trimmed === "" || trimmed === stack.name ? {} : { name: trimmed },
      ...sameBlocks(kept, stack.blocks) ? {} : { blocks: kept },
      ...sameColor(hex, stack.color) ? {} : { color: hex }
    };
    return Object.keys(changed).length === 0 ? [] : [{ id: core.id(CORE, "change_stack"), args: { id: id2, ...changed } }];
  }
  async function submit(event) {
    event.preventDefault();
    if (busy) return;
    const title = editing === void 0 ? "Could not add the stack." : `Could not change the stack "${editing.stack.name}".`;
    const calls = batch();
    setBusy(true);
    await edits.run(title, calls, done);
    setBusy(false);
  }
  return /* @__PURE__ */ jsxs9(
    Form4,
    {
      "aria-label": editing === void 0 ? "Add stack" : "Change stack",
      validationBehavior: "aria",
      onSubmit: (event) => {
        void submit(event);
      },
      children: [
        line === void 0 ? null : /* @__PURE__ */ jsx10("p", { className: classes.hint, children: line }),
        /* @__PURE__ */ jsxs9("div", { className: "bc:grid bc:grid-cols-2 bc:items-start bc:gap-2", children: [
          /* @__PURE__ */ jsx10(
            TextField5,
            {
              label: "Name",
              value: name2,
              placeholder: fallbackName,
              description: editing === void 0 ? `Optional. "${fallbackName}" where left empty.` : void 0,
              autoComplete: "off",
              onChange: setName
            }
          ),
          /* @__PURE__ */ jsx10(StackColor, { color: color2, onChange: setColor })
        ] }),
        fixed ? null : /* @__PURE__ */ jsx10(
          ComboBox4,
          {
            selectionMode: "multiple",
            label: "Blocks",
            ...search,
            items: sections,
            value: kept,
            placeholder: "No blocks",
            description: "A block sits in one stack at most.",
            onChange: (keys) => {
              setBlocks(keys.map(String));
            },
            children: (section) => /* @__PURE__ */ jsx10(ComboBoxSection2, { id: section.id, title: section.title, items: section.items, children: blockRow })
          }
        ),
        /* @__PURE__ */ jsx10("div", { className: "bc:flex bc:gap-2", children: /* @__PURE__ */ jsx10(Button7, { type: "submit", variant: "primary", isDisabled: busy, children: editing === void 0 ? "Add stack" : "Apply" }) }),
        /* @__PURE__ */ jsx10(Refusal, { refusal: edits.refusal })
      ]
    }
  );
}
function StackColor({ color: color2, onChange }) {
  const [last, setLast] = useState10(color2 ?? PALETTE[0]);
  const shown = color2 ?? last;
  return /* @__PURE__ */ jsxs9("fieldset", { className: classes.fieldset, children: [
    /* @__PURE__ */ jsx10("legend", { className: classes.legend, children: "Colour" }),
    /* @__PURE__ */ jsxs9("div", { className: "bc:flex bc:flex-wrap bc:items-center bc:gap-x-3 bc:gap-y-1", children: [
      /* @__PURE__ */ jsx10(
        Checkbox,
        {
          isSelected: color2 !== null,
          onChange: (selected) => {
            onChange(selected ? last : null);
          },
          children: "A colour of its own"
        }
      ),
      /* @__PURE__ */ jsxs9(
        ColorPicker,
        {
          label: stackColor(shown).toUpperCase(),
          value: shown,
          isDisabled: color2 === null,
          onChange: (picked) => {
            setLast(picked);
            onChange(picked);
          },
          children: [
            /* @__PURE__ */ jsx10(ColorArea, { colorSpace: "hsb", xChannel: "saturation", yChannel: "brightness" }),
            /* @__PURE__ */ jsx10(ColorSlider, { colorSpace: "hsb", channel: "hue" }),
            /* @__PURE__ */ jsx10(ColorField, { label: "Hex" }),
            /* @__PURE__ */ jsx10(ColorSwatchPicker, { "aria-label": "Palette", className: "bc:max-w-36", children: PALETTE.map((hex) => /* @__PURE__ */ jsx10(ColorSwatchPickerItem, { color: hex }, hex)) })
          ]
        }
      )
    ] })
  ] });
}
function stackOf(board, blocks) {
  const names = quoted(blocks.map((block) => blockName(board, block)));
  return blocks.length === 1 ? `A stack of the block ${names}.` : `A stack of the blocks ${names}.`;
}
function sameBlocks(a, b) {
  return a.length === b.length && a.every((block, i) => block === b[i]);
}

// srcts/options/ui.tsx
import { NumberField, ToggleButton, ToggleButtonGroup } from "@blockr/ui";
import { reactModule, useValue } from "@blockr/core/react";
import { jsx as jsx11 } from "react/jsx-runtime";
function numberUi(label, min) {
  function NumberUi({ host }) {
    return /* @__PURE__ */ jsx11(NumberField, { bound: useValue(host), label, minValue: min, step: 1 });
  }
  return reactModule(NumberUi);
}
function toggleButtonGroupUi(label, items) {
  function ToggleButtonGroupUi({ host }) {
    return /* @__PURE__ */ jsx11(ToggleButtonGroup, { bound: useValue(host), label, disallowEmptySelection: true, children: items.map((item) => /* @__PURE__ */ jsx11(ToggleButton, { id: item.id, children: item.name }, item.id)) });
  }
  return reactModule(ToggleButtonGroupUi);
}
export {
  BlockPicker,
  blockIdError,
  createLinkForm,
  createStackForm,
  drawDialog,
  drawPicker,
  editInputs,
  editLinkForm,
  editStackForm,
  focusFirstInvalid,
  isVariadic,
  numberUi,
  toggleButtonGroupUi,
  without2 as without
};
