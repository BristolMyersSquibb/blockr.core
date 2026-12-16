// srcts/controls/controls.tsx
import { Fragment, useLayoutEffect, useRef } from "react";
import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import * as inputs from "@blockr/ui";
import { bind as bindValue, follow as followRequest } from "@blockr/core/binding";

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

// srcts/internal/ids.ts
import { idText, isIdRecord } from "@blockr/core/ids";

// srcts/controls/controls.tsx
import { jsx, jsxs } from "react/jsx-runtime";
var ALERT = "bc:m-0 bc:text-sm bc:text-destructive-text bc:whitespace-pre-wrap";
function controls(host, signal) {
  const el = document.createElement("div");
  const root = createRoot(el);
  const entries = [];
  const bindings = [];
  const followed = [];
  let error = null;
  let ended = false;
  const redraw = () => {
    if (ended) return;
    const drawn = entries.map((entry) => /* @__PURE__ */ jsx(Fragment, { children: entry.draw() }, entry.id));
    flushSync(() => {
      root.render(
        /* @__PURE__ */ jsxs(inputs.FormLayout, { children: [
          drawn,
          error === null ? null : /* @__PURE__ */ jsx("p", { role: "alert", className: ALERT, children: error })
        ] })
      );
    });
  };
  function put(draw) {
    entries.push({ id: entries.length, draw });
    redraw();
  }
  function add(node) {
    put(() => /* @__PURE__ */ jsx(Slot, { node }));
  }
  function bindTo(target, show, options) {
    const binding = typeof target === "string" ? bindValue(host, target, show, options) : "read" in target ? bindValue(host, target.read, target.change, show, options) : bindValue(host, target, show, options);
    bindings.push(binding);
    return binding;
  }
  function input(target, draw) {
    let value;
    let refusal = null;
    let made = false;
    const binding = bindTo(
      target,
      (shown) => {
        value = shown;
        if (made) redraw();
      },
      {
        settled: (refused) => {
          refusal = refused === null ? null : errorMessage(refused);
          redraw();
        },
        // The input shows why the host refused what it submitted, so core
        // raises no notification of it.
        notifier: () => void 0
      }
    );
    made = true;
    put(
      () => draw({
        value,
        error: refusal,
        get: () => binding.get(),
        commit: (next) => binding.commit(next),
        unset: () => binding.unset(),
        type: (next) => {
          binding.type(next);
        },
        flush: () => {
          binding.flush();
        }
      })
    );
  }
  function alert(next) {
    error = next === null ? null : errorMessage(next);
    redraw();
  }
  function get(key) {
    if (!("option" in host)) {
      if (typeof key !== "string") {
        throw new TypeError(`A block's host holds its state args by name, not under ${JSON.stringify(key)}.`);
      }
      return own(host.state(), key);
    }
    if (!isIdRecord(key) || key.package !== host.option.package || key.id !== host.option.id) {
      throw new Error(`The host of the board option "${idText(host.option)}" holds no value ${JSON.stringify(key)}.`);
    }
    return host.value();
  }
  function bind(key, next, last) {
    const [target, show] = after(key, next, last);
    return bindTo(target, show, { settled: alert, notifier: () => void 0 });
  }
  function follow(name, options) {
    const request = followRequest(host, name, options);
    followed.push(request);
    return request;
  }
  function text(key, next, last) {
    const [target, options] = after(key, next, last);
    input(target, (bound) => /* @__PURE__ */ jsx(inputs.TextField, { bound, spellCheck: "false", ...options }));
  }
  function number(key, next, last) {
    const [target, options] = after(key, next, last);
    let maxValue = options.maxValue;
    let outdated = false;
    input(target, (bound) => /* @__PURE__ */ jsx(inputs.NumberField, { bound, ...options, maxValue, outdated }));
    return {
      setMaxValue(next2) {
        maxValue = next2;
        redraw();
      },
      setOutdated(next2) {
        outdated = next2;
        redraw();
      }
    };
  }
  function comboBox(key, next, last) {
    const [target, options] = after(key, next, last);
    let items = options.items;
    let outdated = false;
    input(target, (bound) => /* @__PURE__ */ jsx(
      inputs.ComboBox,
      {
        bound,
        label: options.label,
        placeholder: options.placeholder,
        defaultItems: items,
        defaultFilter: (text2, query) => matchesSearch(query, [text2]),
        selectionMode: options.selectionMode ?? "single",
        ordered: options.ordered,
        isRequired: options.isRequired,
        renderEmptyState: options.renderEmptyState,
        outdated,
        children: (item) => /* @__PURE__ */ jsx(inputs.ComboBoxItem, { id: item.id, children: item.name ?? item.id })
      }
    ));
    return {
      setItems(next2) {
        items = next2;
        redraw();
      },
      setOutdated(next2) {
        outdated = next2;
        redraw();
      }
    };
  }
  function checkbox(key, next, last) {
    const [target, options] = after(key, next, last);
    input(target, (bound) => /* @__PURE__ */ jsx(inputs.Checkbox, { bound, children: options.label }));
  }
  function cleanup() {
    if (ended) return;
    ended = true;
    for (const binding of bindings) binding.release();
    for (const request of followed) request.release();
    root.unmount();
  }
  signal.addEventListener("abort", cleanup, { once: true });
  return { el, add, get, bind, text, number, comboBox, checkbox, follow, alert, cleanup };
}
function after(key, next, last) {
  return typeof key === "function" ? [{ read: key, change: next }, last] : [key, next];
}
function Slot({ node }) {
  const ref = useRef(null);
  useLayoutEffect(() => {
    ref.current?.replaceChildren(node);
  }, [node]);
  return /* @__PURE__ */ jsx("div", { ref, className: "bc:contents" });
}

// srcts/controls/index.ts
import { PAUSE, strings } from "@blockr/core/binding";
export {
  PAUSE,
  controls,
  strings
};
