// srcts/components/notifications.tsx
import { jsx } from "react/jsx-runtime";
function NotificationList({ notifications, "aria-label": label }) {
  if (notifications.length === 0) return null;
  return /* @__PURE__ */ jsx("ul", { "aria-label": label, className: "bc:m-0 bc:grid bc:list-none bc:gap-2 bc:p-0", children: notifications.map(({ id, severity, message }) => /* @__PURE__ */ jsx("li", { "data-severity": severity, className: `${ITEM} ${SETS[severity]}`, children: message }, id)) });
}
var ITEM = "bc:rounded-md bc:border bc:px-3 bc:py-2 bc:font-sans bc:text-[0.8125rem] bc:leading-normal bc:whitespace-pre-wrap bc:wrap-anywhere";
var SETS = {
  error: "bc:border-destructive/35 bc:bg-destructive/10 bc:text-destructive-text",
  warning: "bc:border-warning/45 bc:bg-warning/10 bc:text-warning-text",
  message: "bc:border-border bc:bg-muted"
};

// srcts/components/block-icon.tsx
import { Focusable, Tooltip, TooltipTrigger } from "@blockr/ui";
import { Fragment, jsx as jsx2, jsxs } from "react/jsx-runtime";
function BlockIcon({ core, registryId, size, tooltip = false, className = "" }) {
  const entry = core.blockRegistry().get(registryId);
  const category = entry === void 0 || entry.category === "" ? UNCATEGORIZED : entry.category;
  const style = { color: `var(${categoryVariable(category)}, var(${categoryVariable(UNCATEGORIZED)}))` };
  const props = {
    "data-category": category,
    "data-size": size,
    style,
    dangerouslySetInnerHTML: { __html: entry?.icon ?? "" }
  };
  if (!tooltip) return /* @__PURE__ */ jsx2("span", { ...props, "aria-hidden": "true", className: `${SQUARE} ${SIZES[size]} ${className}` });
  const name = entry?.name ?? registryId.id;
  const pkg = registryId.package;
  return /* @__PURE__ */ jsxs(TooltipTrigger, { children: [
    /* @__PURE__ */ jsx2(Focusable, { children: /* @__PURE__ */ jsx2(
      "span",
      {
        ...props,
        role: "img",
        "aria-label": pkg === null ? name : `${name}, ${pkg}`,
        className: `${SQUARE} ${FOCUS} ${SIZES[size]} ${className}`
      }
    ) }),
    /* @__PURE__ */ jsxs(Tooltip, { children: [
      name,
      pkg === null ? null : /* @__PURE__ */ jsxs(Fragment, { children: [
        " ",
        /* @__PURE__ */ jsx2("span", { className: BADGE, children: pkg })
      ] })
    ] })
  ] });
}
var UNCATEGORIZED = "uncategorized";
function categoryVariable(category) {
  let name = "";
  for (const char of category) {
    name += /^[A-Za-z0-9_-]$/.test(char) ? char : `\\${(char.codePointAt(0) ?? 0).toString(16)} `;
  }
  return `--bc-color-category-${name}`;
}
var SQUARE = "bc:inline-flex bc:shrink-0 bc:items-center bc:justify-center bc:bg-current/18 bc:*:size-[1em]";
var FOCUS = "bc:outline-none bc:focus-visible:outline-2 bc:focus-visible:outline-offset-2 bc:focus-visible:outline-ring";
var SIZES = {
  16: "bc:size-[16px] bc:rounded-[4px] bc:text-[10px]",
  20: "bc:size-[20px] bc:rounded-[5px] bc:text-[12px]",
  24: "bc:size-[24px] bc:rounded-[6px] bc:text-[14px]",
  32: "bc:size-[32px] bc:rounded-[8px] bc:text-[18px]"
};
var BADGE = "bc:ml-1 bc:rounded-sm bc:bg-muted bc:px-1 bc:text-muted-foreground";

// srcts/components/status-dot.tsx
import { Focusable as Focusable2, Tooltip as Tooltip2, TooltipTrigger as TooltipTrigger2 } from "@blockr/ui";

// srcts/react/hooks.ts
import { useCallback, useLayoutEffect, useMemo, useRef, useState, useSyncExternalStore } from "react";

// srcts/util/index.ts
function own(record, key) {
  return Object.hasOwn(record, key) ? record[key] : void 0;
}

// srcts/ids/index.ts
function idText(x) {
  return x.package === null ? x.id : `${x.id} of ${x.package}`;
}

// srcts/react/hooks.ts
function useStatus(core, block) {
  const subscribe = useCallback(
    (notify) => core.scheduler.subscribe((changed) => {
      if (changed.includes(block)) notify();
    }),
    [core, block]
  );
  return useSyncExternalStore(subscribe, () => core.scheduler.status(block));
}
function useNotified(core, about) {
  const subscribe = useCallback(
    (notify) => core.notifications.subscribe(() => {
      notify();
    }),
    [core]
  );
  const all = useSyncExternalStore(subscribe, () => core.notifications.get());
  const [kind, id] = about === null ? [] : Object.entries(about)[0] ?? [];
  return useMemo(
    () => kind === void 0 ? all : all.filter(
      (notification) => notification.about !== void 0 && notification.about[kind] === id
    ),
    [all, kind, id]
  );
}

// srcts/react/storage.ts
import { useEffect, useMemo as useMemo2, useRef as useRef2, useSyncExternalStore as useSyncExternalStore2 } from "react";

// srcts/react/module.tsx
import { Component } from "react";
import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import { jsx as jsx3 } from "react/jsx-runtime";

// srcts/components/status-dot.tsx
import { jsx as jsx4, jsxs as jsxs2 } from "react/jsx-runtime";
function StatusDot({ core, block, className = "" }) {
  const status = useStatus(core, block);
  const notified = useNotified(core, { block });
  const dot = statusDot(status, notified);
  if (dot === null) return null;
  return /* @__PURE__ */ jsxs2(TooltipTrigger2, { children: [
    /* @__PURE__ */ jsx4(Focusable2, { children: /* @__PURE__ */ jsx4(
      "span",
      {
        role: "img",
        "aria-label": dot.tooltip,
        "data-status": dot.status,
        "data-ring": dot.ring ? "" : void 0,
        className: `${DOT} ${dot.ring ? RING : FILLED} ${dot.tone} ${className}`
      }
    ) }),
    /* @__PURE__ */ jsx4(Tooltip2, { children: dot.tooltip })
  ] });
}
function statusDot(status, notifications) {
  if (status === void 0) return null;
  const reads = status.status !== "stale" && notifications.some(isOutputError) ? "failed" : status.status;
  return { status: reads, ...DOTS[reads] };
}
var DOTS = {
  stale: { ring: false, tone: "bc:text-muted-foreground", tooltip: "Inputs changed since this block last ran" },
  waiting: { ring: true, tone: "bc:text-warning", tooltip: "Waiting for a data input" },
  invalid: { ring: false, tone: "bc:text-warning", tooltip: "Set this block's inputs" },
  failed: { ring: false, tone: "bc:text-destructive", tooltip: "Evaluation failed" },
  ready: { ring: false, tone: "bc:text-success", tooltip: "Up to date" },
  unevaluated: { ring: true, tone: "bc:text-muted-foreground", tooltip: "Not evaluated yet" }
};
function isOutputError({ severity, source }) {
  if (severity !== "error") return false;
  if (source.kind === "r") return source.request.type === "output";
  return source.kind === "core" && source.code === "output_unanswered";
}
var DOT = "bc:inline-block bc:size-[8px] bc:shrink-0 bc:rounded-full bc:ring-2 bc:ring-card bc:outline-none bc:focus-visible:outline-2 bc:focus-visible:outline-offset-2 bc:focus-visible:outline-ring";
var FILLED = "bc:bg-current";
var RING = "bc:bg-card bc:inset-ring-[1.5px] bc:inset-ring-current";

// srcts/components/name-field.tsx
import { useRef as useRef3, useState as useState2 } from "react";
import { TextField } from "@blockr/ui";
import { jsx as jsx5 } from "react/jsx-runtime";
function NameField({ label, name, className, onSubmit, onDone }) {
  const [text, setText] = useState2(name);
  const [refused, setRefused] = useState2(false);
  const done = useRef3(false);
  function finish(submit, keyboard) {
    if (done.current) return;
    done.current = true;
    const trimmed = text.trim();
    if (submit && trimmed !== "" && trimmed !== name) onSubmit(trimmed);
    onDone(keyboard);
  }
  return /* @__PURE__ */ jsx5(
    TextField,
    {
      "aria-label": label,
      value: text,
      autoFocus: true,
      spellCheck: "false",
      className: className ?? "bc:min-w-40",
      isInvalid: refused,
      errorMessage: "A name cannot be empty.",
      onChange: (value) => {
        setText(value);
        if (value.trim() !== "") setRefused(false);
      },
      onFocus: (event) => {
        event.target.select();
      },
      onKeyDown: (event) => {
        if (event.key !== "Enter" && event.key !== "Escape") {
          event.continuePropagation();
          return;
        }
        if (event.nativeEvent.isComposing) return;
        event.preventDefault();
        if (event.key === "Escape") finish(false, true);
        else if (text.trim() === "") setRefused(true);
        else finish(true, true);
      },
      onBlur: () => {
        finish(true, false);
      }
    }
  );
}

// srcts/components/toasts.ts
import { ToastQueue } from "@blockr/ui";
var SHOWN_FOR = 5e3;
function createToasts(notifications, toasted) {
  const queue = new ToastQueue();
  const keys = /* @__PURE__ */ new Map();
  const gone = /* @__PURE__ */ new Set();
  function update() {
    const heard = notifications.get();
    const shown = new Set(heard.filter(toasted).map((notification) => notification.id));
    for (const [id, key] of keys) {
      if (shown.has(id)) continue;
      keys.delete(id);
      queue.close(key);
    }
    const holding = new Set(heard.map((notification) => notification.id));
    for (const id of gone) {
      if (!holding.has(id)) gone.delete(id);
    }
    for (const notification of heard) {
      const { id } = notification;
      if (!shown.has(id) || gone.has(id) || keys.has(id)) continue;
      const key = queue.add(notification, {
        timeout: notification.severity === "message" ? SHOWN_FOR : void 0,
        // A toast that faded or that the user closed, rather than one that the
        // store closed, which no longer has its key.
        onClose: () => {
          if (keys.get(id) !== key) return;
          keys.delete(id);
          gone.add(id);
        }
      });
      keys.set(id, key);
    }
  }
  const off = notifications.subscribe(() => {
    update();
  });
  update();
  return {
    queue,
    update,
    stop() {
      off();
    }
  };
}
function concerned(about, core, board) {
  if (about === void 0) return "Board";
  if ("option" in about) return `Board option "${core.options.registered().get(about.option)?.label ?? idText(about.option)}"`;
  if ("plugin" in about) return `Plugin "${core.plugins.appPlugins().get(about.plugin)?.name ?? idText(about.plugin)}"`;
  if ("stack" in about) return `Stack "${own(board.stacks, about.stack)?.name ?? about.stack}"`;
  const block = (id) => `"${own(board.blocks, id)?.name ?? id}"`;
  if ("block" in about) return `Block ${block(about.block)}`;
  const link = own(board.links, about.link);
  return link === void 0 ? `Link "${about.link}"` : `Link from ${block(link.from)} to ${block(link.to)}`;
}
function isReload(notification) {
  return notification.source.kind === "core" && notification.source.code === "page_reload_needed";
}
export {
  BlockIcon,
  NameField,
  NotificationList,
  StatusDot,
  concerned,
  createToasts,
  isReload
};
