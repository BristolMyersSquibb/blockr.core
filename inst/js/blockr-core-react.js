// srcts/react/hooks.ts
import { useCallback, useLayoutEffect, useMemo, useRef, useState, useSyncExternalStore } from "react";
import { bind, follow } from "@blockr/core/binding";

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
  listing as listing2,
  matchesSearch,
  matchesShortcut,
  onMac,
  own,
  pickFile,
  shortcutLabel
} from "@blockr/core/util";

// srcts/internal/data.ts
import { listing } from "@blockr/core/util";
function quoted(items) {
  return listing(items.map((item) => `"${item}"`));
}

// srcts/internal/ids.ts
import { idText, isIdRecord } from "@blockr/core/ids";
function idAttributes(of, x) {
  const pkg = of.replace(/\.[a-z_]+$/, ".package");
  return { [of]: x.id, ...x.package === null ? {} : { [pkg]: x.package } };
}

// srcts/react/hooks.ts
var snapshots = /* @__PURE__ */ new WeakMap();
function useOutput(host) {
  const subscribe = useCallback((notify) => host.on("output", notify), [host]);
  const read = useCallback(() => outputSnapshot(host), [host]);
  return useSyncExternalStore(subscribe, read);
}
function outputSnapshot(host) {
  const next = {
    output: host.output(),
    body: host.body(),
    params: host.params(),
    loading: host.loading(),
    error: host.error()
  };
  const last = snapshots.get(host);
  if (last !== void 0 && Object.keys(next).every((key) => last[key] === next[key])) {
    return last;
  }
  snapshots.set(host, next);
  return next;
}
function useValue(host, key, change) {
  const read = typeof key === "function" ? key : null;
  const name = typeof key === "function" ? null : key ?? "";
  const given = read === null || change === void 0 ? null : { read, change };
  const [value, setValue] = useState(() => held(host, name, { current: given }));
  const [error, setError] = useState(null);
  const binding = useRef(null);
  const functions = useRef(given);
  useLayoutEffect(() => {
    binding.current = start(host, name, functions, setValue, setError);
    return () => {
      const bound = binding.current;
      binding.current = null;
      bound?.release();
    };
  }, [host, name]);
  useLayoutEffect(() => {
    if (read === null || change === void 0) return;
    const last = functions.current;
    if (last !== null && last.read === read && last.change === change) return;
    const moved = last === null || !readAlike(last.read, read, host.state());
    if (moved) binding.current?.release();
    functions.current = { read, change };
    if (moved) binding.current = start(host, name, functions, setValue, setError);
  }, [read, change, host, name]);
  return useMemo(
    () => ({
      value,
      error,
      get: () => binding.current?.get() ?? held(host, name, functions),
      commit: (next) => binding.current?.commit(next) ?? Promise.resolve(false),
      unset: () => binding.current?.unset() ?? Promise.resolve(false),
      type: (next) => {
        binding.current?.type(next);
      },
      flush: () => {
        binding.current?.flush();
      }
    }),
    [value, error, host, name]
  );
}
function useRequest(host, name, options = {}) {
  const [answered, setAnswered] = useState({ answer: void 0, error: null, loading: true });
  const reads = JSON.stringify([options.args ?? {}, options.reads ?? null]);
  useLayoutEffect(() => {
    const [args, extra] = JSON.parse(reads);
    const followed = follow(host, name, {
      args: () => args,
      reads: () => extra,
      loading: () => {
        setAnswered((last) => last.loading ? last : { ...last, loading: true });
      },
      answer: (answer) => {
        setAnswered({ answer, error: null, loading: false });
      },
      failed: (failure) => {
        setAnswered((last) => ({ answer: last.answer, error: errorMessage(failure), loading: false }));
      }
    });
    return () => {
      followed.release();
    };
  }, [host, name, reads]);
  return answered;
}
function start(host, name, functions, show, refused) {
  const options = {
    settled: (error) => {
      refused(error === null ? null : errorMessage(error));
    },
    notifier: () => void 0
  };
  if ("option" in host) return bind(host, host.option, show, options);
  if (name !== null) return bind(host, name, show, options);
  return bind(
    host,
    (state) => functions.current?.read(state),
    (value, state) => functions.current?.change(value, state) ?? {},
    show,
    options
  );
}
function held(host, name, functions) {
  if ("option" in host) return host.value();
  return name === null ? functions.current?.read(host.state()) : own(host.state(), name);
}
function readAlike(a, b, state) {
  try {
    return jsonEqual(a(state), b(state));
  } catch {
    return false;
  }
}
function useBoard(core, select) {
  const subscribe = useCallback(
    (notify) => core.store.subscribe(() => {
      notify();
    }),
    [core]
  );
  const read = useMemo(() => {
    if (select === void 0) return () => core.store.board();
    let last;
    return () => {
      const board = core.store.board();
      if (last?.board !== board) {
        const value = select(board);
        last = { board, value: last !== void 0 && jsonEqual(last.value, value) ? last.value : value };
      }
      return last.value;
    };
  }, [core, select]);
  return useSyncExternalStore(subscribe, read);
}
function useHistory(core) {
  const subscribe = useCallback(
    (notify) => core.store.subscribe(() => {
      notify();
    }),
    [core]
  );
  const canUndo = useSyncExternalStore(subscribe, () => core.store.canUndo());
  const canRedo = useSyncExternalStore(subscribe, () => core.store.canRedo());
  return { canUndo, canRedo };
}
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

// srcts/react/edits.ts
function runCommand(core, target, args) {
  const running = isBatch(target) ? core.commands.run(target) : core.commands.run(target, args);
  return running.then(
    () => true,
    () => false
  );
}
function isBatch(target) {
  return Array.isArray(target);
}

// srcts/react/storage.ts
import { useEffect, useMemo as useMemo2, useRef as useRef2, useSyncExternalStore as useSyncExternalStore2 } from "react";
var KINDS = /* @__PURE__ */ new Set(["button", "menu", "status"]);
function storageControls(core) {
  const found = core.plugins.storage();
  if (found === void 0) return void 0;
  const { plugin, storage } = found;
  const shared = /* @__PURE__ */ new Set();
  try {
    const controls = distinct(storage.controls({ core, plugin }), shared);
    return { plugin, controls, sharedIds: [...shared] };
  } catch (error) {
    return { plugin, controls: [], failure: controlsFailure(core, plugin, error), sharedIds: [] };
  }
}
function useStorageControls(core) {
  const storage = core.plugins.storage();
  const followed = useMemo2(() => followStorage(core, storage), [core, storage]);
  const changes = useSyncExternalStore2(followed.subscribe, followed.snapshot);
  useBoard(core);
  const drawn = storage !== void 0 && changes instanceof Error ? { plugin: storage.plugin, controls: [], failure: changes, sharedIds: [] } : storageControls(core);
  const logged = useRef2({});
  useEffect(() => {
    const failure = drawn?.failure;
    const shared = drawn === void 0 || drawn.sharedIds.length === 0 ? void 0 : `Storage controls of one list of the plugin "${idText(drawn.plugin)}" share the ids ${quoted(drawn.sharedIds)}, so only the first of each draws.`;
    const last = logged.current;
    logged.current = { failure: failure?.message, shared };
    if (drawn === void 0) return;
    const attributes = idAttributes("blockr.plugin.class_id", drawn.plugin);
    if (failure !== void 0 && failure.message !== last.failure) core.log("blockr.core").error(failure, attributes);
    if (shared !== void 0 && shared !== last.shared) core.log("blockr.core").error(shared, attributes);
  });
  return drawn;
}
function buttonsFromControls(controls) {
  return controls.flatMap((control) => {
    if (control.kind === "button") return [control];
    if (control.kind === "menu") return buttonsFromControls(control.items);
    return [];
  });
}
async function runButton(core, button) {
  try {
    await button.run();
  } catch (error) {
    core.log("blockr.core").error(asError(error));
  }
}
function followStorage(core, found) {
  let changes = 0;
  let failure;
  return {
    subscribe: (changed) => {
      if (found?.storage.subscribe === void 0) return () => void 0;
      try {
        return found.storage.subscribe(() => {
          changes++;
          changed();
        });
      } catch (error) {
        failure = controlsFailure(core, found.plugin, error);
        return () => void 0;
      }
    },
    snapshot: () => failure ?? changes
  };
}
function controlsFailure(core, plugin, error) {
  const name = core.plugins.appPlugins().get(plugin)?.name ?? idText(plugin);
  return new Error(`The storage controls of the plugin "${name}" failed: ${errorMessage(error)}`, { cause: error });
}
function distinct(list, shared) {
  const seen = /* @__PURE__ */ new Set();
  const kept = [];
  for (const control of list) {
    if (!KINDS.has(control.kind)) continue;
    if (seen.has(control.id)) {
      shared.add(control.id);
      continue;
    }
    seen.add(control.id);
    kept.push(control.kind === "menu" ? { ...control, items: distinct(control.items, shared) } : control);
  }
  return kept;
}

// srcts/react/shortcuts.ts
var UNDO_SHORTCUTS = ["Mod+Z"];
var REDO_SHORTCUTS = ["Mod+Shift+Z", "Mod+Y"];
function bindShortcuts(doc, core, buttons) {
  function onKey(event) {
    if (event.defaultPrevented || editable(event.target)) return;
    const undo = UNDO_SHORTCUTS.some((shortcut) => matchesShortcut(shortcut, event));
    if (undo || REDO_SHORTCUTS.some((shortcut) => matchesShortcut(shortcut, event))) {
      event.preventDefault();
      try {
        if (undo) core.store.undo();
        else core.store.redo();
      } catch {
      }
      return;
    }
    const button = buttons().find(
      (b) => b.disabled !== true && b.shortcut !== void 0 && matchesShortcut(b.shortcut, event)
    );
    if (button === void 0) return;
    event.preventDefault();
    if (!event.repeat) void runButton(core, button);
  }
  doc.addEventListener("keydown", onKey);
  return () => {
    doc.removeEventListener("keydown", onKey);
  };
}
function editable(target) {
  if (!(target instanceof HTMLElement)) return false;
  return target.isContentEditable || ["INPUT", "TEXTAREA", "SELECT"].includes(target.tagName);
}

// srcts/react/module.tsx
import { Component } from "react";
import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import { jsx } from "react/jsx-runtime";
function reactModule(Draw) {
  return {
    render({ el, ...props }) {
      const root = createRoot(el);
      flushSync(() => {
        root.render(/* @__PURE__ */ jsx(Draw, { ...props }));
      });
      return () => {
        root.unmount();
      };
    }
  };
}
function outputRenderer(Draw) {
  function Renderer({ host }) {
    const now = useOutput(host);
    return /* @__PURE__ */ jsx("div", { className: "bc:flex bc:max-h-full bc:flex-col bc:gap-2 bc:font-sans", "aria-busy": now.loading, children: /* @__PURE__ */ jsx(Boundary, { host, output: now.output, children: /* @__PURE__ */ jsx("div", { className: `bc:flex bc:min-h-0 bc:flex-col ${now.loading ? "bc:opacity-60" : ""}`, children: /* @__PURE__ */ jsx(
      Draw,
      {
        output: now.output,
        body: now.body,
        params: now.params,
        loading: now.loading,
        error: now.error,
        host
      }
    ) }) }) });
  }
  return reactModule(Renderer);
}
var Boundary = class extends Component {
  state = { failed: false };
  // What withdraws the notification of the latest throw, while one holds.
  failure;
  static getDerivedStateFromError() {
    return { failed: true };
  }
  componentDidCatch(error) {
    this.props.host.log.error(asError(error));
    const before = this.failure;
    this.failure = this.props.host.notify({
      severity: "error",
      code: "render_failed",
      message: `The renderer failed to draw the output: ${errorMessage(error)}`
    });
    before?.();
  }
  // Another output draws the component again, but not the one that it threw
  // on, which may have come with the update in which it threw.
  componentDidUpdate(before, was) {
    if (this.state.failed) {
      if (was.failed && before.output !== this.props.output) this.setState({ failed: false });
    } else {
      this.withdrawFailure();
    }
  }
  componentWillUnmount() {
    this.withdrawFailure();
  }
  withdrawFailure() {
    const before = this.failure;
    this.failure = void 0;
    before?.();
  }
  render() {
    return this.state.failed ? null : this.props.children;
  }
};
export {
  REDO_SHORTCUTS,
  UNDO_SHORTCUTS,
  bindShortcuts,
  buttonsFromControls,
  outputRenderer,
  reactModule,
  runButton,
  runCommand,
  storageControls,
  useBoard,
  useHistory,
  useNotified,
  useOutput,
  useRequest,
  useStatus,
  useStorageControls,
  useValue
};
