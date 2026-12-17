var __defProp = Object.defineProperty;
var __getOwnPropNames = Object.getOwnPropertyNames;
var __esm = (fn, res, err) => function __init() {
  if (err) throw err[0];
  try {
    return fn && (res = (0, fn[__getOwnPropNames(fn)[0]])(fn = 0)), res;
  } catch (e) {
    throw err = [e], e;
  }
};
var __export = (target2, all) => {
  for (var name2 in all)
    __defProp(target2, name2, { get: all[name2], enumerable: true });
};

// srcts/util/shortcuts.ts
function matchesShortcut(text, event) {
  const shortcut = readShortcut(text);
  const key = event.key;
  if (shortcut === void 0 || typeof key !== "string" || key.toLowerCase() !== shortcut.key.toLowerCase()) {
    return false;
  }
  if (event.altKey !== shortcut.alt || event.shiftKey !== shortcut.shift) return false;
  if (shortcut.mod) return event.ctrlKey || event.metaKey;
  return event.ctrlKey === shortcut.ctrl && event.metaKey === shortcut.meta;
}
function ariaShortcuts(texts) {
  const given = texts === void 0 ? [] : typeof texts === "string" ? [texts] : texts;
  const written = given.flatMap((text) => {
    const shortcut = readShortcut(text);
    if (shortcut === void 0) return [];
    const rest = [...shortcut.alt ? ["Alt"] : [], ...shortcut.shift ? ["Shift"] : [], shortcut.key];
    const firsts = shortcut.mod ? [["Control"], ["Meta"]] : [[...shortcut.ctrl ? ["Control"] : [], ...shortcut.meta ? ["Meta"] : []]];
    return firsts.map((first) => [...first, ...rest].join("+"));
  });
  return written.length === 0 ? void 0 : written.join(" ");
}
function shortcutLabel(text, mac) {
  const shortcut = text === void 0 ? void 0 : readShortcut(text);
  if (shortcut === void 0) return void 0;
  const key = shortcut.key.length === 1 ? shortcut.key.toUpperCase() : shortcut.key;
  if (mac) {
    const glyphs = [
      ...shortcut.ctrl ? ["\u2303"] : [],
      ...shortcut.alt ? ["\u2325"] : [],
      ...shortcut.mod || shortcut.meta ? ["\u2318"] : [],
      ...shortcut.shift ? ["\u21E7"] : []
    ];
    return [...glyphs, key].join("");
  }
  const words = [
    ...shortcut.mod || shortcut.ctrl ? ["Ctrl"] : [],
    ...shortcut.alt ? ["Alt"] : [],
    ...shortcut.shift ? ["Shift"] : [],
    ...shortcut.meta ? ["Meta"] : []
  ];
  return [...words, key].join("+");
}
function onMac(win) {
  const nav = win.navigator;
  return /mac|iphone|ipad/i.test(nav.userAgentData?.platform ?? nav.platform);
}
function readShortcut(text) {
  const at = text.length < 2 ? -1 : text.lastIndexOf("+", text.length - 2);
  const key = text.slice(at + 1);
  const names = at < 0 ? [] : text.slice(0, at).toLowerCase().split("+");
  if (key === "" || new Set(names).size < names.length || !names.every((name2) => MODIFIERS.includes(name2))) {
    return void 0;
  }
  const has = (name2) => names.includes(name2);
  if (has("mod") && (has("ctrl") || has("meta"))) return void 0;
  return { key, mod: has("mod"), ctrl: has("ctrl"), alt: has("alt"), shift: has("shift"), meta: has("meta") };
}
var MODIFIERS;
var init_shortcuts = __esm({
  "srcts/util/shortcuts.ts"() {
    MODIFIERS = ["mod", "ctrl", "alt", "shift", "meta"];
  }
});

// srcts/util/index.ts
function own(record, key) {
  return Object.hasOwn(record, key) ? record[key] : void 0;
}
function errorMessage(error) {
  return error instanceof Error ? error.message : String(error);
}
function asError(error) {
  return error instanceof Error ? error : new Error(String(error));
}
function isObject(x) {
  return typeof x === "object" && x !== null && !Array.isArray(x);
}
function jsonEqual(a, b) {
  if (a === b) return true;
  if (Array.isArray(a)) {
    return Array.isArray(b) && a.length === b.length && a.every((x, i) => jsonEqual(x, b[i]));
  }
  if (isObject(a) && isObject(b)) {
    const keys = Object.keys(a);
    return keys.length === Object.keys(b).length && keys.every((key) => Object.hasOwn(b, key) && jsonEqual(a[key], b[key]));
  }
  return false;
}
function listing(items) {
  if (items.length <= 1) return items.join("");
  return `${items.slice(0, -1).join(", ")} and ${items.at(-1) ?? ""}`;
}
function asNumber(text) {
  const number = text.trim() === "" ? NaN : Number(text);
  return Number.isFinite(number) ? number : NaN;
}
function asLogical(text) {
  const trimmed = text.trim();
  if (["TRUE", "true", "True", "T"].includes(trimmed)) return true;
  if (["FALSE", "false", "False", "F"].includes(trimmed)) return false;
  return void 0;
}
function download(file, name2, doc = document) {
  const blob = typeof file === "string" ? new Blob([file], { type: "application/json" }) : file;
  const url = URL.createObjectURL(blob);
  const link = doc.createElement("a");
  link.href = url;
  link.download = name2;
  link.hidden = true;
  doc.body.append(link);
  link.click();
  link.remove();
  setTimeout(() => {
    URL.revokeObjectURL(url);
  }, 0);
}
function pickFile(doc = document) {
  return new Promise((resolve, reject) => {
    const input2 = doc.createElement("input");
    input2.type = "file";
    input2.accept = ".json,application/json";
    input2.hidden = true;
    input2.addEventListener(
      "change",
      () => {
        const file = input2.files?.[0];
        input2.remove();
        if (file === void 0) resolve(null);
        else file.text().then(resolve, reject);
      },
      { once: true }
    );
    input2.addEventListener(
      "cancel",
      () => {
        input2.remove();
        resolve(null);
      },
      { once: true }
    );
    doc.body.append(input2);
    input2.click();
  });
}
var init_util = __esm({
  "srcts/util/index.ts"() {
    init_shortcuts();
  }
});

// srcts/internal/data.ts
function without(record, keys) {
  if (!keys.some((key) => Object.hasOwn(record, key))) return record;
  return Object.fromEntries(
    Object.entries(record).filter(([key]) => !keys.includes(key))
  );
}
function frozenCopy(x) {
  return freeze(structuredClone(x));
}
function freeze(x) {
  if (typeof x === "object" && x !== null) {
    for (const value2 of Object.values(x)) freeze(value2);
    Object.freeze(x);
  }
  return x;
}
function quoted(items) {
  return listing(items.map((item2) => `"${item2}"`));
}
function isPackageName(name2) {
  return typeof name2 === "string" && name2 !== "";
}
var init_data = __esm({
  "srcts/internal/data.ts"() {
    init_util();
  }
});

// srcts/ids/index.ts
function idText(x) {
  return x.package === null ? x.id : `${x.id} of ${x.package}`;
}
function isIdRecord(x, nullable = false) {
  if (typeof x !== "object" || x === null || Array.isArray(x)) return false;
  const keys = Object.keys(x);
  if (keys.length !== 2 || !keys.includes("package") || !keys.includes("id")) return false;
  const { package: pkg, id: id2 } = x;
  return (pkg === null ? nullable : isPackageName(pkg)) && typeof id2 === "string" && id2 !== "";
}
var init_ids = __esm({
  "srcts/ids/index.ts"() {
    init_internal();
  }
});

// srcts/internal/interned.ts
function interned(pkg, id2) {
  if (pkg !== null && !isPackageName(pkg)) {
    throw new TypeError(`The package ${JSON.stringify(pkg)} is no non-empty string.`);
  }
  if (typeof id2 !== "string" || id2 === "") {
    throw new TypeError(`The id ${JSON.stringify(id2)} of ${pkg ?? "an app script"} is no non-empty string.`);
  }
  let ids2 = made.get(pkg);
  if (ids2 === void 0) {
    ids2 = /* @__PURE__ */ new Map();
    made.set(pkg, ids2);
  }
  let found = ids2.get(id2);
  if (found === void 0) {
    found = Object.freeze({ package: pkg, id: id2 });
    ids2.set(id2, found);
  }
  return found;
}
var made;
var init_interned = __esm({
  "srcts/internal/interned.ts"() {
    init_data();
    made = /* @__PURE__ */ new Map();
  }
});

// srcts/internal/ids.ts
function internedRecord(record) {
  return interned(record.package, record.id);
}
function idNumber(x) {
  let number = numbers.get(x);
  if (number === void 0) {
    number = numbers.size;
    numbers.set(x, number);
  }
  return number;
}
function nestedEntries(record) {
  return Object.entries(record).flatMap(
    ([pkg, byId]) => Object.entries(byId).map(([id2, value2]) => [interned(pkg, id2), value2])
  );
}
function nestedValue(record, id2) {
  const byId = Object.hasOwn(record, id2.package) ? record[id2.package] : void 0;
  return byId !== void 0 && Object.hasOwn(byId, id2.id) ? byId[id2.id] : void 0;
}
function nestedRecord(entries2) {
  const record = {};
  for (const [id2, value2] of entries2) {
    (record[id2.package] ??= {})[id2.id] = value2;
  }
  return record;
}
function idAttributes(of, x) {
  const pkg = of.replace(/\.[a-z_]+$/, ".package");
  return { [of]: x.id, ...x.package === null ? {} : { [pkg]: x.package } };
}
function givenPluginClassId(given, call2) {
  if (!isIdRecord(given)) {
    throw new TypeError(
      `${call2} names a plugin by the id of its class, as core.id("blockr.dag", "dag_plugin") gives it, not by ${JSON.stringify(given)}.`
    );
  }
  return interned(given.package, given.id);
}
function givenOptionId(given, call2) {
  if (!isIdRecord(given)) {
    throw new TypeError(
      `${call2} names a board option by its id, as core.id("blockr.core", "n_rows") gives it, not by ${JSON.stringify(given)}.`
    );
  }
  return interned(given.package, given.id);
}
function givenModuleId(given) {
  if (!isIdRecord(given)) {
    throw new TypeError(
      `Core loads a module that a package offers by its id, as core.id("blockr.core", "controls") gives it, not by ${JSON.stringify(given)}.`
    );
  }
  return interned(given.package, given.id);
}
var numbers;
var init_ids2 = __esm({
  "srcts/internal/ids.ts"() {
    init_ids();
    init_interned();
    numbers = /* @__PURE__ */ new Map();
  }
});

// srcts/internal/notification.ts
function givenNotifier(opts, call2) {
  if (opts?.notifier === void 0) return void 0;
  if (typeof opts.notifier !== "function") throw new TypeError(`The \`notifier\` of ${call2} is a function.`);
  return opts.notifier.bind(opts);
}
function sourceModule(object2, pkg, renderer) {
  return {
    object: object2,
    ...renderer === void 0 ? {} : { renderer },
    ...pkg === void 0 || pkg === null ? {} : { package: pkg }
  };
}
function coreNotification(code, severity, message, concerns = {}) {
  const { module } = concerns;
  const about = concerns.about ?? module?.object;
  return {
    severity,
    message,
    source: { kind: "core", code, ...module === void 0 ? {} : { module } },
    ...about === void 0 ? {} : { about }
  };
}
function isBoardObject(value2) {
  if (!isObject(value2)) return false;
  const keys = Object.keys(value2);
  const [kind] = keys;
  if (keys.length !== 1 || kind === void 0 || !KINDS.includes(kind)) return false;
  const id2 = value2[kind];
  if (kind === "plugin" || kind === "option") return isIdRecord(id2);
  return typeof id2 === "string" && id2 !== "";
}
function internedObject(object2) {
  if ("plugin" in object2) {
    const id2 = internedRecord(object2.plugin);
    return id2 === object2.plugin ? object2 : { ...object2, plugin: id2 };
  }
  if ("option" in object2) {
    const id2 = internedRecord(object2.option);
    return id2 === object2.option ? object2 : { ...object2, option: id2 };
  }
  return object2;
}
function objectIds(objects = []) {
  const ids2 = { blocks: /* @__PURE__ */ new Set(), links: /* @__PURE__ */ new Set(), stacks: /* @__PURE__ */ new Set(), options: /* @__PURE__ */ new Set(), plugins: /* @__PURE__ */ new Set() };
  for (const object2 of objects) addObject(ids2, object2);
  return ids2;
}
function addObject(ids2, object2) {
  if ("block" in object2) ids2.blocks.add(object2.block);
  else if ("link" in object2) ids2.links.add(object2.link);
  else if ("stack" in object2) ids2.stacks.add(object2.stack);
  else if ("option" in object2) ids2.options.add(object2.option);
  else ids2.plugins.add(object2.plugin);
}
function hasObject(ids2, object2) {
  if ("block" in object2) return ids2.blocks.has(object2.block);
  if ("link" in object2) return ids2.links.has(object2.link);
  if ("stack" in object2) return ids2.stacks.has(object2.stack);
  if ("option" in object2) return ids2.options.has(object2.option);
  return ids2.plugins.has(object2.plugin);
}
function holdsObject(board, object2, plugins2) {
  if ("block" in object2) return Object.hasOwn(board.blocks, object2.block);
  if ("link" in object2) return Object.hasOwn(board.links, object2.link);
  if ("stack" in object2) return Object.hasOwn(board.stacks, object2.stack);
  if ("option" in object2) return nestedValue(board.options, internedRecord(object2.option)) !== void 0;
  return plugins2.has(internedRecord(object2.plugin));
}
function checkRaised(notification) {
  const given = notification;
  if (!isObject(given)) {
    throw new TypeError(`A notification is an object, not ${JSON.stringify(given)}.`);
  }
  if (!SEVERITIES.includes(given.severity)) {
    throw new TypeError(
      `The severity of a notification is "message", "warning" or "error", not ${JSON.stringify(given.severity)}.`
    );
  }
  if (typeof given.message !== "string") {
    throw new TypeError(`The message of a notification is a string, not ${JSON.stringify(given.message)}.`);
  }
  if (typeof given.code !== "string" || given.code === "") {
    throw new TypeError(
      `The code of a notification is a non-empty string, as "render_failed", not ${JSON.stringify(given.code)}.`
    );
  }
  const { about } = given;
  if (about !== void 0 && about !== null && !isBoardObject(about)) {
    throw new TypeError(
      `A notification concerns one board object, as { block: "a" }: a block, a link, a stack, a board option or a plugin, or null for the board, not ${JSON.stringify(about)}.`
    );
  }
  return notification;
}
var raiseNothing, repliedNothing, notifyNothing, refusedNothing, SEVERITIES, KINDS;
var init_notification = __esm({
  "srcts/internal/notification.ts"() {
    init_ids2();
    init_util();
    raiseNothing = () => () => void 0;
    repliedNothing = () => void 0;
    notifyNothing = () => () => void 0;
    refusedNothing = () => void 0;
    SEVERITIES = ["message", "warning", "error"];
    KINDS = ["block", "link", "stack", "option", "plugin"];
  }
});

// srcts/internal/blocks.ts
function blockName(board, block) {
  return own(board.blocks, block)?.name ?? block;
}
function classInputs(board, registry, block) {
  const held4 = own(board.blocks, block);
  return (held4 === void 0 ? void 0 : registry.get(held4.registry_id)?.inputs) ?? [];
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
function byGroupAndName(a, b) {
  const last = (item2) => item2.category.toLowerCase() === UNCATEGORIZED ? 1 : 0;
  return last(a) - last(b) || a.category.localeCompare(b.category) || a.name.localeCompare(b.name);
}
var UNCATEGORIZED;
var init_blocks = __esm({
  "srcts/internal/blocks.ts"() {
    init_ids2();
    init_util();
    UNCATEGORIZED = "uncategorized";
  }
});

// srcts/internal/modules.ts
function loadedModule(load) {
  return {
    async render(args) {
      const module = await load();
      if (args.signal.aborted) return void 0;
      return module.render(args);
    }
  };
}
var init_modules = __esm({
  "srcts/internal/modules.ts"() {
  }
});

// srcts/internal/validate.ts
import { Validator } from "@cfworker/json-schema";
function compile(what, schema, fails = "fails its schema") {
  let validator;
  try {
    validator = new Validator(schema, schemaDraft(schema), false);
  } catch (error) {
    throw new Error(`The schema of ${what} cannot be read: ${errorMessage(error)}`, {
      cause: error
    });
  }
  return (value2) => {
    const result = validator.validate(value2);
    return result.valid ? [] : describe(result.errors, fails);
  };
}
function schemaDraft(schema) {
  const declared = typeof schema.$schema === "string" ? schema.$schema : "";
  if (declared.includes("draft-04")) return "4";
  if (declared.includes("draft-07")) return "7";
  if (declared.includes("2019-09")) return "2019-09";
  return "2020-12";
}
function describe(errors, fails) {
  return errors.filter((error) => !wrappers.has(error.keyword)).map((error) => {
    const at = error.instanceLocation.replace(/^#/, "");
    return `${fails}${at === "" ? "" : ` at ${at}`}: ${error.error}`;
  });
}
var wrappers;
var init_validate = __esm({
  "srcts/internal/validate.ts"() {
    init_util();
    wrappers = /* @__PURE__ */ new Set([
      "properties",
      "items",
      "prefixItems",
      "additionalItems",
      "$ref",
      "$dynamicRef",
      "$recursiveRef",
      "allOf",
      "false"
    ]);
  }
});

// srcts/internal/index.ts
var init_internal = __esm({
  "srcts/internal/index.ts"() {
    init_util();
    init_data();
    init_ids2();
    init_interned();
    init_notification();
    init_blocks();
    init_modules();
    init_validate();
  }
});

// srcts/log/line.ts
function writingLog(pkg, write2) {
  const line = (level, message, attributes) => {
    const error = level === "error" && message instanceof Error ? message : void 0;
    write2({
      level,
      message: error === void 0 ? String(message) : error.message,
      package: pkg,
      ...error === void 0 ? {} : { error },
      attributes: isObject(attributes) ? { ...attributes } : {},
      time: Date.now()
    });
  };
  return Object.freeze({
    error(message, attributes) {
      line("error", message, attributes);
    },
    warn(message, attributes) {
      line("warn", message, attributes);
    },
    info(message, attributes) {
      line("info", message, attributes);
    },
    debug(message, attributes) {
      line("debug", message, attributes);
    },
    trace(message, attributes) {
      line("trace", message, attributes);
    }
  });
}
var init_line = __esm({
  "srcts/log/line.ts"() {
    init_internal();
  }
});

// srcts/log/log.ts
function reaches(level, lowest) {
  return THRESHOLDS.indexOf(level) <= THRESHOLDS.indexOf(lowest);
}
function write(line, at = replaced.length - 1) {
  const test = replaced[at];
  if (test !== void 0) {
    test.logger(line);
    if (test.passOn) write(line, at - 1);
  } else if (logging === void 0) {
    held.push(line);
  } else if (reaches(line.level, logging.lowest)) {
    logging.logger(line);
  }
}
function setLogging(lowest, logger) {
  logging = { lowest, logger };
  awaited = false;
  const lines = held;
  held = [];
  for (const line of lines) write(line);
}
function awaitLogger() {
  awaited = true;
}
function fallBack() {
  if (logging === void 0 && !awaited) setLogging("info", consoleLogger);
}
function createLog(pkg) {
  return writingLog(pkg, write);
}
function consoleWriter(level) {
  switch (level) {
    case "error":
      return (...data) => {
        console.error(...data);
      };
    case "warn":
      return (...data) => {
        console.warn(...data);
      };
    case "info":
      return (...data) => {
        console.info(...data);
      };
    case "debug":
    case "trace":
      return (...data) => {
        console.debug(...data);
      };
  }
}
function replaceLogger(logger, passOn = false) {
  const entry = { logger, passOn };
  replaced.push(entry);
  return () => {
    const at = replaced.lastIndexOf(entry);
    if (at >= 0) replaced.splice(at, 1);
  };
}
var THRESHOLDS, logging, awaited, held, replaced, log, consoleLogger;
var init_log = __esm({
  "srcts/log/log.ts"() {
    init_line();
    THRESHOLDS = ["fatal", "error", "warn", "info", "debug", "trace"];
    awaited = false;
    held = [];
    replaced = [];
    log = /* @__PURE__ */ createLog("blockr.core");
    consoleLogger = (line) => {
      const write2 = consoleWriter(line.level);
      const prefix = line.package === null ? void 0 : `[${line.package}]`;
      if (line.error === void 0) {
        write2("%s", prefix === void 0 ? line.message : `${prefix} ${line.message}`);
      } else if (prefix === void 0) {
        write2(line.error);
      } else {
        write2("%s", prefix, line.error);
      }
    };
  }
});

// srcts/log/settings.ts
function logSettings(values, base) {
  const lowest = logLevel(values.logLevel);
  const endpoint = values.otelClientEndpoint === void 0 ? void 0 : collectorUrl(values.otelClientEndpoint, "v1/logs", base);
  const logger = values.logger;
  if (logger !== void 0 && (typeof logger !== "string" || !LOGGERS.includes(logger))) {
    throw new TypeError(`The blockr option logger is ${JSON.stringify(logger)}, where it takes "console", "otel" or "condition".`);
  }
  if (logger === "otel" && endpoint === void 0) {
    throw new Error(
      'The blockr option logger is "otel", but the blockr option otel_client_endpoint names no collector to send the log records of the client to.'
    );
  }
  const sends = logger === "otel" || logger === void 0 && endpoint !== void 0;
  return sends && endpoint !== void 0 ? { lowest, url: endpoint } : { lowest };
}
function logLevel(value2) {
  if (value2 === void 0) return "info";
  const named5 = typeof value2 === "string" && value2 !== "" ? THRESHOLDS.filter((level2) => level2.startsWith(value2)) : [];
  const [level] = named5;
  if (named5.length === 1 && level !== void 0) return level;
  throw new TypeError(
    `The blockr option log_level is ${JSON.stringify(value2)}, where it takes "fatal", "error", "warn", "info", "debug" or "trace".`
  );
}
function collectorUrl(value2, path, base) {
  let url;
  try {
    url = typeof value2 === "string" && value2 !== "" ? new URL(value2, base) : void 0;
  } catch {
    url = void 0;
  }
  if (url === void 0 || url.protocol !== "http:" && url.protocol !== "https:") {
    throw new TypeError(
      `The blockr option otel_client_endpoint is ${JSON.stringify(value2)}, where it takes the URL of an OpenTelemetry collector, over HTTP or HTTPS.`
    );
  }
  url.pathname = `${url.pathname.replace(/\/$/, "")}/${path}`;
  return url.href;
}
function serviceName(value2) {
  if (value2 === void 0) return "blockr";
  if (typeof value2 !== "string" || value2 === "") {
    throw new TypeError(
      `The blockr option otel_client_service_name is ${JSON.stringify(value2)}, where it takes the name of a service, as a string that is not empty.`
    );
  }
  return value2;
}
function setUpLogging(settings, serviceName2, sessionId, load) {
  const { lowest, url } = settings;
  if (url === void 0) {
    setLogging(lowest, consoleLogger);
    return;
  }
  awaitLogger();
  void (async () => {
    let logger;
    try {
      logger = (await load()).otelLogger({ url, serviceName: serviceName2, sessionId });
    } catch (error) {
      setLogging(lowest, consoleLogger);
      log.error(
        new Error(`Core could not set up its OpenTelemetry logger, so the page writes its log lines to the console: ${errorMessage(error)}`, {
          cause: error
        })
      );
      return;
    }
    setLogging(lowest, logger);
  })();
}
var LOGGERS;
var init_settings = __esm({
  "srcts/log/settings.ts"() {
    init_internal();
    init_log();
    LOGGERS = ["console", "otel", "condition"];
  }
});

// srcts/log/index.ts
var init_log2 = __esm({
  "srcts/log/index.ts"() {
    init_log();
    init_line();
    init_settings();
  }
});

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
    withUpstream: (ids2) => closure(ids2, upstream),
    withDownstream: (ids2) => closure(ids2, downstream),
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
function closure(ids2, steps2) {
  const reached = /* @__PURE__ */ new Set();
  const todo = [...ids2].filter((id2) => steps2.has(id2));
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
  const left2 = new Map(blocks.map((id2) => [id2, sources.get(id2)?.length ?? 0]));
  const order = blocks.filter((id2) => left2.get(id2) === 0);
  for (const id2 of order) {
    for (const next of targets.get(id2) ?? []) {
      const count3 = (left2.get(next) ?? 0) - 1;
      left2.set(next, count3);
      if (count3 === 0) order.push(next);
    }
  }
  const placed2 = new Set(order);
  return [...order, ...blocks.filter((id2) => !placed2.has(id2))];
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
var init_graph = __esm({
  "srcts/graph/graph.ts"() {
  }
});

// srcts/graph/index.ts
var init_graph2 = __esm({
  "srcts/graph/index.ts"() {
    init_graph();
  }
});

// srcts/trace/trace.ts
import { context, isSpanContextValid, SpanStatusCode, trace } from "@opentelemetry/api";
function tracer() {
  return trace.getTracer(SCOPE);
}
function traceparent(span) {
  if (!span.isRecording()) return void 0;
  const { traceId, spanId, traceFlags } = span.spanContext();
  if (!isSpanContextValid({ traceId, spanId, traceFlags })) return void 0;
  return `00-${traceId}-${spanId}-${(traceFlags & 255).toString(16).padStart(2, "0")}`;
}
function keepContext() {
  const kept = context.active();
  return (fn) => context.with(kept, fn);
}
function activeSpanContext() {
  const span = trace.getActiveSpan();
  if (span?.isRecording() !== true) return void 0;
  const spanContext = span.spanContext();
  return isSpanContextValid(spanContext) ? spanContext : void 0;
}
function failSpan(span, error) {
  const failure = asError(error);
  span.recordException(failure);
  span.setStatus({ code: SpanStatusCode.ERROR, message: failure.message });
}
var SCOPE;
var init_trace = __esm({
  "srcts/trace/trace.ts"() {
    init_internal();
    SCOPE = "blockr.core";
  }
});

// srcts/trace/steps.ts
import { context as context2, trace as trace2 } from "@opentelemetry/api";
function steps(name2, start3 = performance.now(), parent = context2.active()) {
  const taken = [];
  let recorded = false;
  return {
    async step(stepName, fn) {
      const step2 = { name: stepName, start: performance.now() };
      taken.push(step2);
      try {
        return await fn();
      } catch (error) {
        step2.error = error;
        throw error;
      } finally {
        step2.end = performance.now();
      }
    },
    noted(stepName, stepStart, end) {
      taken.push({ name: stepName, start: stepStart, end });
    },
    record(ready, failure) {
      if (recorded) return;
      recorded = true;
      const end = performance.now();
      const write2 = () => {
        const whole = tracer().startSpan(name2, { startTime: start3 }, parent);
        const inside = trace2.setSpan(parent, whole);
        for (const step2 of taken) {
          const span = tracer().startSpan(step2.name, { startTime: step2.start }, inside);
          if (step2.error !== void 0) failSpan(span, step2.error);
          span.end(step2.end ?? end);
        }
        if (failure !== void 0) failSpan(whole, failure);
        whole.end(end);
      };
      void ready.then(write2, write2);
    }
  };
}
var init_steps = __esm({
  "srcts/trace/steps.ts"() {
    init_trace();
  }
});

// srcts/trace/settings.ts
function tracesUrl(otelClientEndpoint, base) {
  return otelClientEndpoint === void 0 ? void 0 : collectorUrl(otelClientEndpoint, "v1/traces", base);
}
async function setUpTracing(url, serviceName2, sessionId, load) {
  if (url === void 0) return;
  try {
    (await load()).otelTracing({ url, serviceName: serviceName2, sessionId });
  } catch (error) {
    log.error(
      new Error(`Core could not set up its OpenTelemetry tracing, so the page records no spans: ${errorMessage(error)}`, {
        cause: error
      })
    );
  }
}
var init_settings2 = __esm({
  "srcts/trace/settings.ts"() {
    init_log2();
    init_internal();
  }
});

// srcts/trace/index.ts
var init_trace2 = __esm({
  "srcts/trace/index.ts"() {
    init_trace();
    init_steps();
    init_settings2();
  }
});

// srcts/protocol/client.ts
import { context as context3, SpanKind, SpanStatusCode as SpanStatusCode2 } from "@opentelemetry/api";
function sameMajor(a, b) {
  return a.split(".")[0] === b.split(".")[0];
}
function createClient(transport, options) {
  let next = 0;
  let state2 = "none";
  let stopped;
  let shared = /* @__PURE__ */ new Set();
  const waiting2 = /* @__PURE__ */ new Map();
  let held4 = [];
  const sending = /* @__PURE__ */ new Set();
  let ends2 = 0;
  function mint2() {
    next += 1;
    return String(next);
  }
  function dispatch(outbound) {
    const plain = outbound.filter((entry) => entry.call?.body === void 0);
    if (plain.length > 0) {
      transmit(plain, /* @__PURE__ */ new Map());
    }
    for (const entry of outbound) {
      if (entry.call?.body !== void 0) {
        transmit([entry], /* @__PURE__ */ new Map([[entry.call.id, entry.call.body]]));
      }
    }
  }
  function transmit(outbound, bodies) {
    const calls = outbound.flatMap((entry) => entry.call ?? []);
    for (const call2 of calls) {
      waiting2.set(call2.id, call2);
    }
    const sent2 = transport.send(
      outbound.map((entry) => entry.message),
      bodies
    ).then(
      () => {
        for (const call2 of calls) {
          call2.sent = true;
          if (call2.aborted) cancel(call2);
        }
      },
      (error) => {
        for (const call2 of calls) {
          if (waiting2.get(call2.id) === call2) {
            waiting2.delete(call2.id);
            call2.settle({ error: asError(error) });
          }
        }
      }
    );
    if (bodies.size > 0) {
      sending.add(sent2);
      void sent2.finally(() => sending.delete(sent2));
    }
  }
  function cancel(call2) {
    if (waiting2.get(call2.id) !== call2 || !shared.has("cancel")) return;
    quietly(transport.send([{ kind: "cancel", request: call2.id }], /* @__PURE__ */ new Map()));
  }
  function abort(entry, call2) {
    const index = held4.indexOf(entry);
    if (index >= 0) {
      held4.splice(index, 1);
      call2.settle(cancelled(call2.id));
    } else if (call2.sent) {
      cancel(call2);
    } else {
      call2.aborted = true;
    }
  }
  function queue(entry) {
    if (stopped !== void 0) {
      entry.call?.settle({ error: stopped });
    } else if (state2 === "ready") {
      dispatch([entry]);
    } else {
      held4.push(entry);
    }
  }
  function end() {
    state2 = "none";
    shared = /* @__PURE__ */ new Set();
    ends2 += 1;
    const lost = [...waiting2.values()];
    waiting2.clear();
    for (const call2 of lost) {
      call2.settle({ error: new SessionEndedError(call2.id) });
    }
  }
  function stop(theirs, ours) {
    stopped = new Error(
      `R speaks version ${theirs} of the wire protocol, where the client speaks ${ours}, so the client sends R nothing.`
    );
    end();
    const lost = held4;
    held4 = [];
    for (const { call: call2 } of lost) {
      call2?.settle({ error: stopped });
    }
  }
  function sendHello() {
    const named5 = options.hello();
    const id2 = mint2();
    const call2 = {
      id: id2,
      body: void 0,
      progress: void 0,
      sent: false,
      aborted: false,
      settle(result) {
        if ("error" in result) {
          if (!(result.error instanceof SessionEndedError)) log.error(asError(result.error));
          return;
        }
        const { reply } = result;
        if (reply.status === "ok" && "capabilities" in reply) {
          if (sameMajor(reply.protocol, named5.protocol)) {
            const theirs = new Set(reply.capabilities);
            shared = new Set(named5.capabilities.filter((c) => theirs.has(c)));
            state2 = "ready";
            const outbound = held4;
            held4 = [];
            dispatch(outbound);
          } else {
            stop(reply.protocol, named5.protocol);
          }
        }
        guard(() => {
          options.session(reply);
        });
      }
    };
    transmit([{ message: { ...named5, id: id2, kind: "hello" }, call: call2 }], /* @__PURE__ */ new Map());
  }
  transport.listen({
    started() {
      if (stopped !== void 0) return;
      end();
      state2 = "started";
      sendHello();
    },
    ended() {
      end();
    },
    received(item2, body) {
      const call2 = waiting2.get(item2.id);
      if (call2 === void 0) return;
      if (!("status" in item2)) {
        const note = item2.progress;
        guard(() => {
          call2.progress?.(note);
        });
        return;
      }
      waiting2.delete(item2.id);
      if (body === null) {
        call2.settle({ reply: item2, body: null });
      } else {
        body.then(
          (blob) => {
            call2.settle({ reply: item2, body: blob });
          },
          (error) => {
            call2.settle({ error: asError(error) });
          }
        );
      }
    }
  });
  return {
    request(request, { body, progress, signal: signal5, span: spanned } = {}) {
      const id2 = mint2();
      const span = requestSpan(request, spanned);
      const parent = span === void 0 ? void 0 : traceparent(span);
      const message = {
        ...request,
        id: id2,
        ...parent === void 0 ? {} : { traceparent: parent },
        ...body === void 0 ? {} : { body: announce(body) }
      };
      return new Promise((resolve, reject) => {
        const onAbort2 = () => {
          abort(entry, call2);
        };
        const call2 = {
          id: id2,
          body,
          progress,
          sent: false,
          aborted: false,
          settle(result) {
            signal5?.removeEventListener("abort", onAbort2);
            if (span !== void 0) endRequestSpan(span, result);
            if ("error" in result) {
              reject(result.error);
            } else {
              resolve(result);
            }
          }
        };
        const entry = { message, call: call2 };
        if (signal5?.aborted === true) {
          call2.settle(cancelled(id2));
          return;
        }
        signal5?.addEventListener("abort", onAbort2, { once: true });
        queue(entry);
      });
    },
    forget(blocks) {
      queue({ message: { kind: "forget", blocks } });
    },
    capabilities: () => shared,
    hello() {
      if (stopped !== void 0) return;
      const runs = state2 !== "none";
      const lost = held4;
      held4 = [];
      end();
      for (const { call: call2 } of lost) {
        call2?.settle({ error: new SessionEndedError(call2.id) });
      }
      if (!runs) return;
      state2 = "started";
      if (sending.size === 0) {
        sendHello();
        return;
      }
      const at = ends2;
      void Promise.allSettled([...sending]).then(() => {
        if (ends2 === at) sendHello();
      });
    }
  };
}
function requestSpan(request, given = {}) {
  const named5 = spanName(request);
  if (named5 === void 0) return void 0;
  return tracer().startSpan(
    named5,
    {
      kind: SpanKind.CLIENT,
      attributes: { ...requestAttributes(request), ...given.attributes },
      links: [...given.links ?? []]
    },
    given.parent ?? context3.active()
  );
}
function spanName(request) {
  switch (request.kind) {
    case "evaluate":
    case "output":
      return request.kind;
    case "request":
      return `request ${request.name ?? ""}`;
    default:
      return void 0;
  }
}
function requestAttributes(request) {
  switch (request.kind) {
    case "evaluate":
      return {
        "blockr.block.id": request.block,
        "blockr.block.revision": request.revision,
        ...idAttributes("blockr.block.registry_id", request.recipe.registry_id)
      };
    case "output":
      return { "blockr.block.id": request.block, "blockr.block.revision": request.revision };
    case "request": {
      const named5 = { "blockr.request.type": request.type, "blockr.request.name": request.name };
      switch (request.type) {
        case "block_class":
          return { ...named5, "blockr.block.id": request.block, ...idAttributes("blockr.block.registry_id", request.registry_id) };
        case "option":
          return { ...named5, ...idAttributes("blockr.option.id", request.option) };
        case "plugin":
          return { ...named5, ...idAttributes("blockr.plugin.class_id", request.plugin) };
        case "output_class":
          return { ...named5, "blockr.block.id": request.output.block, "blockr.block.revision": request.output.revision };
        case "renderer":
          return {
            ...named5,
            "blockr.block.id": request.output.block,
            "blockr.block.revision": request.output.revision,
            ...idAttributes("blockr.renderer.id", request.renderer)
          };
      }
      break;
    }
    default:
      break;
  }
  return {};
}
function endRequestSpan(span, result) {
  if ("error" in result) {
    failSpan(span, result.error);
  } else {
    span.setAttribute("blockr.reply.status", result.reply.status);
    if (result.reply.status === "error") {
      const conditions = "conditions" in result.reply ? result.reply.conditions : [];
      const message = conditions.find((condition) => condition.severity === "error")?.message;
      span.setStatus({ code: SpanStatusCode2.ERROR, ...message === void 0 ? {} : { message } });
    }
  }
  span.end();
}
function announce(body) {
  const type = body.type === "" ? "application/octet-stream" : body.type;
  return body instanceof File ? { type, name: body.name } : { type };
}
function cancelled(id2) {
  return { reply: { id: id2, status: "cancelled" }, body: null };
}
function guard(fn) {
  try {
    fn();
  } catch (error) {
    log.error(asError(error));
  }
}
function quietly(sent2) {
  sent2.catch(() => void 0);
}
var SessionEndedError;
var init_client = __esm({
  "srcts/protocol/client.ts"() {
    init_log2();
    init_trace2();
    init_internal();
    SessionEndedError = class extends Error {
      constructor(id2) {
        super(`The session ended before R replied to request ${id2}.`);
        this.name = "SessionEndedError";
      }
    };
  }
});

// srcts/protocol/reply.ts
function blockRegistry(reply) {
  const list = reply.block_registry;
  let map = registries.get(list);
  if (map === void 0) {
    map = new Map(list.map((entry) => [interned(entry.package, entry.id), entry]));
    registries.set(list, map);
  }
  return map;
}
function appPlugins(reply) {
  const list = reply.plugins;
  let map = plugins.get(list);
  if (map === void 0) {
    map = new Map(list.map((entry) => [interned(entry.package, entry.id), entry]));
    plugins.set(list, map);
  }
  return map;
}
var registries, plugins;
var init_reply = __esm({
  "srcts/protocol/reply.ts"() {
    init_internal();
    registries = /* @__PURE__ */ new WeakMap();
    plugins = /* @__PURE__ */ new WeakMap();
  }
});

// srcts/protocol/messages.ts
var PROTOCOL_VERSION;
var init_messages = __esm({
  "srcts/protocol/messages.ts"() {
    PROTOCOL_VERSION = "1.0";
  }
});

// srcts/protocol/index.ts
var init_protocol = __esm({
  "srcts/protocol/index.ts"() {
    init_client();
    init_reply();
    init_messages();
  }
});

// srcts/store/words.ts
var adjectives, animals;
var init_words = __esm({
  "srcts/store/words.ts"() {
    adjectives = [
      "ablaze",
      "able",
      "acid",
      "acidic",
      "active",
      "actual",
      "added",
      "adept",
      "adored",
      "adroit",
      "aerial",
      "agile",
      "agreed",
      "airy",
      "alert",
      "alive",
      "allied",
      "almond",
      "amber",
      "ample",
      "amused",
      "apt",
      "arcane",
      "arctic",
      "ardent",
      "arid",
      "artful",
      "arty",
      "ash",
      "astral",
      "astute",
      "atomic",
      "auburn",
      "avian",
      "awake",
      "aware",
      "azure",
      "balmy",
      "basic",
      "beachy",
      "beige",
      "benign",
      "beryl",
      "best",
      "big",
      "binary",
      "bionic",
      "black",
      "blithe",
      "blocky",
      "blond",
      "blowy",
      "blue",
      "bold",
      "bonny",
      "boreal",
      "bouncy",
      "brainy",
      "brass",
      "brave",
      "breezy",
      "brick",
      "brief",
      "bright",
      "briny",
      "brisk",
      "broad",
      "bronze",
      "brown",
      "bubbly",
      "bumpy",
      "bushy",
      "busy",
      "calm",
      "candid",
      "carbon",
      "caring",
      "catchy",
      "cerise",
      "chalky",
      "chatty",
      "cheeky",
      "cheery",
      "chewy",
      "chic",
      "chief",
      "chilly",
      "choral",
      "chosen",
      "chummy",
      "chunky",
      "citric",
      "civic",
      "civil",
      "classy",
      "clay",
      "clean",
      "clever",
      "cloudy",
      "cocoa",
      "cold",
      "comfy",
      "comic",
      "common",
      "cool",
      "copper",
      "coral",
      "cosmic",
      "cotton",
      "covert",
      "coy",
      "cozy",
      "crafty",
      "craggy",
      "cream",
      "creamy",
      "crispy",
      "cubic",
      "cuddly",
      "curly",
      "curved",
      "cushy",
      "cute",
      "cyan",
      "dainty",
      "dapper",
      "daring",
      "dark",
      "dear",
      "decent",
      "deep",
      "deft",
      "demure",
      "denim",
      "dense",
      "dewy",
      "divine",
      "diving",
      "docile",
      "dogged",
      "dotted",
      "dovish",
      "downy",
      "dreamy",
      "dressy",
      "droll",
      "dry",
      "dusky",
      "dusty",
      "eager",
      "earthy",
      "easy",
      "ebony",
      "edgy",
      "edible",
      "elated",
      "elder",
      "elfin",
      "elite",
      "elvish",
      "equal",
      "even",
      "exact",
      "exotic",
      "expert",
      "extra",
      "fab",
      "fabled",
      "fair",
      "famed",
      "famous",
      "fancy",
      "far",
      "fast",
      "feisty",
      "ferny",
      "fierce",
      "fiery",
      "final",
      "fine",
      "firm",
      "first",
      "fit",
      "fixed",
      "fizzy",
      "flashy",
      "flat",
      "flax",
      "fleecy",
      "flinty",
      "floaty",
      "floppy",
      "floral",
      "fluent",
      "fluffy",
      "fluid",
      "flying",
      "foamy",
      "foggy",
      "fond",
      "forest",
      "formal",
      "frank",
      "free",
      "fresh",
      "frilly",
      "frisky",
      "frizzy",
      "frosty",
      "frothy",
      "frozen",
      "frugal",
      "fruity",
      "full",
      "fun",
      "funny",
      "furry",
      "future",
      "fuzzy",
      "garnet",
      "gauzy",
      "gem",
      "genial",
      "genius",
      "gentle",
      "giant",
      "giddy",
      "gifted",
      "giggly",
      "glad",
      "glass",
      "glassy",
      "glazed",
      "global",
      "glossy",
      "gnarly",
      "gold",
      "golden",
      "good",
      "goodly",
      "goofy",
      "gothic",
      "grainy",
      "grand",
      "grassy",
      "great",
      "green",
      "grey",
      "groovy",
      "grown",
      "gutsy",
      "handy",
      "happy",
      "hasty",
      "hazy",
      "heavy",
      "herbal",
      "herby",
      "heroic",
      "hidden",
      "high",
      "hilly",
      "hip",
      "hollow",
      "homey",
      "honest",
      "huge",
      "humane",
      "humble",
      "humid",
      "hungry",
      "iced",
      "iconic",
      "icy",
      "ideal",
      "idle",
      "immune",
      "impish",
      "indigo",
      "indoor",
      "inky",
      "inland",
      "inner",
      "intact",
      "ionic",
      "ironic",
      "ivory",
      "jade",
      "jagged",
      "jaunty",
      "jazzy",
      "jet",
      "jewel",
      "jolly",
      "jovial",
      "joyful",
      "joyous",
      "juicy",
      "jumpy",
      "junior",
      "just",
      "keen",
      "key",
      "khaki",
      "kind",
      "kindly",
      "kingly",
      "knotty",
      "known",
      "lace",
      "lacy",
      "lapis",
      "large",
      "lavish",
      "lawful",
      "leafy",
      "lean",
      "legal",
      "lemon",
      "lemony",
      "level",
      "light",
      "liked",
      "lilac",
      "lime",
      "limpid",
      "linear",
      "linen",
      "little",
      "live",
      "lively",
      "living",
      "local",
      "long",
      "loved",
      "lovely",
      "loving",
      "low",
      "lowkey",
      "loyal",
      "lucid",
      "lucky",
      "lunar",
      "lupine",
      "lush",
      "magic",
      "main",
      "maize",
      "major",
      "marble",
      "marine",
      "maroon",
      "marshy",
      "mauve",
      "medium",
      "meek",
      "mega",
      "mellow",
      "merry",
      "metal",
      "mica",
      "mid",
      "middle",
      "mighty",
      "mild",
      "milky",
      "mini",
      "minor",
      "minute",
      "misty",
      "mobile",
      "modern",
      "modest",
      "modish",
      "mossy",
      "moving",
      "mutual",
      "myrtle",
      "narrow",
      "naval",
      "navy",
      "near",
      "nearby",
      "neat",
      "neon",
      "new",
      "newsy",
      "next",
      "nice",
      "nickel",
      "nifty",
      "nimble",
      "noble",
      "noir",
      "normal",
      "novel",
      "nylon",
      "oblong",
      "ochre",
      "olive",
      "onyx",
      "opal",
      "open",
      "optic",
      "orange",
      "ornate",
      "outer",
      "oval",
      "paper",
      "papery",
      "peach",
      "peachy",
      "pearl",
      "pearly",
      "pebbly",
      "peppy",
      "perky",
      "pine",
      "pink",
      "placid",
      "plaid",
      "plain",
      "plucky",
      "plush",
      "poetic",
      "polar",
      "polite",
      "postal",
      "potent",
      "pretty",
      "prim",
      "prime",
      "proper",
      "proud",
      "public",
      "pure",
      "purple",
      "quaint",
      "quartz",
      "quick",
      "rainy",
      "random",
      "rapid",
      "rapt",
      "rare",
      "ready",
      "real",
      "recent",
      "red",
      "reedy",
      "regal",
      "rich",
      "right",
      "ripe",
      "ritzy",
      "robust",
      "rocky",
      "roomy",
      "rosy",
      "round",
      "royal",
      "rubber",
      "ruby",
      "runic",
      "rural",
      "russet",
      "rust",
      "rustic",
      "safe",
      "saline",
      "salmon",
      "salted",
      "salty",
      "sand",
      "sandy",
      "sane",
      "sassy",
      "satin",
      "satiny",
      "savvy",
      "secret",
      "secure",
      "sedate",
      "select",
      "sepia",
      "serene",
      "shaded",
      "shaggy",
      "shared",
      "sharp",
      "sheer",
      "shiny",
      "short",
      "shrewd",
      "shy",
      "sienna",
      "silk",
      "silken",
      "silky",
      "silly",
      "silver",
      "simple",
      "single",
      "slate",
      "sleepy",
      "slick",
      "slight",
      "slow",
      "sly",
      "small",
      "smart",
      "smoky",
      "smooth",
      "snappy",
      "snazzy",
      "snowy",
      "snug",
      "soapy",
      "social",
      "soft",
      "solar",
      "sole",
      "solemn",
      "solid",
      "sonic",
      "sound",
      "spare",
      "sparse",
      "speedy",
      "spicy",
      "spiky",
      "spiny",
      "sporty",
      "square",
      "stable",
      "starry",
      "static",
      "steamy",
      "steel",
      "steep",
      "still",
      "stoic",
      "stone",
      "stony",
      "stormy",
      "stout",
      "strict",
      "stripy",
      "strong",
      "suave",
      "subtle",
      "sudden",
      "sudsy",
      "suede",
      "sugar",
      "sugary",
      "sunlit",
      "sunny",
      "super",
      "superb",
      "sure",
      "sweet",
      "swift",
      "swirly",
      "tall",
      "tame",
      "tamed",
      "tan",
      "tangy",
      "tasty",
      "taupe",
      "taut",
      "teal",
      "techy",
      "tender",
      "thick",
      "thin",
      "thorny",
      "tidal",
      "tidy",
      "timely",
      "timid",
      "tin",
      "tinted",
      "tiny",
      "topaz",
      "tough",
      "toy",
      "trendy",
      "tricky",
      "tweed",
      "tweedy",
      "twill",
      "undyed",
      "unique",
      "united",
      "unlit",
      "upbeat",
      "upper",
      "urban",
      "urbane",
      "usable",
      "useful",
      "usual",
      "valid",
      "valued",
      "varied",
      "vast",
      "vellum",
      "velour",
      "velvet",
      "vernal",
      "vinyl",
      "violet",
      "vital",
      "vivid",
      "wacky",
      "warm",
      "wavy",
      "wax",
      "waxy",
      "wee",
      "well",
      "wheat",
      "white",
      "wide",
      "wild",
      "windy",
      "winged",
      "wintry",
      "wise",
      "wispy",
      "witty",
      "wood",
      "wooded",
      "wooden",
      "woodsy",
      "woody",
      "wool",
      "woolly",
      "worthy",
      "yellow",
      "young",
      "yummy",
      "zany",
      "zippy",
      "zircon"
    ];
    animals = [
      "addax",
      "adder",
      "agouti",
      "alpaca",
      "anole",
      "ant",
      "ape",
      "auk",
      "avocet",
      "baboon",
      "badger",
      "bass",
      "bat",
      "beagle",
      "bear",
      "beaver",
      "bee",
      "beetle",
      "bilby",
      "bird",
      "bison",
      "boa",
      "boar",
      "bobcat",
      "bongo",
      "bonobo",
      "borzoi",
      "bream",
      "bronco",
      "buck",
      "budgie",
      "bug",
      "bull",
      "bunny",
      "burro",
      "caiman",
      "calf",
      "camel",
      "canary",
      "carp",
      "cat",
      "cicada",
      "civet",
      "clam",
      "coati",
      "cobra",
      "cod",
      "collie",
      "colt",
      "conch",
      "condor",
      "coot",
      "cow",
      "coyote",
      "coypu",
      "crab",
      "crane",
      "crow",
      "cub",
      "cuckoo",
      "curlew",
      "cygnet",
      "deer",
      "degu",
      "dikdik",
      "dingo",
      "dipper",
      "dodo",
      "doe",
      "dog",
      "donkey",
      "dove",
      "drake",
      "drongo",
      "duck",
      "dugong",
      "dunlin",
      "eagle",
      "eel",
      "egret",
      "eider",
      "eland",
      "elk",
      "emu",
      "ermine",
      "ewe",
      "falcon",
      "fawn",
      "ferret",
      "finch",
      "fish",
      "fly",
      "foal",
      "fossa",
      "fowl",
      "fox",
      "frog",
      "fulmar",
      "galago",
      "galah",
      "gander",
      "gannet",
      "gaur",
      "gecko",
      "gelada",
      "genet",
      "gerbil",
      "gibbon",
      "gnu",
      "goat",
      "godwit",
      "goose",
      "gopher",
      "grebe",
      "grouse",
      "gull",
      "guppy",
      "hake",
      "hare",
      "hawk",
      "hen",
      "heron",
      "hog",
      "hoopoe",
      "hornet",
      "horse",
      "hound",
      "husky",
      "hyena",
      "ibex",
      "ibis",
      "iguana",
      "impala",
      "jackal",
      "jaguar",
      "jay",
      "jerboa",
      "joey",
      "junco",
      "kakapo",
      "kite",
      "kitten",
      "kiwi",
      "koala",
      "koi",
      "krill",
      "kudu",
      "lamb",
      "langur",
      "lark",
      "lemur",
      "liger",
      "limpet",
      "lion",
      "lizard",
      "llama",
      "loon",
      "loris",
      "lynx",
      "macaw",
      "magpie",
      "mamba",
      "manta",
      "mantis",
      "mare",
      "marlin",
      "marmot",
      "marten",
      "martin",
      "mayfly",
      "merlin",
      "mink",
      "minnow",
      "mole",
      "monkey",
      "moose",
      "moray",
      "morpho",
      "moth",
      "mouse",
      "mule",
      "mullet",
      "muskox",
      "mussel",
      "myna",
      "nene",
      "newt",
      "numbat",
      "nutria",
      "nyala",
      "ocelot",
      "okapi",
      "orca",
      "oriole",
      "oryx",
      "osprey",
      "otter",
      "owl",
      "ox",
      "oyster",
      "paca",
      "panda",
      "parrot",
      "perch",
      "phoebe",
      "pig",
      "pigeon",
      "piglet",
      "pika",
      "pike",
      "pipit",
      "plover",
      "pony",
      "poodle",
      "possum",
      "prawn",
      "puffer",
      "puffin",
      "pug",
      "puma",
      "puppy",
      "python",
      "quagga",
      "quail",
      "quokka",
      "quoll",
      "rabbit",
      "ram",
      "raven",
      "ray",
      "rhea",
      "rhino",
      "robin",
      "rook",
      "sable",
      "saiga",
      "salmon",
      "scarab",
      "seal",
      "serval",
      "shark",
      "sheep",
      "shrew",
      "shrike",
      "shrimp",
      "siskin",
      "skink",
      "skua",
      "skunk",
      "sloth",
      "snail",
      "snake",
      "snipe",
      "spider",
      "squid",
      "stag",
      "steed",
      "steer",
      "stilt",
      "stoat",
      "stork",
      "swan",
      "swift",
      "takin",
      "tapir",
      "teal",
      "tenrec",
      "tern",
      "thrush",
      "tiger",
      "toad",
      "topi",
      "toucan",
      "towhee",
      "trout",
      "tuna",
      "turaco",
      "turkey",
      "turtle",
      "urchin",
      "vervet",
      "vicuna",
      "viper",
      "vole",
      "walrus",
      "wasp",
      "weasel",
      "whale",
      "wisent",
      "wolf",
      "wombat",
      "wrasse",
      "wren",
      "yak",
      "zebra",
      "zebu"
    ];
  }
});

// srcts/store/ids.ts
function isRandId(value2) {
  return typeof value2 === "string" && RAND_IDS.includes(value2);
}
function asRandId(randId) {
  if (randId === void 0) return "adjective_animal";
  if (isRandId(randId)) return randId;
  throw new RangeError(`The blockr option rand_id is ${JSON.stringify(randId)}, where it takes one of ${quoted(RAND_IDS)}.`);
}
function isId(id2) {
  return typeof id2 === "string" && id2 !== "" && !/^\d+$/.test(id2);
}
function mintId(taken, randId = "adjective_animal") {
  const draw = draws[randId];
  for (let i = 0; i < 100; i++) {
    const id3 = draw();
    if (isId(id3) && !taken(id3)) return id3;
  }
  const id2 = draw();
  let n = 2;
  while (taken(`${id2}_${String(n)}`)) n++;
  return `${id2}_${String(n)}`;
}
function randomInt(n) {
  return Math.floor(Math.random() * n);
}
function pick(words) {
  return words[randomInt(words.length)] ?? "";
}
function pickTwo(words) {
  const i = randomInt(words.length);
  let j = randomInt(words.length - 1);
  if (j >= i) j++;
  return [words[i] ?? "", words[j] ?? ""];
}
function randomLetters(n) {
  return Array.from({ length: n }, () => String.fromCharCode(97 + randomInt(26))).join("");
}
function randomBytes(n) {
  return Array.from({ length: n }, () => randomInt(256));
}
function hex(bytes) {
  return bytes.map((byte) => byte.toString(16).padStart(2, "0")).join("");
}
function randomUuid() {
  const bytes = randomBytes(16);
  bytes[6] = (bytes[6] ?? 0) & 15 | 64;
  bytes[8] = (bytes[8] ?? 0) & 63 | 128;
  const text = hex(bytes);
  return [text.slice(0, 8), text.slice(8, 12), text.slice(12, 16), text.slice(16, 20), text.slice(20)].join("-");
}
var RAND_IDS, draws;
var init_ids3 = __esm({
  "srcts/store/ids.ts"() {
    init_internal();
    init_words();
    RAND_IDS = [
      "adjective_animal",
      "adjective_adjective_animal",
      "letters_6",
      "letters_8",
      "letters_12",
      "bytes_4",
      "bytes_8",
      "uuid"
    ];
    draws = {
      adjective_animal: () => `${pick(adjectives)}_${pick(animals)}`,
      adjective_adjective_animal: () => {
        const [first, second] = pickTwo(adjectives);
        return `${first}_${second}_${pick(animals)}`;
      },
      letters_6: () => randomLetters(6),
      letters_8: () => randomLetters(8),
      letters_12: () => randomLetters(12),
      bytes_4: () => hex(randomBytes(4)),
      bytes_8: () => hex(randomBytes(8)),
      uuid: randomUuid
    };
  }
});

// srcts/store/check.ts
function stateFailures(entry, state2) {
  let validate = validators.get(entry);
  if (validate === void 0) {
    validate = compile(`the state of the block class "${idText(entry)}"`, entry.schema);
    validators.set(entry, validate);
  }
  return validate(state2);
}
function check(board, registry, registrations, changed) {
  const failures = [];
  if (!isId(board.id)) {
    failures.push(`The board's id "${board.id}" is empty or made of digits alone.`);
  }
  if (typeof board.name !== "string") {
    failures.push("The board's name is no string.");
  }
  checkBlocks(board, registry, registrations, changed, failures);
  checkLinks(board, registry, changed, failures);
  checkStacks(board, changed, failures);
  checkValues(board, registrations, changed, failures);
  checkPlugins(board, registrations, changed, failures);
  return failures;
}
function ids(what, record, failures) {
  for (const id2 of Object.keys(record)) {
    if (!isId(id2)) failures.push(`The ${what} id "${id2}" is empty or made of digits alone.`);
  }
}
function checkBlocks(board, registry, registrations, changed, failures) {
  ids("block", board.blocks, failures);
  for (const [id2, block] of Object.entries(board.blocks)) {
    if (changed !== void 0 && !changed.blocks.has(id2)) continue;
    const fields = shape(block, {
      registry_id: "registry id",
      state: "object",
      name: "string",
      locked: "boolean or null"
    });
    if (fields.length > 0) {
      failures.push(`The block "${id2}" ${fields.join(", ")}.`);
      continue;
    }
    const entry = registry.get(internedRecord(block.registry_id));
    if (entry === void 0) {
      failures.push(
        `The block "${id2}" is of the class "${idText(block.registry_id)}", which the block registry lacks.`
      );
      continue;
    }
    for (const failure of stateFailures(entry, block.state)) {
      failures.push(`The state of the block "${id2}" ${failure}`);
    }
  }
}
function checkLinks(board, registry, changed, failures) {
  ids("link", board.links, failures);
  const fed = /* @__PURE__ */ new Map();
  for (const [id2, link] of Object.entries(board.links)) {
    if (changed === void 0 || changed.links.has(id2)) {
      const fields = shape(link, { from: "string", to: "string", input: "string" });
      if (fields.length > 0) {
        failures.push(`The link "${id2}" ${fields.join(", ")}.`);
        continue;
      }
    }
    const from = own(board.blocks, link.from);
    const to = own(board.blocks, link.to);
    if (from === void 0) {
      failures.push(`The link "${id2}" comes from block "${link.from}", which the board lacks.`);
    }
    if (to === void 0) {
      failures.push(`The link "${id2}" goes to block "${link.to}", which the board lacks.`);
      continue;
    }
    const inputs = isIdRecord(to.registry_id, true) ? registry.get(internedRecord(to.registry_id))?.inputs : void 0;
    if (inputs === void 0 || inputs.includes("...")) continue;
    if (!inputs.includes(link.input)) {
      failures.push(
        `The link "${id2}" feeds the input "${link.input}" of block "${link.to}", whose class has no such input.`
      );
      continue;
    }
    const into = fed.get(link.to) ?? /* @__PURE__ */ new Map();
    into.set(link.input, [...into.get(link.input) ?? [], id2]);
    fed.set(link.to, into);
  }
  for (const [to, into] of fed) {
    for (const [input2, links] of into) {
      if (links.length < 2) continue;
      failures.push(
        `The input "${input2}" of block "${to}" takes the links ${quoted(links)}, where it takes one.`
      );
    }
  }
  const cycle = createGraph(board).cycle();
  if (cycle !== void 0) {
    failures.push(`The links form a cycle through the blocks ${quoted(cycle)}.`);
  }
}
function checkStacks(board, changed, failures) {
  ids("stack", board.stacks, failures);
  const holder = /* @__PURE__ */ new Map();
  for (const [id2, stack] of Object.entries(board.stacks)) {
    if (changed === void 0 || changed.stacks.has(id2)) {
      const fields = shape(stack, { name: "string", blocks: "array", color: "string or null" });
      if (fields.length > 0) {
        failures.push(`The stack "${id2}" ${fields.join(", ")}.`);
        continue;
      }
      if (stack.color !== null && !hexColor.test(stack.color)) {
        failures.push(
          `The stack "${id2}" has the colour "${stack.color}", which is no hex colour of six digits, such as "#66c2a5".`
        );
      }
    }
    for (const block of stack.blocks) {
      if (own(board.blocks, block) === void 0) {
        failures.push(`The stack "${id2}" holds block "${block}", which the board lacks.`);
        continue;
      }
      const other = holder.get(block);
      if (other === id2) {
        failures.push(`The stack "${id2}" holds block "${block}" twice.`);
      } else if (other !== void 0) {
        failures.push(`The block "${block}" sits in the stacks "${other}" and "${id2}", where it sits in one.`);
      }
      holder.set(block, id2);
    }
  }
}
function checkValues(board, registrations, changed, failures) {
  for (const [pkg, byId] of Object.entries(board.options)) {
    if (!isPackageName(pkg) || !isObject(byId)) {
      failures.push(`The board holds board option values under "${pkg}", where it holds an object by the ids of the board options of a package.`);
      continue;
    }
    for (const [name2, value2] of Object.entries(byId)) {
      if (name2 === "") {
        failures.push(`The board holds a value of a board option of ${pkg} under an empty id.`);
        continue;
      }
      const id2 = interned(pkg, name2);
      if (changed !== void 0 && !changed.options.has(id2)) continue;
      const option = registrations.option(id2);
      if (option === void 0) {
        failures.push(`The board holds a value of the board option "${idText(id2)}", which no package registered.`);
        continue;
      }
      for (const failure of option.validate(value2)) {
        failures.push(`The value of the board option "${idText(id2)}" ${failure}`);
      }
    }
  }
}
function checkPlugins(board, registrations, changed, failures) {
  for (const [pkg, byId] of Object.entries(board.plugins)) {
    if (!isPackageName(pkg) || !isObject(byId)) {
      failures.push(`The board holds the state of plugins under "${pkg}", where it holds an object by the ids of the classes of a package.`);
      continue;
    }
    for (const [cls, state2] of Object.entries(byId)) {
      if (cls === "") {
        failures.push(`The board holds the state of a plugin of ${pkg} under an empty id.`);
        continue;
      }
      const id2 = interned(pkg, cls);
      if (changed !== void 0 && !changed.plugins.has(id2)) continue;
      const registered = registrations.plugin(id2);
      if (registered === void 0) {
        failures.push(`The board holds the state of a plugin of the class "${idText(id2)}", which no package registered.`);
        continue;
      }
      if (registered.validate === void 0) {
        failures.push(`The board holds the state of a plugin of the class "${idText(id2)}", which keeps none.`);
        continue;
      }
      for (const failure of registered.validate(state2)) {
        failures.push(`The state of the plugin "${idText(id2)}" ${failure}`);
      }
    }
  }
}
function shape(value2, fields) {
  if (!isObject(value2)) return ["is no object"];
  const problems = [];
  for (const [field, kind] of Object.entries(fields)) {
    if (!fits(value2[field], kind)) problems.push(`has no ${kind} as its ${field}`);
  }
  for (const field of Object.keys(value2)) {
    if (!Object.hasOwn(fields, field)) problems.push(`holds "${field}", which core does not keep`);
  }
  return problems;
}
function fits(x, kind) {
  switch (kind) {
    case "array":
      return Array.isArray(x);
    case "object":
      return isObject(x);
    case "string or null":
      return x === null || typeof x === "string";
    case "boolean or null":
      return x === null || typeof x === "boolean";
    case "string":
      return typeof x === "string";
    case "registry id":
      return isIdRecord(x, true);
  }
}
var HEX_COLOR, hexColor, validators;
var init_check = __esm({
  "srcts/store/check.ts"() {
    init_graph2();
    init_internal();
    init_ids3();
    HEX_COLOR = "^#[0-9a-fA-F]{6}$";
    hexColor = new RegExp(HEX_COLOR);
    validators = /* @__PURE__ */ new WeakMap();
  }
});

// srcts/store/patch.ts
function segmentsFromPath(path) {
  if (!path.startsWith("/")) return void 0;
  const segments = path.slice(1).split("/");
  if (segments.some((segment) => /~(?![01])/.test(segment))) return void 0;
  return segments.map((segment) => segment.replaceAll("~1", "/").replaceAll("~0", "~"));
}
function pluginClassFromPath(path) {
  const [boardProperty, pkg, cls] = segmentsFromPath(path) ?? [];
  if (boardProperty !== "plugins" || pkg === void 0 || !isPackageName(pkg) || cls === void 0 || cls === "") {
    return void 0;
  }
  return interned(pkg, cls);
}
function pathFromSegments(segments) {
  return segments.map((segment) => `/${segment.replaceAll("~", "~0").replaceAll("/", "~1")}`).join("");
}
function overlap(a, b, board) {
  let at = board;
  for (const [i, segment] of a.slice(0, b.length).entries()) {
    if (Array.isArray(at) || segment !== b[i]) return false;
    at = isObject(at) ? own(at, segment) : void 0;
  }
  return true;
}
function malformed(patch2) {
  if (!isObject(patch2)) return ["is no object"];
  const problems = [];
  const { op, path, edit } = patch2;
  if (op !== "add" && op !== "remove" && op !== "replace") {
    problems.push(`has the op ${JSON.stringify(op)}, where it takes "add", "remove" or "replace"`);
  }
  if (typeof path !== "string" || segmentsFromPath(path) === void 0) {
    problems.push(`has the path ${JSON.stringify(path)}, which is no JSON Pointer below the board's root`);
  }
  if ((op === "add" || op === "replace") && patch2.value === void 0) {
    problems.push("has no value");
  }
  if (edit !== void 0 && (typeof edit !== "number" || !Number.isInteger(edit))) {
    problems.push(`has the edit id ${JSON.stringify(edit)}, which is no whole number`);
  }
  for (const field of Object.keys(patch2)) {
    if (!["op", "path", "value", "edit"].includes(field)) {
      problems.push(`holds "${field}", which a patch does not keep`);
    }
  }
  return problems;
}
function applyPatch(board, patch2, segments, place) {
  const result = step(board, segments, patch2, [], place);
  if (typeof result === "string") return { failure: result };
  return { ...result, next: result.next };
}
function step(at, segments, patch2, done, place) {
  const [segment = "", ...rest] = segments;
  if (Array.isArray(at)) {
    const items = at;
    const last = rest.length === 0;
    const index = last && segment === "-" && patch2.op === "add" ? items.length : arrayIndex(segment);
    const bound = last && patch2.op === "add" ? items.length : items.length - 1;
    if (index === void 0 || index > bound) {
      return `finds no element "${segment}" in the array at "${pathFromSegments(done)}"`;
    }
    const here2 = pathFromSegments([...done, String(index)]);
    if (!last) {
      const inner = step(items[index], rest, patch2, [...done, String(index)], place);
      if (typeof inner === "string") return inner;
      if (inner.next === items[index]) return { ...inner, next: at };
      return { ...inner, next: spliced(items, index, 1, inner.next) };
    }
    const old2 = items[index];
    switch (patch2.op) {
      case "add":
        return {
          next: spliced(items, index, 0, patch2.value),
          inverse: { op: "remove", path: here2 }
        };
      case "remove":
        return {
          next: spliced(items, index, 1),
          inverse: { op: "add", path: here2, value: old2 }
        };
      case "replace":
        if (jsonEqual(old2, patch2.value)) return { next: at, inverse: void 0 };
        return {
          next: spliced(items, index, 1, patch2.value),
          inverse: { op: "replace", path: here2, value: old2 }
        };
    }
  }
  if (!isObject(at)) {
    return `finds neither an object nor an array at "${pathFromSegments(done)}"`;
  }
  const has = Object.hasOwn(at, segment);
  const old = has ? at[segment] : void 0;
  const here = pathFromSegments([...done, segment]);
  if (rest.length > 0) {
    if (!has) return `finds no "${segment}" in "${pathFromSegments(done)}"`;
    const inner = step(old, rest, patch2, [...done, segment], place);
    if (typeof inner === "string") return inner;
    if (inner.next === old) return { ...inner, next: at };
    return { ...inner, next: { ...at, [segment]: inner.next } };
  }
  switch (patch2.op) {
    case "add":
    case "replace":
      if (!has && patch2.op === "replace") return `finds no "${segment}" in "${pathFromSegments(done)}" to replace`;
      if (!has) {
        return { next: inserted(at, segment, patch2.value, place), inverse: { op: "remove", path: here } };
      }
      if (jsonEqual(old, patch2.value)) return { next: at, inverse: void 0 };
      return {
        next: { ...at, [segment]: patch2.value },
        inverse: { op: "replace", path: here, value: old }
      };
    case "remove": {
      if (!has) return `finds no "${segment}" in "${pathFromSegments(done)}" to remove`;
      const members = Object.keys(at);
      return {
        next: without(at, [segment]),
        inverse: { op: "add", path: here, value: old },
        place: members[members.indexOf(segment) + 1] ?? null
      };
    }
  }
}
function inserted(record, key, value2, before) {
  if (typeof before !== "string" || !Object.hasOwn(record, before)) {
    return { ...record, [key]: value2 };
  }
  const members = Object.entries(record);
  members.splice(members.findIndex(([name2]) => name2 === before), 0, [key, value2]);
  return Object.fromEntries(members);
}
function spliced(items, index, count3, ...added) {
  const copy = [...items];
  copy.splice(index, count3, ...added);
  return copy;
}
function arrayIndex(segment) {
  return /^(0|[1-9]\d*)$/.test(segment) ? Number(segment) : void 0;
}
var init_patch = __esm({
  "srcts/store/patch.ts"() {
    init_internal();
  }
});

// srcts/store/commit.ts
function target(of) {
  return "block" in of ? of.block : interned(of.plugin.package, of.plugin.id);
}
function commit(board, delta, places = {}) {
  const failures = [];
  const targets = /* @__PURE__ */ new Set();
  const blocks = collection(
    (id2) => `block "${id2}"`,
    board.blocks,
    internedBlocks(delta.blocks),
    (old, mod, id2) => modifyBlock(old, mod, id2, failures),
    places.blocks,
    void 0,
    failures
  );
  for (const id2 of blocks.touched) targets.add(target({ block: id2 }));
  const links = collection(
    (id2) => `link "${id2}"`,
    board.links,
    delta.links,
    modifyFields,
    places.links,
    delta.links?.before,
    failures
  );
  const stacks = collection(
    (id2) => `stack "${id2}"`,
    board.stacks,
    delta.stacks,
    modifyFields,
    places.stacks,
    void 0,
    failures
  );
  const options = optionValues(board.options, delta.options, failures);
  let next = {
    ...board,
    name: delta.name ?? board.name,
    blocks: blocks.next,
    links: links.next,
    stacks: stacks.next,
    options: options.next
  };
  const patched = patch(next, delta.patches ?? [], places.patches ?? {}, failures);
  for (const plugin of patched.plugins) targets.add(target({ plugin }));
  next = patched.board;
  if (failures.length > 0) return { failures };
  const inverse = {
    ...empty(blocks.inverse) ? {} : { blocks: blocks.inverse },
    ...empty(links.inverse) ? {} : { links: links.inverse },
    ...empty(stacks.inverse) ? {} : { stacks: stacks.inverse },
    ...delta.name === void 0 || delta.name === board.name ? {} : { name: board.name },
    ...patched.inverse.length === 0 ? {} : { patches: patched.inverse }
  };
  return {
    board: next,
    inverse: {
      delta: inverse,
      places: {
        blocks: blocks.places,
        links: links.places,
        stacks: stacks.places,
        patches: patched.places
      }
    },
    changed: {
      blocks: new Set(blocks.changed),
      links: new Set(links.changed),
      stacks: new Set(stacks.changed),
      options: options.changed,
      plugins: patched.plugins,
      targets
    }
  };
}
function patch(board, patches2, placed2, failures) {
  let next = board;
  const inverse = [];
  const places = {};
  const plugins2 = /* @__PURE__ */ new Set();
  for (const [i, given] of patches2.entries()) {
    const name2 = `The patch ${String(i + 1)}`;
    const problems = malformed(given);
    if (problems.length > 0) {
      failures.push(`${name2} ${problems.join(", ")}.`);
      continue;
    }
    const segments = segmentsFromPath(given.path) ?? [];
    const misplaced2 = outside(segments, given.op);
    if (misplaced2 !== void 0) {
      failures.push(`${name2}, ${given.op} at "${given.path}", ${misplaced2}.`);
      continue;
    }
    const place = given.op === "add" ? own(placed2, given.path) : void 0;
    const applied = applyPatch(next, given, segments, place);
    if ("failure" in applied) {
      failures.push(`${name2}, ${given.op} at "${given.path}", ${applied.failure}.`);
      continue;
    }
    next = applied.next;
    if (applied.inverse === void 0) continue;
    inverse.unshift(applied.inverse);
    if (applied.place !== void 0) places[applied.inverse.path] = applied.place;
    plugins2.add(interned(segments[1] ?? "", segments[2] ?? ""));
  }
  return { board: next, inverse, places, plugins: plugins2 };
}
function internedBlocks(part) {
  if (part?.add === void 0) return part;
  const given = Object.entries(part.add);
  const entries2 = given.map(([id2, block]) => {
    const held4 = block;
    if (!isObject(held4) || !isIdRecord(held4.registry_id, true)) return [id2, block];
    const registryId2 = internedRecord(held4.registry_id);
    return registryId2 === block.registry_id ? [id2, block] : [id2, { ...block, registry_id: registryId2 }];
  });
  const same2 = entries2.every(([, block], i) => block === given[i]?.[1]);
  return same2 ? part : { ...part, add: Object.fromEntries(entries2) };
}
function outside(segments, op) {
  const [boardProperty, pkg, cls] = segments;
  if (boardProperty !== "plugins") return `changes "${boardProperty ?? ""}", where a patch changes the state of the board's plugins alone`;
  if (pkg === void 0) return "changes the board's plugins as a whole, where a patch changes the state of one plugin";
  if (!isPackageName(pkg)) return "names a package by an empty name";
  if (cls === void 0) return `changes the plugins of ${pkg} as a whole, where a patch changes the state of one plugin`;
  if (cls === "") return `names a plugin of ${pkg} by an empty id`;
  if (segments.length === 3 && op !== "replace") {
    return `${op === "add" ? "adds" : "removes"} what the board holds for the plugin "${idText(interned(pkg, cls))}", where a patch changes a plugin's state alone, since the app sets the plugins that run`;
  }
  return void 0;
}
function collection(name2, current2, part, modify, places, before, failures) {
  if (part === void 0) {
    return { next: current2, inverse: {}, places: {}, changed: [], touched: [] };
  }
  const order = Object.keys(current2);
  const removed = /* @__PURE__ */ new Set();
  for (const id2 of part.rm ?? []) {
    if (Object.hasOwn(current2, id2)) removed.add(id2);
    else failures.push(`The board holds no ${name2(id2)} to remove.`);
  }
  const readd = {};
  const readdPlaces = {};
  for (const id2 of removed) {
    readd[id2] = current2[id2];
    const after = order.slice(order.indexOf(id2) + 1);
    readdPlaces[id2] = after.find((other) => !removed.has(other)) ?? null;
  }
  const kept = order.filter((id2) => !removed.has(id2)).map((id2) => [id2, current2[id2]]);
  const keptSuccessor = (named5) => named5 === null ? null : removed.has(named5) ? own(readdPlaces, named5) ?? null : named5;
  const moves2 = [];
  for (const [id2, named5] of Object.entries(before ?? {})) {
    if (Object.hasOwn(part.add ?? {}, id2)) continue;
    const at = kept.findIndex(([other]) => other === id2);
    const entry = kept[at];
    if (entry === void 0) {
      failures.push(`The board holds no ${name2(id2)} to move.`);
      continue;
    }
    const to = keptSuccessor(named5);
    const was = kept[at + 1]?.[0] ?? null;
    if (to === was || to === id2) continue;
    if (to !== null && !kept.some(([other]) => other === to)) {
      failures.push(`The board holds no ${name2(to)} for ${name2(id2)} to go before.`);
      continue;
    }
    kept.splice(at, 1);
    if (to === null) kept.push(entry);
    else kept.splice(kept.findIndex(([other]) => other === to), 0, entry);
    moves2.unshift([id2, was]);
  }
  const added = [];
  for (const [id2, value2] of Object.entries(part.add ?? {})) {
    if (kept.some(([other]) => other === id2)) {
      failures.push(`The board holds ${name2(id2)} already.`);
      continue;
    }
    const named5 = own(before ?? {}, id2);
    const successor = named5 === void 0 ? own(places ?? {}, id2) ?? null : keptSuccessor(named5);
    const at = successor === null ? -1 : kept.findIndex(([other]) => other === successor);
    if (at < 0 && successor !== null && named5 !== void 0) {
      failures.push(
        `The board holds no ${name2(successor)} for ${name2(id2)} to go before.`
      );
      continue;
    }
    if (at < 0) kept.push([id2, value2]);
    else kept.splice(at, 0, [id2, value2]);
    added.push(id2);
  }
  const remod = {};
  const modded = [];
  for (const [id2, mod] of Object.entries(part.mod ?? {})) {
    const at = kept.findIndex(([other]) => other === id2);
    const entry = kept[at];
    if (entry === void 0) {
      failures.push(`The board holds no ${name2(id2)} to change.`);
      continue;
    }
    const { value: value2, inverse } = modify(entry[1], mod, id2);
    if (Object.keys(inverse).length === 0) continue;
    kept[at] = [id2, value2];
    if (!added.includes(id2)) remod[id2] = inverse;
    modded.push(id2);
  }
  return {
    next: Object.fromEntries(kept),
    inverse: {
      ...added.length === 0 ? {} : { rm: added },
      ...removed.size === 0 ? {} : { add: readd },
      ...Object.keys(remod).length === 0 ? {} : { mod: remod },
      ...moves2.length === 0 ? {} : { before: Object.fromEntries(moves2) }
    },
    places: readdPlaces,
    changed: [.../* @__PURE__ */ new Set([...added, ...modded])],
    touched: [.../* @__PURE__ */ new Set([...removed, ...added, ...modded])]
  };
}
function empty(part) {
  return Object.keys(part).length === 0;
}
function changes(current2, set, unset, both, failures) {
  const setting2 = Object.entries(set).filter(
    ([name2, value2]) => !jsonEqual(own(current2, name2), value2)
  );
  const restore = {};
  const remove2 = [];
  const removing2 = [];
  for (const name2 of unset) {
    if (Object.hasOwn(set, name2)) failures.push(both(name2));
    const was = own(current2, name2);
    if (was === void 0) continue;
    removing2.push(name2);
    restore[name2] = was;
  }
  for (const [name2] of setting2) {
    const was = own(current2, name2);
    if (was === void 0) remove2.push(name2);
    else restore[name2] = was;
  }
  return {
    next: setting2.length === 0 && removing2.length === 0 ? current2 : { ...without(current2, removing2), ...Object.fromEntries(setting2) },
    set: setting2.map(([name2]) => name2),
    unset: removing2,
    restore,
    remove: remove2
  };
}
function listed(given, what, example, failures) {
  if (given === void 0) return [];
  if (Array.isArray(given)) return given;
  failures.push(`The change ${what} as ${JSON.stringify(given)}, where it gives a list of them, each as ${example}.`);
  return [];
}
function optionValues(current2, change, failures) {
  if (change === void 0) {
    return { next: current2, changed: /* @__PURE__ */ new Set() };
  }
  const set = /* @__PURE__ */ new Map();
  const removed = /* @__PURE__ */ new Map();
  for (const given of listed(change.set, "sets board option values", SET_EXAMPLE, failures)) {
    if (!isObject(given) || !isIdRecord(given.id) || given.value === void 0) {
      failures.push(
        `The change sets a board option value that it gives as ${JSON.stringify(given)}, where it gives the board option's id and the value, as ${SET_EXAMPLE}.`
      );
      continue;
    }
    const values = set.get(given.id.package) ?? /* @__PURE__ */ new Map();
    if (values.has(given.id.id)) {
      failures.push(`The change sets the board option "${idText(given.id)}" twice.`);
    }
    values.set(given.id.id, given.value);
    set.set(given.id.package, values);
  }
  for (const given of listed(change.unset, "names the board options whose values it removes", ID_EXAMPLE, failures)) {
    if (!isIdRecord(given)) {
      failures.push(
        `The change removes the value of a board option that it names by ${JSON.stringify(given)}, where it names one by its id, as ${ID_EXAMPLE}.`
      );
      continue;
    }
    const ids2 = removed.get(given.package) ?? [];
    ids2.push(given.id);
    removed.set(given.package, ids2);
  }
  if (failures.length > 0) return { next: current2, changed: /* @__PURE__ */ new Set() };
  const changed = /* @__PURE__ */ new Set();
  const updated = {};
  const emptied = [];
  for (const pkg of /* @__PURE__ */ new Set([...set.keys(), ...removed.keys()])) {
    const result = changes(
      own(current2, pkg) ?? {},
      Object.fromEntries(set.get(pkg) ?? []),
      removed.get(pkg) ?? [],
      (id2) => `The change both sets and unsets the board option "${idText(interned(pkg, id2))}".`,
      failures
    );
    if (result.set.length === 0 && result.unset.length === 0) continue;
    for (const id2 of [...result.set, ...result.unset]) changed.add(interned(pkg, id2));
    if (Object.keys(result.next).length === 0) emptied.push(pkg);
    else updated[pkg] = result.next;
  }
  if (changed.size === 0) return { next: current2, changed };
  return { next: { ...without(current2, emptied), ...updated }, changed };
}
function modifyBlock(old, mod, id2, failures) {
  const state2 = changes(
    old.state,
    mod.state ?? {},
    mod.unset ?? [],
    (arg) => `The change to block "${id2}" both sets and unsets "${arg}".`,
    failures
  );
  const name2 = mod.name === old.name ? void 0 : mod.name;
  const locked2 = mod.locked === void 0 || mod.locked === old.locked ? void 0 : mod.locked;
  return {
    value: {
      ...old,
      state: state2.next,
      name: name2 ?? old.name,
      locked: locked2 === void 0 ? old.locked : locked2
    },
    inverse: {
      ...Object.keys(state2.restore).length === 0 ? {} : { state: state2.restore },
      ...state2.remove.length === 0 ? {} : { unset: state2.remove },
      ...name2 === void 0 ? {} : { name: old.name },
      ...locked2 === void 0 ? {} : { locked: old.locked }
    }
  };
}
function modifyFields(old, mod) {
  const inverse = {};
  const changed = {};
  for (const field of Object.keys(mod)) {
    if (jsonEqual(old[field], mod[field])) continue;
    inverse[field] = old[field];
    changed[field] = mod[field];
  }
  return { value: { ...old, ...changed }, inverse };
}
var ID_EXAMPLE, SET_EXAMPLE;
var init_commit = __esm({
  "srcts/store/commit.ts"() {
    init_internal();
    init_patch();
    ID_EXAMPLE = '{ package: "blockr.core", id: "n_rows" }';
    SET_EXAMPLE = `{ id: ${ID_EXAMPLE}, value: 50 }`;
  }
});

// srcts/store/delta.ts
function isOrigin(x) {
  return typeof x === "string" || isIdRecord(x);
}
function originOf(given) {
  return typeof given === "object" && isIdRecord(given) ? internedRecord(given) : given;
}
function isDeltas(delta) {
  return Array.isArray(delta);
}
var init_delta = __esm({
  "srcts/store/delta.ts"() {
    init_internal();
  }
});

// srcts/store/error.ts
function thrown(of, error, attributes) {
  const failure = `${of}: ${errorMessage(error)}`;
  log.error(new Error(failure, { cause: error }), attributes);
  return failure;
}
var StoreError;
var init_error = __esm({
  "srcts/store/error.ts"() {
    init_log2();
    init_internal();
    StoreError = class extends Error {
      /** Each failure, in a sentence. */
      failures;
      constructor(message, failures) {
        super([message, ...failures.map((failure) => `- ${failure}`)].join("\n"));
        this.name = "StoreError";
        this.failures = failures;
      }
    };
  }
});

// srcts/store/expand.ts
function expand(delta, board, registrations) {
  let expanded = internedOptions(delta);
  for (let round = 0; round < ROUNDS; round++) {
    const adding = [];
    const failures = [];
    const core = expandCore(expanded, board);
    const grew = core !== expanded;
    expanded = core;
    for (const [id2] of nestedEntries(board.plugins)) {
      const def = registrations.plugin(id2)?.def;
      if (def?.state?.update === void 0) continue;
      let patches2;
      try {
        patches2 = def.state.update(expanded, board, id2);
      } catch (error) {
        failures.push(
          thrown(
            `The plugin class "${idText(id2)}" failed to update the delta for its plugin`,
            error,
            idAttributes("blockr.plugin.class_id", id2)
          )
        );
        continue;
      }
      const wrong = misplaced(id2, patches2, `The plugin class "${idText(id2)}" updated the delta for its plugin with`);
      if (wrong.length > 0) {
        failures.push(...wrong);
        continue;
      }
      const merged = merge(expanded, delta, patches2, board);
      if (merged !== expanded) adding.push(id2);
      expanded = merged;
    }
    if (failures.length > 0) return { failures };
    if (!grew && adding.length === 0) return expanded;
    if (round === ROUNDS - 1) {
      return {
        failures: [
          `The delta kept expanding after ${String(ROUNDS)} rounds, through the update of the plugin${adding.length > 1 ? "s" : ""} ${quoted(adding.map(idText))}.`
        ]
      };
    }
  }
  return expanded;
}
function afterStep(board, before, registrations) {
  const patches2 = [];
  const failures = [];
  for (const [id2] of nestedEntries(board.plugins)) {
    const def = registrations.plugin(id2)?.def;
    if (def?.state?.afterStep === void 0) continue;
    let returned;
    try {
      returned = def.state.afterStep(board, before, id2);
    } catch (error) {
      failures.push(
        thrown(`The afterStep of the plugin class "${idText(id2)}" failed`, error, idAttributes("blockr.plugin.class_id", id2))
      );
      continue;
    }
    const wrong = misplaced(id2, returned, `The afterStep of the plugin class "${idText(id2)}" returned`);
    if (wrong.length > 0) {
      failures.push(...wrong);
      continue;
    }
    patches2.push(...returned);
  }
  if (failures.length > 0) return { failures };
  return patches2.length === 0 ? void 0 : { patches: patches2 };
}
function internedOptions(delta) {
  const { options } = delta;
  if (options === void 0) return delta;
  const set = mapped(options.set, (given) => {
    if (!isObject(given) || !isIdRecord(given.id)) return given;
    const id2 = internedRecord(given.id);
    return id2 === given.id ? given : { ...given, id: id2 };
  });
  const unset = mapped(options.unset, (id2) => isIdRecord(id2) ? internedRecord(id2) : id2);
  if (set === options.set && unset === options.unset) return delta;
  return {
    ...delta,
    options: { ...options, ...set === void 0 ? {} : { set }, ...unset === void 0 ? {} : { unset } }
  };
}
function mapped(given, fn) {
  if (!Array.isArray(given)) return given;
  const list = given;
  const next = list.map(fn);
  return next.every((x, i) => x === list[i]) ? list : next;
}
function expandCore(delta, board) {
  const gone = new Set(delta.blocks?.rm ?? []);
  if (gone.size === 0) return delta;
  const linksRm = delta.links?.rm ?? [];
  const incident = Object.entries(board.links).filter(([id2, link]) => (gone.has(link.from) || gone.has(link.to)) && !linksRm.includes(id2)).map(([id2]) => id2);
  const stacksRm = delta.stacks?.rm ?? [];
  const stacksMod = delta.stacks?.mod ?? {};
  const placed2 = {};
  for (const [id2, stack] of Object.entries(board.stacks)) {
    if (stacksRm.includes(id2)) continue;
    const mod = own(stacksMod, id2);
    const blocks = mod?.blocks ?? stack.blocks;
    if (blocks.some((block) => gone.has(block))) {
      placed2[id2] = { ...mod, blocks: blocks.filter((block) => !gone.has(block)) };
    }
  }
  if (incident.length === 0 && Object.keys(placed2).length === 0) return delta;
  return {
    ...delta,
    ...incident.length === 0 ? {} : { links: { ...delta.links, rm: [...linksRm, ...incident] } },
    ...Object.keys(placed2).length === 0 ? {} : { stacks: { ...delta.stacks, mod: { ...stacksMod, ...placed2 } } }
  };
}
function misplaced(id2, patches2, of) {
  if (!Array.isArray(patches2)) return [`${of} no array of patches.`];
  const failures = [];
  for (const patch2 of patches2) {
    const problems = malformed(patch2);
    if (problems.length > 0) {
      failures.push(`${of} a patch that ${problems.join(", ")}.`);
      continue;
    }
    const { path } = patch2;
    const [boardProperty, pkg, cls] = segmentsFromPath(path) ?? [];
    if (boardProperty !== "plugins" || pkg !== id2.package || cls !== id2.id) {
      failures.push(`${of} a patch at "${path}", outside that plugin's state.`);
    }
  }
  return failures;
}
function merge(delta, given, patches2, board) {
  const held4 = delta.patches ?? [];
  const fixed2 = (given.patches ?? []).map(({ path }) => segmentsFromPath(path) ?? []);
  const added = [];
  for (const patch2 of patches2) {
    const segments = segmentsFromPath(patch2.path) ?? [];
    if ([...held4, ...added].some((other) => same(other, patch2))) continue;
    if (fixed2.some((other) => overlap(other, segments, board))) continue;
    added.push(patch2);
  }
  if (added.length === 0) return delta;
  return { ...delta, patches: [...held4, ...added] };
}
function same(a, b) {
  return a.op === b.op && a.path === b.path && jsonEqual(a.value, b.value);
}
var ROUNDS;
var init_expand = __esm({
  "srcts/store/expand.ts"() {
    init_internal();
    init_error();
    init_patch();
    ROUNDS = 10;
  }
});

// srcts/store/lock.ts
function fixes(board, block, boardLock) {
  if (!boardLock) return false;
  const held4 = board === void 0 ? void 0 : own(board.blocks, block);
  return held4?.locked !== false;
}
function lockFailures(before, inverse) {
  const failures = [];
  const refuse2 = (verb, one2, several, ids2) => {
    if (ids2.length === 0) return;
    failures.push(`The board lock refuses to ${verb} ${ids2.length === 1 ? one2 : several} ${quoted(ids2)}.`);
  };
  const blocks = inverse.blocks;
  const mods = Object.entries(blocks?.mod ?? {});
  refuse2("add", "block", "blocks", blocks?.rm ?? []);
  refuse2("remove", "block", "blocks", Object.keys(blocks?.add ?? {}));
  refuse2("rename", "block", "blocks", mods.filter(([, mod]) => mod.name !== void 0).map(([id2]) => id2));
  refuse2(
    "change",
    "the lock of block",
    "the locks of the blocks",
    mods.filter(([, mod]) => mod.locked !== void 0).map(([id2]) => id2)
  );
  for (const [id2, mod] of mods) {
    if (mod.state === void 0 && mod.unset === void 0) continue;
    const locked2 = own(before.blocks, id2)?.locked;
    if (locked2 === true) {
      failures.push(`The lock of block "${id2}" fixes its state under the board lock.`);
    } else if (locked2 === null) {
      failures.push(`The board lock fixes the state of block "${id2}", whose lock follows the board lock.`);
    }
  }
  for (const [part, one2, several] of [
    [inverse.links, "link", "links"],
    [inverse.stacks, "stack", "stacks"]
  ]) {
    refuse2("add", one2, several, part?.rm ?? []);
    refuse2("change", one2, several, Object.keys(part?.mod ?? {}));
    refuse2("remove", one2, several, Object.keys(part?.add ?? {}));
  }
  refuse2("move", "link", "links", Object.keys(inverse.links?.before ?? {}));
  if (inverse.name !== void 0) failures.push("The board lock refuses to rename the board.");
  return failures;
}
var init_lock = __esm({
  "srcts/store/lock.ts"() {
    init_internal();
  }
});

// srcts/store/undo.ts
function fit(delta, board) {
  const blocks = collection2(board.blocks, delta.blocks);
  const kept = /* @__PURE__ */ new Set([
    ...Object.keys(board.blocks).filter((id2) => !(blocks.rm ?? []).includes(id2)),
    ...Object.keys(blocks.add ?? {})
  ]);
  const holds2 = (id2) => kept.has(id2);
  const links = collection2(
    board.links,
    delta.links,
    (link) => (link.from === void 0 || holds2(link.from)) && (link.to === void 0 || holds2(link.to))
  );
  const held4 = (id2) => Object.hasOwn(board.links, id2) && !(links.rm ?? []).includes(id2);
  const before = Object.fromEntries(
    Object.entries(delta.links?.before ?? {}).flatMap(([id2, named5]) => {
      if (Object.hasOwn(links.add ?? {}, id2)) return [[id2, named5]];
      if (!held4(id2)) return [];
      return [[id2, named5 !== null && Object.hasOwn(board.links, named5) ? named5 : null]];
    })
  );
  const stacks = collection2(board.stacks, delta.stacks);
  const placed2 = (stack) => stack.blocks === void 0 ? stack : { ...stack, blocks: stack.blocks.filter(holds2) };
  return prune({
    blocks,
    links: { ...links, ...Object.keys(before).length === 0 ? {} : { before } },
    stacks: {
      ...stacks.rm === void 0 ? {} : { rm: stacks.rm },
      ...stacks.add === void 0 ? {} : { add: Object.fromEntries(Object.entries(stacks.add).map(([id2, s]) => [id2, placed2(s)])) },
      ...stacks.mod === void 0 ? {} : { mod: Object.fromEntries(Object.entries(stacks.mod).map(([id2, s]) => [id2, placed2(s)])) }
    },
    ...delta.options === void 0 ? {} : { options: delta.options },
    ...delta.name === void 0 ? {} : { name: delta.name },
    patches: patches(delta.patches ?? [], board)
  });
}
function patches(given, board) {
  let at = board;
  const fitted = [];
  for (const patch2 of given) {
    const segments = segmentsFromPath(patch2.path) ?? [];
    if (segments[0] !== "plugins") continue;
    const applied = applyPatch(at, patch2, segments);
    if ("failure" in applied) continue;
    at = applied.next;
    fitted.push(patch2);
  }
  return fitted;
}
function collection2(current2, part, keep = () => true) {
  if (part === void 0) return {};
  const rm = (part.rm ?? []).filter((id2) => Object.hasOwn(current2, id2));
  const there = (id2) => Object.hasOwn(current2, id2) && !rm.includes(id2);
  const add = Object.entries(part.add ?? {}).filter(([id2, entry]) => !there(id2) && keep(entry));
  const mod = Object.entries(part.mod ?? {}).filter(([id2, change]) => there(id2) && keep(change));
  return {
    ...rm.length === 0 ? {} : { rm },
    ...add.length === 0 ? {} : { add: Object.fromEntries(add) },
    ...mod.length === 0 ? {} : { mod: Object.fromEntries(mod) }
  };
}
function prune(delta) {
  const parts = Object.entries(delta);
  return Object.fromEntries(
    parts.filter(
      ([, part]) => Array.isArray(part) ? part.length > 0 : !isObject(part) || Object.keys(part).length > 0
    )
  );
}
function isEmpty(delta) {
  return Object.keys(prune(delta)).length === 0;
}
var init_undo = __esm({
  "srcts/store/undo.ts"() {
    init_internal();
    init_patch();
  }
});

// srcts/store/plugins.ts
function inRole(plugins2, registeredClass, role) {
  return [...plugins2].filter((id2) => registeredClass(id2)?.[role] !== void 0);
}
function keptPlugins(board, app, registeredClass) {
  return nestedRecord(
    nestedEntries(board).filter(
      (entry) => app.has(entry[0]) && registeredClass(entry[0])?.state !== void 0
    )
  );
}
function droppedPlugins(board, app, registeredClass) {
  return nestedEntries(board).map(([id2]) => id2).filter((id2) => !app.has(id2) || registeredClass(id2) === void 0);
}
function pluginsWithDefaults(kept, app, registeredClass) {
  const plugins2 = [];
  for (const id2 of app.keys()) {
    const state2 = registeredClass(id2)?.state;
    if (state2 === void 0) continue;
    const held4 = nestedValue(kept, id2);
    plugins2.push([id2, held4 === void 0 ? frozenCopy(state2.default) : held4]);
  }
  return nestedRecord(plugins2);
}
var init_plugins = __esm({
  "srcts/store/plugins.ts"() {
    init_internal();
  }
});

// srcts/store/open.ts
function parse(text) {
  try {
    return JSON.parse(text);
  } catch (error) {
    throw new StoreError(refused, [`The text holds no JSON: ${errorMessage(error)}`]);
  }
}
function checkJsonBoard(json) {
  if (!isObject(json)) throw new StoreError(refused, ["The JSON is no JSON board."]);
  if (!Object.hasOwn(json, "format")) {
    throw new StoreError(refused, [
      "The JSON board has no format, as a file of today's stack has none, which a conversion outside core turns into a JSON board first."
    ]);
  }
  if (typeof json.format !== "number" || !Number.isInteger(json.format)) {
    throw new StoreError(refused, [`The JSON board's format ${JSON.stringify(json.format)} is no whole number.`]);
  }
  if (json.format > FORMAT) {
    throw new StoreError(refused, [
      `The JSON board's format is ${String(json.format)}, while this client reads format ${String(FORMAT)} at most.`
    ]);
  }
  if (!isObject(json.packages) || !Object.values(json.packages).every((v) => typeof v === "string")) {
    throw new StoreError(refused, ["The JSON board names no packages with their versions."]);
  }
  if (!isObject(json.board)) throw new StoreError(refused, ["The JSON board holds no board."]);
  const board = json.board;
  const lacking = COLLECTIONS.filter((name2) => !isObject(board[name2]));
  if (lacking.length > 0) {
    throw new StoreError(refused, [`The board holds its ${listing(lacking)} in no object by id.`]);
  }
  checkRecorded(board);
  return json;
}
function isVersion(value2) {
  return typeof value2 === "number" && Number.isInteger(value2) && value2 >= 1;
}
function checkRecorded(board) {
  const failures = [];
  for (const [pkg, byId] of Object.entries(board.plugins)) {
    if (!isPackageName(pkg) || !isObject(byId)) {
      failures.push(`The board holds plugins under "${pkg}", where it holds the plugins of a package by the ids of their classes.`);
      continue;
    }
    for (const [cls, plugin] of Object.entries(byId)) {
      if (cls === "" || !isObject(plugin) || !Object.hasOwn(plugin, "state") || !isVersion(plugin.version)) {
        failures.push(`The plugin "${cls}" of ${pkg} is recorded as no state with the version of its class's state.`);
      }
    }
  }
  for (const [id2, block] of Object.entries(board.blocks)) {
    if (isObject(block) && !isVersion(block.version)) {
      failures.push(`The block "${id2}" records no version of its class's state.`);
    }
    if (isObject(block) && !isIdRecord(block.registry_id, true)) {
      failures.push(
        `The block "${id2}" names its class by ${JSON.stringify(block.registry_id)}, where it names a package, or null, and an id, as { "package": "blockr.core", "id": "head_block" }.`
      );
    }
  }
  for (const [pkg, byId] of Object.entries(board.options)) {
    if (!isPackageName(pkg) || !isObject(byId)) {
      failures.push(
        `The board holds board options under "${pkg}", where it holds the board options of a package by their ids.`
      );
      continue;
    }
    for (const [id2, option] of Object.entries(byId)) {
      if (id2 === "" || !isObject(option) || !Object.hasOwn(option, "value") || !isVersion(option.version)) {
        failures.push(`The board option "${id2}" of ${pkg} is recorded as no value with the version of its shape.`);
      }
    }
  }
  if (failures.length > 0) throw new StoreError(refused, failures);
}
function unversioned(board) {
  const record = board;
  return {
    ...Object.fromEntries(Object.entries(record).filter(([name2]) => PROPERTIES.includes(name2))),
    blocks: Object.fromEntries(
      Object.entries(board.blocks).map(([id2, block]) => [
        id2,
        {
          ...without(block, ["version"]),
          registry_id: internedRecord(block.registry_id)
        }
      ])
    ),
    options: nestedRecord(nestedEntries(board.options).map(([id2, option]) => [id2, option.value])),
    plugins: nestedRecord(nestedEntries(board.plugins).map(([cls, plugin]) => [cls, plugin.state]))
  };
}
function migrate(board, json, reply, registrations) {
  const failures = /* @__PURE__ */ new Set();
  const changed = /* @__PURE__ */ new Set();
  const app = appPlugins(reply);
  const plugins2 = nestedRecord(
    nestedEntries(board.plugins).map(([cls, state2]) => {
      const def = registrations.plugin(cls)?.def;
      if (def === void 0) return [cls, state2];
      const from = nestedValue(json.plugins, cls)?.version;
      const to = app.get(cls)?.version ?? 1;
      if (from === void 0 || from === to) return [cls, state2];
      if (from > to) {
        failures.add(
          `The board records version ${String(from)} of the plugin class "${idText(cls)}", while R gives version ${String(to)}.`
        );
        return [cls, state2];
      }
      if (def.state?.migrate === void 0) return [cls, state2];
      changed.add("plugins");
      return [
        cls,
        migratedValue(
          `The migration of the plugin class "${idText(cls)}"`,
          idAttributes("blockr.plugin.class_id", cls),
          () => def.state?.migrate?.(frozenCopy(state2), from)
        )
      ];
    })
  );
  const registry = blockRegistry(reply);
  const blocks = Object.fromEntries(
    Object.entries(board.blocks).map(([id2, block]) => {
      const from = own(json.blocks, id2)?.version;
      const to = registry.get(block.registry_id)?.version;
      if (from === void 0 || to === void 0 || from === to) return [id2, block];
      if (from > to) {
        failures.add(
          `The block "${id2}" records version ${String(from)} of the state of "${idText(block.registry_id)}", while its class is at version ${String(to)}.`
        );
        return [id2, block];
      }
      const fn = registrations.migration(block.registry_id);
      if (fn === void 0) return [id2, block];
      changed.add("blocks");
      const state2 = migrated(
        `The migration of the block class "${idText(block.registry_id)}"`,
        idAttributes("blockr.block.registry_id", block.registry_id),
        () => fn(frozenCopy(block.state), from)
      );
      return [id2, { ...block, state: state2 }];
    })
  );
  const options = nestedRecord(
    nestedEntries(board.options).map(([id2, value2]) => {
      const def = registrations.option(id2)?.def;
      if (def === void 0) return [id2, value2];
      const from = nestedValue(json.options, id2)?.version;
      const to = nestedValue(reply.options, id2)?.version ?? 1;
      if (from === void 0 || from === to) return [id2, value2];
      if (from > to) {
        failures.add(
          `The board records version ${String(from)} of the value of the board option "${idText(id2)}", while R gives version ${String(to)}.`
        );
        return [id2, value2];
      }
      if (def.migrate === void 0) return [id2, value2];
      changed.add("options");
      return [id2, migratedOption(def, value2, from)];
    })
  );
  if (failures.size > 0) throw new StoreError(refused, [...failures]);
  if (changed.size === 0) return board;
  return { ...board, plugins: plugins2, blocks, options };
}
function migratedOption(def, value2, from) {
  if (def.migrate === void 0) return value2;
  return migratedValue(
    `The migration of the board option "${idText(def.id)}"`,
    idAttributes("blockr.option.id", def.id),
    () => def.migrate?.(frozenCopy(value2), from)
  );
}
function migrated(what, attributes, fn) {
  const out = migratedValue(what, attributes, fn);
  if (!isObject(out)) throw new StoreError(refused, [`${what} returned no object.`]);
  return out;
}
function migratedValue(what, attributes, fn) {
  let out;
  try {
    out = fn();
  } catch (error) {
    throw new StoreError(refused, [thrown(`${what} failed`, error, attributes)]);
  }
  if (out === void 0) throw new StoreError(refused, [`${what} returned nothing.`]);
  return frozenCopy(out);
}
function openJsonBoard(json, reply, registrations) {
  const registeredClass = (id2) => registrations.plugin(id2)?.def;
  const unread = unversioned(json.board);
  const app = appPlugins(reply);
  const registry = blockRegistry(reply);
  const withUser = new Set(
    nestedEntries(unread.options).map(([id2]) => id2).filter((id2) => registrations.option(id2)?.def.scope === "user")
  );
  const read = { ...unread, options: valuesWithout(unread.options, withUser) };
  const userOptions = [...withUser].map((id2) => ({
    about: { option: id2, scope: "user" },
    package: id2.package
  }));
  const held4 = keptPlugins(read.plugins, app, registeredClass);
  const plugins2 = droppedPlugins(read.plugins, app, registeredClass).map((id2) => ({
    about: { plugin: id2 },
    package: id2.package
  }));
  const migrated2 = migrate({ ...read, plugins: held4 }, json.board, reply, registrations);
  const lacking = Object.entries(migrated2.blocks).filter(([, block]) => !registry.has(block.registry_id));
  const blocks = lacking.map(([id2, block]) => ({
    about: { block: id2, name: block.name, registry_id: block.registry_id },
    package: block.registry_id.package
  }));
  const gone = lacking.map(([id2]) => id2);
  const unclaimed = new Set(
    nestedEntries(migrated2.options).map(([id2]) => id2).filter((id2) => registrations.option(id2) === void 0)
  );
  const options = [...unclaimed].map((id2) => ({
    about: { option: id2 },
    package: id2.package
  }));
  const kept = remove({ ...migrated2, options: valuesWithout(migrated2.options, unclaimed) }, gone, registrations);
  const board = { ...kept, plugins: pluginsWithDefaults(kept.plugins, app, registeredClass) };
  const failures = check(board, registry, registrations);
  if (failures.length > 0) throw new StoreError(refused, failures);
  const used = /* @__PURE__ */ new Set([
    ...Object.values(read.blocks).map((block) => block.registry_id.package),
    ...nestedEntries(read.plugins).map(([cls]) => cls.package),
    ...nestedEntries(unread.options).map(([id2]) => id2.package)
  ]);
  const packages = Object.entries(json.packages).filter(([pkg]) => used.has(pkg) && own(reply.packages, pkg) === void 0).map(([pkg, version]) => ({ about: { package: pkg, version }, package: pkg }));
  return { board, dropped: [...packages, ...blocks, ...plugins2, ...options, ...userOptions] };
}
function remove(board, gone, registrations) {
  if (gone.length === 0) return board;
  const delta = expand({ blocks: { rm: gone } }, board, registrations);
  if ("failures" in delta) throw new StoreError(refused, delta.failures);
  const committed = commit(board, delta);
  if ("failures" in committed) throw new StoreError(refused, committed.failures);
  return committed.board;
}
function valuesWithout(options, ids2) {
  if (ids2.size === 0) return options;
  return nestedRecord(nestedEntries(options).filter(([id2]) => !ids2.has(id2)));
}
var FORMAT, COLLECTIONS, PROPERTIES, refused;
var init_open = __esm({
  "srcts/store/open.ts"() {
    init_protocol();
    init_internal();
    init_check();
    init_commit();
    init_error();
    init_expand();
    init_plugins();
    FORMAT = 1;
    COLLECTIONS = ["blocks", "links", "stacks", "options", "plugins"];
    PROPERTIES = ["id", "name", ...COLLECTIONS];
    refused = "The store refused to open the board";
  }
});

// srcts/store/registrations.ts
import { computed as computed2, signal as signal2 } from "@preact/signals-core";
function createRegistrations(migration = () => void 0) {
  const classes2 = signal2(/* @__PURE__ */ new Map());
  const options = signal2([]);
  const optionIndex = computed2(
    () => new Map(options.value.map((option) => [option.def.id, option]))
  );
  const classDefs = computed2(
    () => new Map([...classes2.value].map(([id2, cls]) => [id2, cls.def]))
  );
  const optionDefs = computed2(
    () => new Map(options.value.map((option) => [option.def.id, option.def]))
  );
  function checkInitial(what, validate, initial, field) {
    if (initial === void 0) return;
    const failures = validate(initial);
    if (failures.length > 0) {
      throw new Error(`The ${field} of ${what} ${failures.join(" ")}`);
    }
  }
  function registerPlugin(def) {
    const given = def;
    if (!isPluginClassId(given.id)) {
      throw new Error(
        `The plugin class id ${JSON.stringify(given.id)} is not named as R names a plugin class, as { package: "blockr.dag", id: "dag_plugin" }.`
      );
    }
    const id2 = interned(given.id.package, given.id.id);
    const named5 = `The plugin class "${idText(id2)}"`;
    if (classes2.value.has(id2)) {
      throw new Error(`${named5} is registered already.`);
    }
    for (const [member, article] of STATE_FUNCTIONS) {
      if (given[member] !== void 0) {
        throw new Error(`${named5} gives ${article} ${member} outside its state.`);
      }
    }
    if (given.start !== void 0 && typeof given.start !== "function") {
      throw new Error(`${named5} has a start that is no function.`);
    }
    for (const member of ["ui", "frontend"]) {
      const drawn3 = given[member];
      if (drawn3 !== void 0 && (!isObject(drawn3) || typeof drawn3.render !== "function")) {
        throw new Error(`${named5} has a ${member} without a render() function.`);
      }
    }
    const frontend = given.frontend;
    if (isObject(frontend) && frontend.advanced !== void 0 && typeof frontend.advanced !== "function") {
      throw new Error(`${named5} has a frontend whose advanced is no function.`);
    }
    const storage = given.storage;
    if (storage !== void 0) {
      if (!isObject(storage) || typeof storage.controls !== "function") {
        throw new Error(`${named5} has a storage without a controls() function.`);
      }
      if (storage.subscribe !== void 0 && typeof storage.subscribe !== "function") {
        throw new Error(`${named5} has a storage whose subscribe is no function.`);
      }
      if (storage.load !== void 0 && typeof storage.load !== "function") {
        throw new Error(`${named5} has a storage whose load is no function.`);
      }
    }
    if (given.commands !== void 0 && !Array.isArray(given.commands)) {
      throw new Error(`${named5} gives commands that are no array.`);
    }
    const what = `the state of the plugin class "${idText(id2)}"`;
    let validate;
    const state2 = given.state;
    if (state2 !== void 0) {
      if (!isObject(state2) || !isObject(state2.schema) || !Object.hasOwn(state2, "default")) {
        throw new Error(`${named5} gives a state without a schema and a default.`);
      }
      for (const [member] of STATE_FUNCTIONS) {
        if (state2[member] !== void 0 && typeof state2[member] !== "function") {
          throw new Error(`${named5} has a state whose ${member} is no function.`);
        }
      }
      validate = compile(what, state2.schema);
      checkInitial(what, validate, state2.default, "default");
    }
    const item2 = { def: def.id === id2 ? def : { ...def, id: id2 }, validate };
    classes2.value = new Map([...classes2.value, [id2, item2]]);
    return () => {
      if (classes2.value.get(id2) !== item2) return;
      const rest = new Map(classes2.value);
      rest.delete(id2);
      classes2.value = rest;
    };
  }
  return {
    plugins: {
      register: registerPlugin,
      registered: () => classDefs.value
    },
    options: {
      register(def) {
        const given = def.id;
        if (!isIdRecord(given)) {
          throw new Error(
            `The board option id ${JSON.stringify(given)} is not named as R names a board option, as { package: "blockr.core", id: "n_rows" }.`
          );
        }
        const id2 = interned(given.package, given.id);
        const named5 = `The board option "${idText(id2)}"`;
        const what = `the board option "${idText(id2)}"`;
        if (optionIndex.value.has(id2)) {
          throw new Error(`${named5} is registered already.`);
        }
        const ui = def.ui;
        if (!isObject(ui) || typeof ui.render !== "function") {
          throw new Error(`${named5} has no UI module with a render() function.`);
        }
        const { onChange } = def;
        if (onChange !== void 0 && typeof onChange !== "function") {
          throw new Error(`The onChange of ${what} is no function.`);
        }
        if (def.migrate !== void 0 && typeof def.migrate !== "function") {
          throw new Error(`${named5} has a migrate that is no function.`);
        }
        const { scope } = def;
        if (scope !== void 0 && scope !== "board" && scope !== "user") {
          throw new Error(`${named5} has the scope ${JSON.stringify(scope)}, where a scope is "board" or "user".`);
        }
        const validate = compile(what, def.schema);
        if (typeof def.default !== "function") {
          checkInitial(what, validate, def.default, "default");
        }
        const item2 = { def: def.id === id2 ? def : { ...def, id: id2 }, validate };
        options.value = [...options.value, item2];
        return () => {
          options.value = options.value.filter((x) => x !== item2);
        };
      },
      registered: () => optionDefs.value
    },
    plugin: (id2) => classes2.value.get(id2),
    option: (id2) => optionIndex.value.get(id2),
    migration
  };
}
function isPluginClassId(id2) {
  return isIdRecord(id2) && /^.+_plugin$/.test(id2.id);
}
var STATE_FUNCTIONS;
var init_registrations = __esm({
  "srcts/store/registrations.ts"() {
    init_internal();
    STATE_FUNCTIONS = [["update", "an"], ["afterStep", "an"], ["migrate", "a"]];
  }
});

// srcts/store/store.ts
import { signal as signal3 } from "@preact/signals-core";
function createStore(options = {}) {
  const registrations = createRegistrations(options.migration);
  const board = signal3(void 0);
  const hello = options.hello;
  const registry = hello === void 0 ? /* @__PURE__ */ new Map() : blockRegistry(hello);
  const packages = hello?.packages ?? {};
  const history = signal3({ undo: [], redo: [], lastDropped: 0 });
  const subscribers = /* @__PURE__ */ new Set();
  let opening2 = false;
  const ended = () => options.signal?.aborted === true;
  options.signal?.addEventListener(
    "abort",
    () => {
      subscribers.clear();
    },
    { once: true }
  );
  const edits = /* @__PURE__ */ new Map();
  let lastStep = 0;
  let busy = false;
  function guard2() {
    if (busy) {
      throw new Error(
        "The store is applying or announcing a change, which a subscriber, a plugin class's update or a migration may not change, since what follows from a delta is a plugin class's update."
      );
    }
  }
  function current2(refused2) {
    if (ended()) throw new StoreError(refused2, [ENDED]);
    if (board.value !== void 0) return board.value;
    throw new StoreError(refused2, ["The store holds no board until it opens one."]);
  }
  function announce2(change, next) {
    for (const fn of [...subscribers]) {
      try {
        fn(change, next);
      } catch (error) {
        log.error(asError(error));
      }
    }
  }
  function run(start3, deltas, how, refused2) {
    const applied = [];
    const inverses = [];
    let current3 = start3;
    function applyOne(given, delta, places, prefix) {
      const fail = (failures2) => new StoreError(refused2, failures2.map((failure) => prefix + failure));
      const expanded = expand(delta, current3, registrations);
      if ("failures" in expanded) throw fail(expanded.failures);
      const committed = commit(current3, expanded, places);
      if ("failures" in committed) throw fail(committed.failures);
      if (hello?.lock.board === true) {
        const locked2 = lockFailures(current3, committed.inverse.delta);
        if (locked2.length > 0) throw fail(locked2);
      }
      const inverse = isEmpty(committed.inverse.delta) ? void 0 : committed.inverse;
      if (inverse === void 0 && committed.changed.options.size === 0) return;
      const failures = check(
        committed.board,
        registry,
        registrations,
        committed.changed
      );
      if (failures.length > 0) throw fail(failures);
      applied.push({ delta: expanded, board: committed.board, changed: committed.changed });
      if (inverse !== void 0 && given.undo !== false) inverses.unshift(inverse);
      current3 = committed.board;
    }
    for (const [i, given] of deltas.entries()) {
      const delta = how.fit === true ? fit(given, current3) : given;
      if (how.fit === true && isEmpty(delta)) continue;
      applyOne(given, delta, how.places?.[i], deltas.length > 1 ? `Delta ${String(i + 1)}: ` : "");
    }
    if (how.afterStep === true && applied.length > 0) {
      const after = afterStep(current3, start3, registrations);
      if (after !== void 0 && "failures" in after) throw new StoreError(refused2, after.failures);
      if (after !== void 0) {
        const delta = inverses.length > 0 ? after : { ...after, undo: false };
        applyOne(delta, delta, void 0, "What afterStep returned: ");
      }
    }
    return { applied, inverses };
  }
  function exists(next, key) {
    return typeof key === "string" ? Object.hasOwn(next.blocks, key) : nestedValue(next.plugins, key) !== void 0;
  }
  function describe2(key) {
    return typeof key === "string" ? `block "${key}"` : `the plugin "${idText(key)}"`;
  }
  function named5(deltas) {
    const failures = [];
    const compare = (key, edit) => {
      if (edit === void 0) return;
      const id2 = edits.get(key);
      if (id2 !== edit) {
        failures.push(
          id2 === void 0 ? `The delta was built on edit ${String(edit)} of ${describe2(key)}, which the board lacks.` : `The delta was built on edit ${String(edit)} of ${describe2(key)}, which another edit has replaced with edit ${String(id2)}.`
        );
      }
    };
    for (const delta of deltas) {
      for (const [id2, mod] of Object.entries(delta.blocks?.mod ?? {})) {
        compare(target({ block: id2 }), mod.edit);
      }
      for (const patch2 of delta.patches ?? []) {
        const plugin = pluginClassFromPath(patch2.path);
        if (plugin !== void 0) compare(target({ plugin }), patch2.edit);
      }
    }
    return [...new Set(failures)];
  }
  function number(applied, last) {
    const step2 = ++lastStep;
    for (const key of new Set(applied.flatMap(({ changed }) => [...changed.targets]))) {
      if (exists(last, key)) edits.set(key, step2);
      else edits.delete(key);
    }
    return step2;
  }
  function runOnBoard(deltas, how) {
    const refused2 = "The store rejected the delta";
    const start3 = current2(refused2);
    const failures = named5(deltas);
    if (failures.length > 0) throw new StoreError(refused2, failures);
    return { start: start3, ...run(start3, deltas, how, refused2) };
  }
  function apply(delta, by = "user", opts = {}) {
    guard2();
    const origin = originOf(by);
    const given = isDeltas(delta) ? delta : [delta];
    if (given.length === 0) return false;
    const deltas = opts.undo === false ? given.map((each) => ({ ...each, undo: false })) : given;
    busy = true;
    try {
      const { start: start3, applied, inverses } = runOnBoard(deltas, { afterStep: true });
      if (applied.length === 0) return false;
      const step2 = number(applied, applied.at(-1)?.board ?? start3);
      const undoStep = inverses.length > 0;
      if (undoStep) {
        const undo = [...history.value.undo, { number: step2, origin, inverses }];
        const over2 = undo.length - KEPT_UNDO_STEPS;
        history.value = over2 > 0 ? { undo: undo.slice(over2), redo: [], lastDropped: undo[over2 - 1]?.number ?? history.value.lastDropped } : { undo, redo: [], lastDropped: history.value.lastDropped };
      }
      for (const { delta: delta2, board: next } of applied) {
        board.value = next;
        announce2({ delta: delta2, origin }, next);
      }
      return undoStep;
    } finally {
      busy = false;
    }
  }
  function dryRun(delta) {
    const deltas = isDeltas(delta) ? delta : [delta];
    const was = busy;
    busy = true;
    try {
      const { start: start3, applied } = runOnBoard(deltas, { afterStep: false });
      return applied.at(-1)?.board ?? start3;
    } finally {
      busy = was;
    }
  }
  function revert(back, by) {
    guard2();
    const origin = originOf(by);
    const { undo, redo, lastDropped } = history.value;
    const at = back ? lastStepIndex(undo, origin) : redo.length - 1;
    const step2 = (back ? undo : redo)[at];
    if (step2 === void 0) return;
    busy = true;
    try {
      const refused2 = back ? "The store refused to undo the step" : "The store refused to redo the step";
      const start3 = current2(refused2);
      const { applied, inverses } = run(
        start3,
        step2.inverses.map(({ delta }) => delta),
        { fit: true, places: step2.inverses.map(({ places }) => places), afterStep: true },
        refused2
      );
      const fresh = number(applied, applied.at(-1)?.board ?? start3);
      if (back) {
        const below = undo[at - 1]?.number ?? lastDropped;
        const above = undo.slice(at + 1).map((each) => ({ ...each, number: ++lastStep }));
        const kept = { number: step2.number, origin: step2.origin, inverses, below };
        history.value = { undo: [...undo.slice(0, at), ...above], redo: [...redo, kept], lastDropped };
      } else {
        const same2 = redo[at]?.below === (undo.at(-1)?.number ?? lastDropped);
        const kept = { number: same2 ? step2.number : fresh, origin: step2.origin, inverses };
        history.value = { undo: [...undo, kept], redo: redo.slice(0, -1), lastDropped };
      }
      const asking = origin ?? "user";
      for (const { delta, board: next } of applied) {
        board.value = next;
        announce2({ delta, origin: asking }, next);
      }
    } finally {
      busy = false;
    }
  }
  const refusedOpen = "The store refused to open the board";
  function toOpen(text) {
    const reply = helloReply();
    if (text === void 0) return checkJsonBoard(reply.board);
    if (reply.lock.load) {
      throw new StoreError(refusedOpen, [
        "The load lock fixes the app to its opening board, so the store opens no other board."
      ]);
    }
    return checkJsonBoard(parse(text));
  }
  function helloReply() {
    if (hello === void 0) {
      throw new StoreError(refusedOpen, ["The store opens a board only once R has answered `hello`."]);
    }
    return hello;
  }
  function build(json) {
    const reply = helloReply();
    guard2();
    busy = true;
    try {
      return openJsonBoard(json, reply, registrations);
    } finally {
      busy = false;
    }
  }
  function stillOpen() {
    if (ended()) throw new StoreError(refusedOpen, [ENDED]);
  }
  function open(text) {
    return settled(() => {
      stillOpen();
      if (opening2) {
        throw new StoreError(refusedOpen, [
          "The store holds a board or opens one already: a store opens one board, and core opens the next in a new store as it starts again."
        ]);
      }
      opening2 = true;
      try {
        const opened = build(toOpen(text));
        guard2();
        busy = true;
        try {
          board.value = opened.board;
          const step2 = ++lastStep;
          for (const key of everyTarget(opened.board)) edits.set(key, step2);
          announce2({ opened: opened.board, dropped: opened.dropped }, opened.board);
          return opened.dropped;
        } finally {
          busy = false;
        }
      } catch (error) {
        opening2 = board.value !== void 0;
        throw error;
      }
    });
  }
  function checkBoard(text) {
    return settled(() => {
      stillOpen();
      return build(toOpen(text)).dropped;
    });
  }
  function readText(text) {
    return settled(() => {
      stillOpen();
      return build(checkJsonBoard(parse(text)));
    });
  }
  function jsonBoard() {
    const next = board.value;
    if (next === void 0) {
      throw new Error("The store holds no board until it opens one.");
    }
    const values = nestedEntries(next.options).filter(([id3]) => registrations.option(id3)?.def.scope !== "user");
    const options2 = nestedRecord(
      values.map(([id3, value2]) => [id3, { value: value2, version: nestedValue(hello?.options ?? {}, id3)?.version ?? 1 }])
    );
    const held4 = nestedEntries(next.plugins);
    const owned = /* @__PURE__ */ new Set([
      ...held4.map(([cls]) => cls.package),
      ...Object.values(next.blocks).flatMap(({ registry_id }) => registry_id.package ?? []),
      ...values.map(([id3]) => id3.package)
    ]);
    const recorded = Object.fromEntries(
      [...owned].sort().flatMap((pkg) => {
        const version = own(packages, pkg);
        return version === void 0 ? [] : [[pkg, version]];
      })
    );
    const blocks = Object.fromEntries(
      Object.entries(next.blocks).map(([id3, block]) => [
        id3,
        {
          registry_id: block.registry_id,
          version: registry.get(block.registry_id)?.version ?? 1,
          state: block.state,
          name: block.name,
          locked: block.locked
        }
      ])
    );
    const app = hello === void 0 ? /* @__PURE__ */ new Map() : appPlugins(hello);
    const plugins2 = nestedRecord(held4.map(([cls, state2]) => [cls, { state: state2, version: app.get(cls)?.version ?? 1 }]));
    const { id: id2, name: name2, links, stacks } = next;
    return {
      format: FORMAT,
      packages: recorded,
      board: { id: id2, name: name2, blocks, links, stacks, options: options2, plugins: plugins2 }
    };
  }
  function save() {
    return `${JSON.stringify(jsonBoard(), null, 2)}
`;
  }
  function everyTarget(next) {
    const targets = [
      ...Object.keys(next.blocks).map((id2) => ({ block: id2 })),
      ...nestedEntries(next.plugins).map(([id2]) => ({ plugin: id2 }))
    ];
    return targets.map(target);
  }
  return {
    board() {
      if (board.value === void 0) {
        throw new Error("The store holds no board until it opens one.");
      }
      return board.value;
    },
    hasBoard: () => board.value !== void 0,
    locked: (block) => fixes(board.value, block, hello?.lock.board === true),
    subscribe(fn) {
      if (ended()) return () => void 0;
      const wrapped = (change, next) => {
        fn(change, next);
      };
      subscribers.add(wrapped);
      return () => {
        subscribers.delete(wrapped);
      };
    },
    apply,
    dryRun,
    open,
    check: checkBoard,
    read: readText,
    undo: (origin) => {
      revert(true, origin);
    },
    redo: () => {
      revert(false);
    },
    canUndo: (origin) => lastStepIndex(history.value.undo, originOf(origin)) >= 0,
    canRedo: () => history.value.redo.length > 0,
    lastUndoStep: () => {
      const { undo, lastDropped } = history.value;
      return undo.at(-1)?.number ?? lastDropped;
    },
    plugins: registrations.plugins,
    options: registrations.options,
    jsonBoard,
    save,
    blockRegistry: () => registry,
    packages: () => packages,
    editId: (of) => edits.get(target(of))
  };
}
function lastStepIndex(steps2, origin) {
  return origin === void 0 ? steps2.length - 1 : steps2.map((step2) => step2.origin).lastIndexOf(origin);
}
function settled(fn) {
  try {
    return Promise.resolve(fn());
  } catch (error) {
    return Promise.reject(asError(error));
  }
}
var ENDED, KEPT_UNDO_STEPS;
var init_store = __esm({
  "srcts/store/store.ts"() {
    init_protocol();
    init_log2();
    init_internal();
    init_check();
    init_commit();
    init_delta();
    init_error();
    init_expand();
    init_lock();
    init_patch();
    init_undo();
    init_open();
    init_registrations();
    ENDED = "Another board opened in a new store, so this store changes its board no more.";
    KEPT_UNDO_STEPS = 1e3;
  }
});

// srcts/store/index.ts
var init_store2 = __esm({
  "srcts/store/index.ts"() {
    init_store();
    init_delta();
    init_patch();
    init_plugins();
    init_check();
    init_open();
    init_ids3();
    init_error();
  }
});

// srcts/commands/schemas.ts
var id, blockId, linkId, stackId, packageName, registryId, name, input, state, stateArgs, blockIds, locked, color, optionId, value, pluginClassId, statePatches;
var init_schemas = __esm({
  "srcts/commands/schemas.ts"() {
    init_store2();
    id = { type: "string", pattern: "\\D" };
    blockId = {
      ...id,
      description: "The id of a block, unique among the board's blocks."
    };
    linkId = {
      ...id,
      description: "The id of a link, unique among the board's links."
    };
    stackId = {
      ...id,
      description: "The id of a stack, unique among the board's stacks."
    };
    packageName = { type: "string", minLength: 1 };
    registryId = {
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
    name = {
      type: "string",
      description: "A name that the user sees and may change, which nothing refers to."
    };
    input = {
      type: "string",
      description: 'An input of the block a link goes to, such as "data", or empty for a variadic block, which takes such links in their order.'
    };
    state = {
      type: "object",
      description: "Values of a block's state args, which the schema of its class types."
    };
    stateArgs = {
      type: "array",
      items: { type: "string" },
      uniqueItems: true,
      description: "Names of a block's state args."
    };
    blockIds = {
      type: "array",
      items: blockId,
      uniqueItems: true,
      description: "Ids of blocks, in order."
    };
    locked = {
      type: ["boolean", "null"],
      description: "A block's lock, which fixes its state where the board lock is on: true locks the block, false leaves it open, and null follows the board lock."
    };
    color = {
      type: ["string", "null"],
      pattern: HEX_COLOR,
      description: 'A hex colour, such as "#66c2a5", which frontends draw a stack in, or null for none. A frontend draws a stack without a colour in a default of its own.'
    };
    optionId = {
      type: "object",
      properties: {
        package: { ...packageName, description: "The package that lists the board option." },
        id: { type: "string", minLength: 1, description: "The board option's id within its package." }
      },
      required: ["package", "id"],
      additionalProperties: false,
      description: 'The id of a board option, its package and its id within the package, such as { "package": "blockr.core", "id": "n_rows" }.'
    };
    value = {
      description: "A JSON value, which the schema of what it is set on types."
    };
    pluginClassId = {
      type: "object",
      properties: {
        package: { ...packageName, description: "The package that lists the class." },
        id: { type: "string", minLength: 1, description: "The class's id within its package." }
      },
      required: ["package", "id"],
      additionalProperties: false,
      description: `The id of a plugin's class, its package and its id within the package, such as { "package": "blockr.dag", "id": "dag_plugin" }, which identifies the plugin, since an app runs at most one plugin of each class.`
    };
    statePatches = {
      type: "array",
      items: {
        type: "object",
        properties: {
          op: { enum: ["add", "remove", "replace"] },
          path: {
            type: "string",
            pattern: "^(/.*)?$",
            description: `A JSON Pointer within the plugin's state, such as "/positions/a", or "" for the whole state.`
          },
          value: { description: "What an add or a replace puts at the path." }
        },
        required: ["op", "path"],
        additionalProperties: false
      },
      description: "Changes of a plugin's state, as JSON Patch operations, which apply in their order and which the schema of the plugin's class types."
    };
  }
});

// srcts/commands/core.ts
function refuse(command2, failures) {
  return refusal(interned(CORE2, command2), failures);
}
function coreCommands(store) {
  function registryEntry(command2, registryId2) {
    const entry = store.blockRegistry().get(registryId2);
    if (entry === void 0) {
      throw refuse(command2, [`The block registry has no block class "${idText(registryId2)}".`]);
    }
    return entry;
  }
  function added(command2, board2, args, mintId2) {
    const registryId2 = internedRecord(args.registry_id);
    const entry = registryEntry(command2, registryId2);
    const state2 = { ...entry.state, ...args.state };
    const failures = stateFailures(entry, state2);
    if (failures.length > 0) {
      throw refuse(command2, failures.map((failure) => `The state of the new block ${failure}`));
    }
    const id2 = args.id ?? mintId2((id3) => Object.hasOwn(board2.blocks, id3));
    return [id2, { registry_id: registryId2, state: state2, name: args.name ?? entry.block_name, locked: null }];
  }
  function inputFailures(board2, to, given) {
    const registry = store.blockRegistry();
    if (!named(given)) {
      const free = freeInputs(board2, registry, to) ?? [];
      return free.length > 0 ? [] : [noFreeInput(board2, to)];
    }
    const other = linkFeeding(board2, registry, to, given);
    return other === void 0 ? [] : [`The link "${other}" feeds the input "${given}" of block "${to}" already.`];
  }
  function noFreeInput(board2, to) {
    const block = own(board2.blocks, to);
    if (block === void 0) return `The board holds no block "${to}".`;
    const entry = store.blockRegistry().get(block.registry_id);
    if (entry === void 0) return `The block registry has no block class "${idText(block.registry_id)}".`;
    if (entry.inputs.length === 0) {
      return `The block "${to}" takes no input, since its class "${idText(entry)}" has none.`;
    }
    return `Every input of the block "${to}" takes a link already.`;
  }
  function linkInput(command2, board2, to, given, except) {
    if (named(given)) return given;
    const free = freeInputs(board2, store.blockRegistry(), to, except) ?? [];
    return one(
      command2,
      free,
      noFreeInput(board2, to),
      `The block "${to}" has the free inputs ${quoted(free)}, so the args have to name the one to use.`
    );
  }
  const blocks = [
    command({
      id: "add_block",
      label: "Add block",
      description: "Adds a block of a class from the block registry, with the state its class starts a block with, changed by the state args given. To add a block that reads from another, give the new block an id, and link it with add_link of blockr.core in the same batch, after this command.",
      args: object(newBlock, ["registry_id"]),
      run(board2, args, { mintId: mintId2 }) {
        const [id2, block] = added(this.id, board2, args, mintId2);
        return { blocks: { add: { [id2]: block } } };
      }
    }),
    command({
      id: "remove_block",
      label: "Remove block",
      description: "Removes a block, with its links and its place in its stack.",
      args: object({ id: blockId }, ["id"]),
      preflight: (board2, { id: id2 }) => Object.hasOwn(board2.blocks, id2),
      run: (_board, { id: id2 }) => ({ blocks: { rm: [id2] } })
    }),
    command({
      id: "change_block",
      label: "Change block",
      description: "Changes a block's name, its lock or its state. It sets the state args given, which the schema of the block's class types, and unsets those named, as a block's UI submits an edit. The block keeps what the args leave out.",
      args: object(
        {
          id: blockId,
          name: { ...name, description: "The block's name, which it keeps where this is left out." },
          locked: {
            ...locked,
            description: "The block's lock, which fixes its state where the board lock is on: true locks the block, false leaves it open to readers, and null has it follow the board lock. The block keeps its lock where this is left out."
          },
          state: { ...state, description: "Values of the block's state args to set." },
          unset: { ...stateArgs, description: "Names of the block's state args to unset." }
        },
        ["id"]
      ),
      preflight: (board2, { id: id2 }) => Object.hasOwn(board2.blocks, id2),
      // The args but the id are the block's change, as the schema admits no
      // other args.
      run(board2, { id: id2, ...change }) {
        const block = own(board2.blocks, id2);
        if (block === void 0) return [];
        const { state: state2, unset } = change;
        if (state2 !== void 0 || unset !== void 0) {
          const entry = registryEntry(this.id, block.registry_id);
          const failures = stateFailures(entry, { ...without(block.state, unset ?? []), ...state2 });
          if (failures.length > 0) {
            throw refuse(this.id, failures.map((failure) => `The state of block "${id2}" ${failure}`));
          }
        }
        return { blocks: { mod: { [id2]: change } } };
      }
    })
  ];
  const links = [
    command({
      id: "add_link",
      label: "Add link",
      description: "Adds a link, through which a block takes the result of another as one of its inputs.",
      args: object(
        {
          from: { ...blockId, description: "The block whose result the link carries." },
          to: { ...blockId, description: "The block that takes the result." },
          input: {
            ...input,
            description: "The input of the block that takes the result, which may be left out where only one of its inputs is free or it is variadic."
          },
          id: {
            ...linkId,
            description: "The new link's id, which is minted where it is left out."
          }
        },
        ["from", "to"]
      ),
      preflight: (board2, { from, to, input: input2 }, { refusal: refusal2 }) => Object.hasOwn(board2.blocks, from) && Object.hasOwn(board2.blocks, to) && passes([...cycleFailures(board2, from, to), ...inputFailures(board2, to, input2)], refusal2),
      run(board2, { from, to, input: input2, id: id2 }, { mintId: mintId2 }) {
        const link = id2 ?? mintId2((id3) => Object.hasOwn(board2.links, id3));
        const resolved = linkInput(this.id, board2, to, input2);
        return { links: { add: { [link]: { from, to, input: resolved } } } };
      }
    }),
    command({
      id: "change_link",
      label: "Change link",
      description: "Changes the block a link comes from, the block it goes to, the input it feeds or its place among the links into its block, keeping its id. Where the link keeps its block and another link feeds the input given, that other link takes the link's old input, so that the two links swap their inputs, as the links into a merge block's x and y. A variadic block takes its links in their order on the board, so an rbind block binds first the rows of the block that its first link comes from.",
      args: object(
        {
          id: linkId,
          from: { ...blockId, description: "The block whose result the link carries." },
          to: { ...blockId, description: "The block that takes the result." },
          input: {
            ...input,
            description: "The input of the block that takes the result, which the link keeps where it is left out, unless the link goes to another block, where it may be left out only if one input of that block is free or the block is variadic. Where the link keeps its block, an input that another link feeds swaps the inputs of the two links."
          },
          before: {
            ...linkId,
            type: ["string", "null"],
            description: "The link that the link goes before, among the links into the block that it goes to, or null to put it last among them. The link keeps its place where this is left out. A block that is not variadic takes each input by its name, so the command refuses this for a link into one."
          }
        },
        ["id"]
      ),
      preflight(board2, args, { refusal: refusal2 }) {
        const link = own(board2.links, args.id);
        if (link === void 0) return false;
        const from = args.from ?? link.from;
        const to = args.to ?? link.to;
        if (!Object.hasOwn(board2.blocks, from) || !Object.hasOwn(board2.blocks, to)) return false;
        const inputs = to === link.to ? [] : inputFailures(board2, to, args.input);
        return passes([...cycleFailures(board2, from, to, args.id), ...inputs], refusal2);
      },
      run(board2, args) {
        const link = own(board2.links, args.id);
        if (link === void 0) return [];
        const to = args.to ?? link.to;
        const input2 = args.input === void 0 && to === link.to ? link.input : linkInput(this.id, board2, to, args.input, args.id);
        const changed = { [args.id]: { from: args.from ?? link.from, to, input: input2 } };
        const other = to === link.to ? linkFeeding(board2, store.blockRegistry(), to, input2, args.id) : void 0;
        const mod = other === void 0 ? changed : { ...changed, [other]: { input: link.input } };
        const { before } = args;
        if (before === void 0) return { links: { mod } };
        const block = own(board2.blocks, to);
        if (block !== void 0 && !registryEntry(this.id, block.registry_id).inputs.includes("...")) {
          throw refuse(this.id, [
            `The block "${to}" is not variadic and takes each input by its name, so the order of its links changes nothing that it computes. The arg "input" changes the input that a link into it feeds, and "before" has to be left out.`
          ]);
        }
        if (before !== null) {
          if (before === args.id) {
            throw refuse(this.id, [`The link "${args.id}" cannot go before itself.`]);
          }
          const next = own(board2.links, before);
          if (next !== void 0 && next.to !== to) {
            throw refuse(this.id, [
              `The link "${args.id}" goes into block "${to}" and the link "${before}" into block "${next.to}", so the args have to name a link into block "${to}".`
            ]);
          }
        }
        const place = before ?? lastPlace(board2, to, args.id);
        return { links: { mod, ...place === void 0 ? {} : { before: { [args.id]: place } } } };
      }
    }),
    command({
      id: "remove_link",
      label: "Remove link",
      description: "Removes a link.",
      args: object({ id: linkId }, ["id"]),
      preflight: (board2, { id: id2 }) => Object.hasOwn(board2.links, id2),
      run: (_board, { id: id2 }) => ({ links: { rm: [id2] } })
    })
  ];
  const stacks = [
    command({
      id: "add_stack",
      label: "Add stack",
      description: "Adds a stack of blocks, taking each out of the stack it is in, since a block sits in one stack at most.",
      args: object({
        id: {
          ...stackId,
          description: "The new stack's id, which is minted where it is left out."
        },
        name: {
          ...name,
          description: `The new stack's name, the first free "Stack n" where it is left out.`
        },
        blocks: { ...blockIds, description: "The blocks of the new stack, in order." },
        color: {
          ...color,
          description: "The new stack's colour, which frontends draw it in, or null for none. The stack gets null where this is left out, and a frontend draws a stack without a colour in a default of its own."
        }
      }),
      run(board2, { id: id2, name: name2, blocks: blocks2 = [], color: color2 = null }, { mintId: mintId2 }) {
        const stack = id2 ?? mintId2((id3) => Object.hasOwn(board2.stacks, id3));
        const left2 = leave(board2, stack, blocks2);
        return {
          stacks: {
            add: {
              [stack]: { name: name2 ?? suggestedName(Object.values(board2.stacks)), blocks: blocks2, color: color2 }
            },
            ...Object.keys(left2).length === 0 ? {} : { mod: left2 }
          }
        };
      }
    }),
    command({
      id: "change_stack",
      label: "Change stack",
      description: "Changes the name of a stack, its blocks or its colour, taking each block out of the stack it is in, since a block sits in one stack at most.",
      args: object(
        {
          id: stackId,
          name: { ...name, description: "The stack's name, which it keeps where this is left out." },
          blocks: {
            ...blockIds,
            description: "The blocks of the stack, in order, which it keeps where they are left out."
          },
          color: {
            ...color,
            description: "The stack's colour, which frontends draw it in, or null to clear it. A frontend draws a stack without a colour in a default of its own. The stack keeps its colour where this is left out."
          }
        },
        ["id"]
      ),
      preflight: (board2, { id: id2 }) => Object.hasOwn(board2.stacks, id2),
      // The args but the id are the stack's change, as for change_block.
      run: (board2, { id: id2, ...change }) => ({
        stacks: { mod: { ...change.blocks === void 0 ? {} : leave(board2, id2, change.blocks), [id2]: change } }
      })
    }),
    command({
      id: "remove_stack",
      label: "Remove stack",
      description: "Removes a stack, leaving its blocks on the board.",
      args: object({ id: stackId }, ["id"]),
      preflight: (board2, { id: id2 }) => Object.hasOwn(board2.stacks, id2),
      run: (_board, { id: id2 }) => ({ stacks: { rm: [id2] } })
    })
  ];
  const board = [
    command({
      id: "change_board",
      label: "Change board",
      description: "Changes the board's name. The board keeps what the args leave out.",
      args: object({ name: { ...name, description: "The board's name, which it keeps where this is left out." } }),
      run: (_board, change) => change
    }),
    command({
      id: "set_option",
      label: "Set board option",
      description: "Sets the value of a board option, which the board option's schema types.",
      args: object({ id: optionId, value }, ["id", "value"]),
      preflight: (_board, { id: id2 }) => store.options.registered().has(interned(id2.package, id2.id)),
      run: (_board, { id: id2, value: value2 }) => ({ options: { set: [{ id: interned(id2.package, id2.id), value: value2 }] } })
    })
  ];
  const plugins2 = [
    command({
      id: "set_plugin_state",
      label: "Set plugin state",
      description: "Changes a plugin's state by patches at paths within that state, as JSON Patch has them, which the schema of the plugin's class types. It fails its preflight on a locked board, where only the commands of a plugin's class know what the plugin locks.",
      args: object(
        {
          plugin: {
            ...pluginClassId,
            description: "The id of the class of the plugin whose state the patches change."
          },
          patches: statePatches
        },
        ["plugin", "patches"]
      ),
      preflight: (board2, { plugin }, { lock }) => !lock.board && plugin.package !== null && nestedValue(board2.plugins, interned(plugin.package, plugin.id)) !== void 0,
      run: (_board, { plugin, patches: patches2 }) => ({
        patches: patches2.map((patch2) => ({
          ...patch2,
          path: `${pathFromSegments(["plugins", plugin.package ?? "", plugin.id])}${patch2.path}`
        }))
      })
    })
  ];
  return [...blocks, ...links, ...stacks, ...board, ...plugins2];
}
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
function cycleFailures(board, from, to, except) {
  if (from === to) return [`The link would join block "${to}" to itself.`];
  const links = except === void 0 ? board.links : without(board.links, [except]);
  const cycle = createGraph({ blocks: board.blocks, links }).path(to, from);
  return cycle === void 0 ? [] : [`The link would close a cycle through the blocks ${quoted(cycle)}.`];
}
function passes(failures, refusal2) {
  if (failures.length > 0) throw refusal2(failures);
  return true;
}
function lastPlace(board, to, id2) {
  const others = Object.keys(board.links).filter((other) => other !== id2);
  const last = others.filter((other) => own(board.links, other)?.to === to).at(-1);
  if (last === void 0) return void 0;
  return others[others.indexOf(last) + 1] ?? null;
}
function leave(board, id2, blocks) {
  const moving = new Set(blocks);
  return Object.fromEntries(
    Object.entries(board.stacks).filter(([other, stack]) => other !== id2 && stack.blocks.some((block) => moving.has(block))).map(([other, stack]) => [
      other,
      { blocks: stack.blocks.filter((block) => !moving.has(block)) }
    ])
  );
}
function object(properties, required = []) {
  return { type: "object", properties, required, additionalProperties: false };
}
function named(input2) {
  return input2 !== void 0 && input2 !== "";
}
function one(command2, inputs, none, several) {
  const [input2, ...rest] = inputs;
  if (input2 === void 0) throw refuse(command2, [none]);
  if (rest.length > 0) throw refuse(command2, [several]);
  return input2;
}
function command(def) {
  return {
    ...def,
    run: def.run.bind(def),
    ...def.preflight === void 0 ? {} : { preflight: def.preflight.bind(def) }
  };
}
var CORE2, newBlock;
var init_core = __esm({
  "srcts/commands/core.ts"() {
    init_graph2();
    init_store2();
    init_internal();
    init_commands();
    init_schemas();
    CORE2 = "blockr.core";
    newBlock = {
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
  }
});

// srcts/commands/commands.ts
import { context as otelContext, trace as trace3 } from "@opentelemetry/api";
import { computed as computed3, signal as signal4 } from "@preact/signals-core";
function firstLine({ command: command2, by, index }) {
  if (command2 === void 0) {
    return by === "store" ? "The store refused the batch as a whole, after the deltas of each command had passed" : "The command registry refused a command that it cannot name";
  }
  const named5 = idText(command2);
  if (index !== void 0) return `The batch was refused at command ${String(index + 1)}, "${named5}"`;
  if (by === "code") return `The command "${named5}" failed`;
  if (by === "store") return `The store refused the deltas of the command "${named5}"`;
  return `The command "${named5}" refused to run`;
}
function refusal(id2, failures, by = "command") {
  return new CommandError({ command: id2, by, failures });
}
function createCommands(store, options = {}) {
  const commands = signal4(/* @__PURE__ */ new Map());
  const registered = computed3(
    () => new Map([...commands.value].map(([id2, { command: command2 }]) => [id2, command2]))
  );
  const ended = () => options.signal?.aborted === true;
  const randId = asRandId(options.randId);
  const shared = {
    lock: options.lock ?? { board: false, load: false },
    mintId: (taken) => mintId(taken, randId),
    blockrOption: options.blockrOption ?? (() => Promise.resolve(void 0))
  };
  function register(pkg, command2) {
    if (!isPackageName(pkg)) {
      throw new Error(`A command is registered under the package that gives it, a non-empty string, not ${JSON.stringify(pkg)}.`);
    }
    const given = command2.id;
    if (typeof given !== "string" || given === "") {
      throw new Error(`The command id ${JSON.stringify(given)} of ${pkg} is no non-empty string, as "remove_block".`);
    }
    const id2 = interned(pkg, given);
    const named5 = `The command "${idText(id2)}"`;
    if (typeof command2.label !== "string" || command2.label === "") {
      throw new Error(`${named5} has no label.`);
    }
    if (typeof command2.run !== "function") {
      throw new Error(`${named5} has no run().`);
    }
    if (commands.value.has(id2)) {
      throw new Error(`${named5} is registered already.`);
    }
    const validate = command2.args === void 0 ? void 0 : compile(`the args of the command "${idText(id2)}"`, command2.args, "fail their schema");
    const item2 = {
      id: id2,
      command: command2,
      validate,
      context: { ...shared, refusal: (failures) => refusal(id2, failures) }
    };
    commands.value = new Map([...commands.value, [id2, item2]]);
    return () => {
      if (commands.value.get(id2) !== item2) return;
      const rest = new Map(commands.value);
      rest.delete(id2);
      commands.value = rest;
    };
  }
  function lookup(name2, given) {
    const id2 = nameOf(name2);
    if (id2 === void 0) {
      throw new CommandError({
        by: "registry",
        failures: [
          `No command is named ${JSON.stringify(name2)}, where a command is named by its id, as core.id("blockr.core", "remove_block") gives it.`
        ]
      });
    }
    const item2 = commands.value.get(id2);
    if (item2 === void 0) {
      throw refusal(id2, [`No command "${idText(id2)}" is registered.`], "registry");
    }
    const args = given ?? {};
    const failures = item2.validate?.(args) ?? [];
    if (failures.length > 0) {
      throw refusal(id2, failures.map((failure) => `The args ${failure}`), "registry");
    }
    return { item: item2, args };
  }
  function current2(id2) {
    if (ended()) {
      throw refusal(id2, ["Another board opened in a new store, so this command registry runs no command."], "registry");
    }
    if (!store.hasBoard()) {
      throw refusal(id2, ["The store holds no board until it opens one."], "registry");
    }
    return store.board();
  }
  function allow(item2, board, args) {
    const { command: command2, context: context4 } = item2;
    const passes2 = attempt2(item2, () => command2.preflight?.(board, args, context4) ?? true);
    if (!passes2) {
      throw refusal(
        item2.id,
        [`It fails its preflight on the board as it is, with the args ${JSON.stringify(args)}.`],
        "preflight"
      );
    }
  }
  function build(item2, board, args) {
    const { command: command2, context: context4 } = item2;
    const returned = attempt2(item2, () => command2.run(board, args, context4));
    const deltas2 = isDeltas(returned) ? returned : [returned];
    return deltas2.map((delta) => withEdits(command2.undo === false ? { ...delta, undo: false } : delta));
  }
  function deltas(item2, args) {
    const board = current2(item2.id);
    allow(item2, board, args);
    if (item2.command.prepare === void 0) return build(item2, board, args);
    return prepared(item2, board, args);
  }
  async function prepared(item2, board, args) {
    const input2 = await prepare(item2, board, args);
    if (ended()) throw refusal(item2.id, [DROPPED], "registry");
    const now = current2(item2.id);
    allow(item2, now, args);
    return build(item2, now, input2);
  }
  async function prepare(item2, board, args) {
    try {
      return await item2.command.prepare?.(board, args, item2.context);
    } catch (error) {
      throw failed(item2, error);
    }
  }
  async function planned(batch2, then) {
    const within = keepContext();
    const checked4 = batch2.map((call2, index) => {
      const name2 = isObject(call2) ? call2.id : call2;
      try {
        return lookup(name2, call2.args);
      } catch (error) {
        throw inBatch(index, nameOf(name2), error);
      }
    });
    const [first] = checked4;
    if (first === void 0) return then([]);
    const inputs = /* @__PURE__ */ new Map();
    let built = [];
    let again = true;
    while (again) {
      again = false;
      built = [];
      let start3;
      try {
        start3 = current2(first.item.id);
      } catch (error) {
        throw inBatch(0, first.item.id, error);
      }
      let board = start3;
      for (const [index, { item: item2, args }] of checked4.entries()) {
        try {
          allow(item2, board, args);
          if (item2.command.prepare !== void 0 && !inputs.has(index)) {
            inputs.set(index, await within(() => prepare(item2, board, args)));
            if (ended()) throw refusal(item2.id, [DROPPED], "registry");
            if (store.board() !== start3) {
              again = true;
              break;
            }
          }
          built.push(...build(item2, board, inputs.has(index) ? inputs.get(index) : args));
          board = byStore(item2.id, () => store.dryRun(built));
        } catch (error) {
          throw inBatch(index, item2.id, error);
        }
      }
    }
    return within(() => then(built));
  }
  function runBatch(batch2, origin) {
    const names = batch2.map((call2) => nameOf(isObject(call2) ? call2.id : void 0));
    const attributes = {
      "blockr.command.packages": names.map((name2) => name2?.package),
      "blockr.command.ids": names.map((name2) => name2?.id),
      ...originAttributes(origin)
    };
    return traced("command batch", attributes, () => planned(batch2, (built) => byStore(void 0, () => store.apply(built, origin))));
  }
  async function traced(name2, attributes, run) {
    const span = tracer().startSpan(name2, { attributes });
    try {
      return await otelContext.with(trace3.setSpan(otelContext.active(), span), run);
    } catch (error) {
      failSpan(span, error);
      throw error;
    } finally {
      span.end();
    }
  }
  function withEdits(delta) {
    const blocks = delta.blocks?.mod;
    const patches2 = delta.patches;
    if (blocks === void 0 && patches2 === void 0) return delta;
    const edit = (change, id2) => change.edit !== void 0 || id2 === void 0 ? change : { ...change, edit: id2 };
    return {
      ...delta,
      ...blocks === void 0 ? {} : {
        blocks: {
          ...delta.blocks,
          mod: Object.fromEntries(
            Object.entries(blocks).map(([id2, mod]) => [
              id2,
              edit(mod, store.editId({ block: id2 }))
            ])
          )
        }
      },
      ...patches2 === void 0 ? {} : {
        patches: patches2.map((patch2) => {
          const plugin = pluginClassFromPath(patch2.path);
          return plugin === void 0 ? patch2 : edit(patch2, store.editId({ plugin }));
        })
      }
    };
  }
  const registry = {
    register,
    registered: () => registered.value,
    preflight(id2, given) {
      try {
        const { item: item2, args } = lookup(id2, given);
        allow(item2, current2(item2.id), args);
        return true;
      } catch {
        return false;
      }
    },
    // A batch comes with its origin second, in place of the args, and its
    // options third, in place of the origin. The command registry ignores the
    // notifier in the options, which CoreApi acts on (../core/core.ts).
    async run(target2, second, third) {
      if (isBatch(target2)) return runBatch(target2, isOrigin(second) ? second : "user");
      const given = second;
      const origin = isOrigin(third) ? third : "user";
      const named5 = nameOf(target2);
      const attributes = { ...named5 === void 0 ? {} : idAttributes("blockr.command.id", named5), ...originAttributes(origin) };
      return traced(`command ${named5 === void 0 ? "unnamed" : named5.id}`, attributes, async () => {
        const within = keepContext();
        const { item: item2, args } = lookup(target2, given);
        const step2 = deltas(item2, args);
        const ready = Array.isArray(step2) ? step2 : await step2;
        return within(() => byStore(item2.id, () => store.apply(ready, origin)));
      });
    },
    async plan(target2, given) {
      if (isBatch(target2)) return planned(target2, (built) => built);
      const { item: item2, args } = lookup(target2, given);
      return deltas(item2, args);
    }
  };
  for (const command2 of coreCommands(store)) {
    registry.register(CORE2, command2);
  }
  return registry;
}
function nameOf(name2) {
  return isIdRecord(name2) ? interned(name2.package, name2.id) : void 0;
}
function originAttributes(origin) {
  return typeof origin === "string" ? { "blockr.delta.origin": origin } : idAttributes("blockr.delta.origin", origin);
}
function isBatch(target2) {
  return Array.isArray(target2);
}
function isLogged(error) {
  return error instanceof CommandError && error.by === "code";
}
function inBatch(index, id2, error) {
  if (!(error instanceof CommandError)) return error;
  return new CommandError({ command: id2, by: error.by, failures: error.failures, index, cause: error.cause });
}
function byStore(id2, fn) {
  try {
    return fn();
  } catch (error) {
    if (!(error instanceof StoreError)) throw error;
    throw new CommandError({ command: id2, by: "store", failures: error.failures, cause: error });
  }
}
function failed(item2, error) {
  if (error instanceof CommandError) return error;
  const failure = new CommandError({ command: item2.id, by: "code", failures: [errorMessage(error)], cause: error });
  log.error(failure);
  return failure;
}
function attempt2(item2, fn) {
  try {
    return fn();
  } catch (error) {
    throw failed(item2, error);
  }
}
var CommandError, DROPPED;
var init_commands = __esm({
  "srcts/commands/commands.ts"() {
    init_log2();
    init_store2();
    init_trace2();
    init_internal();
    init_core();
    CommandError = class extends Error {
      /**
       * The id of the command that was stopped, such as
       * { package: "blockr.core", id: "remove_block" }. It is left out only where
       * the store refused a batch as a whole, after the dry run of each command's
       * deltas had passed, which the first line says. There, a plugin class's
       * afterStep failed, or returned what the store refuses, and the failures name
       * the class.
       */
      command;
      /**
       * What stopped the command:
       * - "registry": the command registry refused to run it, as where no command
       *   has its id, its args fail their schema or the store holds no board.
       * - "preflight": its preflight() answered false. The assistant's edit tool
       *   reads this to tell the model what to check.
       * - "command": the command refused, throwing the refusal() of its context.
       * - "code": the command's own preflight(), prepare() or run() threw
       *   anything else. That is the cause, and the command registry has logged
       *   it at error.
       * - "store": the store refused its deltas. The StoreError is the cause.
       */
      by;
      /** Each failure, in a sentence. */
      failures;
      /**
       * The command's place in the batch that run() or plan() was given, counted
       * from 0, where it was stopped as one of a batch.
       */
      index;
      constructor(fields) {
        super(
          [firstLine(fields), ...fields.failures.map((failure) => `- ${failure}`)].join("\n"),
          fields.cause === void 0 ? void 0 : { cause: fields.cause }
        );
        this.name = "CommandError";
        this.by = fields.by;
        this.failures = fields.failures;
        if (fields.command !== void 0) this.command = fields.command;
        if (fields.index !== void 0) this.index = fields.index;
      }
    };
    DROPPED = "A board opened while it prepared, which drops it.";
  }
});

// srcts/commands/index.ts
var init_commands2 = __esm({
  "srcts/commands/index.ts"() {
    init_commands();
    init_core();
    init_schemas();
  }
});

// srcts/icons/index.ts
import {
  ArrowUp,
  Box,
  ChevronDown,
  CircleX,
  Ellipsis,
  File as File2,
  Folder,
  Info,
  Layers,
  Link,
  SquareArrowUpRightExit,
  Trash,
  TriangleExclamationPoint,
  X
} from "@blockr/ui/icons";
import { iconMarkup } from "@blockr/ui/icons";
var init_icons = __esm({
  "srcts/icons/index.ts"() {
  }
});

// srcts/card/footer.tsx
import { useCallback, useId, useState } from "react";
import { Icon } from "@blockr/ui";
import { jsx, jsxs } from "react/jsx-runtime";
function useFooter(status, notifications) {
  const shown2 = useShown(status);
  const opened = useOpened(OPEN_AT_START);
  return { status, shown: shown2, settled: isSettled(status, shown2), notifications, ...opened };
}
function usePills(notifications) {
  const opened = useOpened(NONE_OPEN);
  return { status: void 0, shown: void 0, settled: true, notifications, ...opened };
}
function useOpened(atStart) {
  const [open, setOpen] = useState(atStart);
  const panel = useId();
  const toggle = useCallback((severity) => {
    setOpen((was) => {
      const next = new Set(was);
      if (!next.delete(severity)) next.add(severity);
      return next;
    });
  }, []);
  return { open, toggle, panel };
}
function Footer({ status, shown: shown2, settled: settled2 }) {
  return /* @__PURE__ */ jsx(
    "footer",
    {
      "aria-busy": status?.running === true,
      "data-status": shown2?.status,
      className: `bc:min-h-4 bc:shrink-0 bc:px-5 bc:pb-1 bc:text-center bc:font-mono bc:text-xs bc:text-muted-foreground bc:transition-opacity ${settled2 ? "" : "bc:opacity-50"}`,
      children: shown2?.status === "ready" ? shown2.summary : null
    }
  );
}
function Pills({
  status,
  shown: shown2,
  settled: settled2,
  notifications,
  open,
  toggle,
  panel,
  className = "bc:justify-center bc:px-5"
}) {
  const pills = SEVERITIES2.flatMap((severity) => {
    const n = counted(shown2, notifications, severity);
    return n === 0 ? [] : [{ severity, n }];
  });
  if (pills.length === 0) return null;
  return /* @__PURE__ */ jsx(
    "div",
    {
      role: "group",
      "aria-label": "Status",
      "aria-busy": status?.running === true,
      className: `bc:flex bc:flex-wrap bc:items-center bc:gap-2 bc:font-mono bc:text-xs bc:transition-opacity ${className} ${settled2 ? "" : "bc:opacity-50"}`,
      children: pills.map(({ severity, n }) => {
        const mark = MARKS[severity];
        return /* @__PURE__ */ jsxs(
          "button",
          {
            type: "button",
            "aria-expanded": open.has(severity),
            "aria-controls": panel,
            onClick: () => {
              toggle(severity);
            },
            className: `bc:inline-flex bc:cursor-pointer bc:items-center bc:gap-1 bc:rounded-full bc:border-0 bc:px-1.5 bc:py-0.5 bc:font-mono bc:text-xs bc:hover:underline bc:aria-expanded:ring-1 bc:aria-expanded:ring-current ${mark.tint} ${mark.text}`,
            children: [
              /* @__PURE__ */ jsx(SeverityIcon, { severity }),
              severity === "error" ? mark.noun : `${String(n)} ${mark.noun}${n === 1 ? "" : "s"}`
            ]
          },
          severity
        );
      })
    }
  );
}
function Banners({ shown: shown2, notifications, open, panel }) {
  const listed2 = notifications.filter(
    (notification) => open.has(notification.severity)
  );
  const reason = shown2?.reason ?? null;
  if (reason !== null && open.has("message")) listed2.push({ severity: "message", message: reason });
  if (listed2.length === 0) return null;
  return /* @__PURE__ */ jsx("ul", { id: panel, "aria-label": "Conditions", className: "bc:m-0 bc:grid bc:list-none bc:gap-2 bc:p-0", children: listed2.map(({ severity, message }, i) => /* @__PURE__ */ jsx(Banner, { severity, message }, i)) });
}
function isSettled(status, shown2) {
  return status !== void 0 && status === shown2 && !status.running;
}
function counted(status, notifications, severity) {
  const n = notifications.filter((notification) => notification.severity === severity).length;
  return severity === "message" && (status?.reason ?? null) !== null ? n + 1 : n;
}
function Banner({ severity, message }) {
  const mark = MARKS[severity];
  return /* @__PURE__ */ jsxs(
    "li",
    {
      "data-severity": severity,
      className: `bc:flex bc:items-start bc:gap-2 bc:rounded-md bc:border-0 bc:border-l-4 bc:px-3 bc:py-2 ${mark.border} ${mark.tint}`,
      children: [
        /* @__PURE__ */ jsx("span", { className: `bc:mt-0.5 ${mark.text}`, children: /* @__PURE__ */ jsx(SeverityIcon, { severity }) }),
        /* @__PURE__ */ jsxs("span", { className: "bc:grid bc:min-w-0 bc:gap-0.5", children: [
          /* @__PURE__ */ jsx("span", { className: `bc:font-sans bc:text-xs bc:font-semibold ${mark.text}`, children: mark.label }),
          /* @__PURE__ */ jsx("span", { className: "bc:font-mono bc:text-xs bc:whitespace-pre-wrap", children: message })
        ] })
      ]
    }
  );
}
function SeverityIcon({ severity }) {
  return /* @__PURE__ */ jsx(Icon, { icon: SEVERITY_ICONS[severity], size: 12 });
}
function useShown(status) {
  const [kept, setKept] = useState(void 0);
  const now = status !== void 0 && status.status !== "stale" && status.status !== "unevaluated" ? status : void 0;
  if (now !== void 0 && now !== kept) setKept(now);
  return now ?? kept;
}
var SEVERITIES2, MARKS, SEVERITY_ICONS, OPEN_AT_START, NONE_OPEN;
var init_footer = __esm({
  "srcts/card/footer.tsx"() {
    init_icons();
    SEVERITIES2 = ["error", "warning", "message"];
    MARKS = {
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
    SEVERITY_ICONS = {
      error: CircleX,
      warning: TriangleExclamationPoint,
      message: Info
    };
    OPEN_AT_START = /* @__PURE__ */ new Set(["error"]);
    NONE_OPEN = /* @__PURE__ */ new Set();
  }
});

// srcts/card/mounted.tsx
import { useLayoutEffect, useRef } from "react";
import { jsx as jsx2 } from "react/jsx-runtime";
function Mounted({
  mount: mount2,
  label,
  className,
  data
}) {
  const ref = useRef(null);
  useLayoutEffect(() => {
    const el = ref.current;
    if (el === null) return;
    const cleanup = mount2(el);
    return () => {
      queueMicrotask(cleanup);
    };
  }, [mount2]);
  return /* @__PURE__ */ jsx2("div", { ref, role: label === void 0 ? void 0 : "region", "aria-label": label, className, ...data });
}
var init_mounted = __esm({
  "srcts/card/mounted.tsx"() {
  }
});

// srcts/card/status.ts
import { useState as useState2 } from "react";
function useSized(status) {
  const ready = status?.status === "ready";
  const [sized, setSized] = useState2(ready);
  if (ready && !sized) setSized(true);
  return sized || ready;
}
var init_status = __esm({
  "srcts/card/status.ts"() {
  }
});

// srcts/card/index.ts
var init_card = __esm({
  "srcts/card/index.ts"() {
    init_footer();
    init_mounted();
    init_status();
  }
});

// srcts/actions/dialog.tsx
var dialog_exports = {};
__export(dialog_exports, {
  drawDialog: () => drawDialog
});
import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import { Button, Dialog, Heading, Modal } from "@blockr/ui";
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
  const { mount: mount2 } = args;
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
        /* @__PURE__ */ jsx3(Mounted, { mount: mount2, className: "bc:min-w-0" })
      ] }) })
    }
  );
}
var WIDTH;
var init_dialog = __esm({
  "srcts/actions/dialog.tsx"() {
    init_card();
    WIDTH = "bc:min-w-[min(420px,100%)]";
  }
});

// srcts/actions/targets.ts
function kindsFailure(on, empty2) {
  if (!Array.isArray(on)) return "is no array of the kinds of target that it applies to";
  if (on.length === 0) return empty2;
  const other = on.find((kind) => typeof kind !== "string" || !Object.hasOwn(KINDS2, kind));
  return other === void 0 ? void 0 : `names ${JSON.stringify(other)}, which is none of the kinds of target, ${quoted(Object.keys(KINDS2))}`;
}
function idOf(target2, kind) {
  if (kind === "block") return "block" in target2 ? target2.block : void 0;
  if (kind === "link") return "link" in target2 ? target2.link : void 0;
  return "stack" in target2 ? target2.stack : void 0;
}
function blockOf(target2) {
  return idOf(target2, "block");
}
function inputOf(target2) {
  return "input" in target2 ? target2.input : void 0;
}
function heldBlock(board, target2) {
  const block = blockOf(target2);
  return block !== void 0 && Object.hasOwn(board.blocks, block) ? block : void 0;
}
function held2(board, target2, kind) {
  const objects = "selection" in target2 ? target2.selection : [target2];
  const kept = { block: board.blocks, link: board.links, stack: board.stacks }[kind];
  const ids2 = objects.flatMap((object2) => {
    const id2 = idOf(object2, kind);
    return id2 !== void 0 && Object.hasOwn(kept, id2) ? [id2] : [];
  });
  return [...new Set(ids2)];
}
function heldBlocks(board, target2) {
  return held2(board, target2, "block");
}
var KINDS2;
var init_targets = __esm({
  "srcts/actions/targets.ts"() {
    init_internal();
    KINDS2 = {
      board: true,
      block: true,
      input: true,
      link: true,
      stack: true,
      option: true,
      plugin: true,
      selection: true
    };
  }
});

// srcts/binding/binding.ts
function bind(host, key, next, last, given) {
  const [change, show2, options] = typeof key === "function" ? [next, last, given ?? {}] : [void 0, next, last ?? {}];
  const source = createSource(host);
  const held4 = source.value(key, change);
  const submitting = options.notifier === void 0 ? {} : { notifier: options.notifier };
  let shown2;
  let typed;
  let timer;
  let released = false;
  const display = (again = false) => {
    if (released || timer !== void 0) return;
    const value2 = held4.get();
    if (!again && shown2 !== void 0 && jsonEqual(shown2.value, value2)) return;
    shown2 = { value: value2 };
    show2(value2);
  };
  let unbuilt;
  const unbuild = (error) => {
    host.log.error(asError(error));
    unbuilt?.();
    unbuilt = options.notifier === void 0 ? host.notify({
      severity: "error",
      code: "change_failed",
      message: `The control failed to build the change it submits: ${errorMessage(error)}`
    }) : void 0;
  };
  const submit = async (value2) => {
    let submitted;
    try {
      submitted = held4.submit(value2, submitting);
    } catch (error) {
      unbuild(error);
      options.settled?.(error);
      return false;
    }
    unbuilt?.();
    unbuilt = void 0;
    try {
      if (submitted !== null) await submitted;
    } catch (error) {
      options.settled?.(error);
      return false;
    }
    options.settled?.(null);
    return true;
  };
  const send = () => {
    const value2 = typed;
    typed = void 0;
    if (value2 !== void 0) void submit(value2);
  };
  const flush = () => {
    if (timer === void 0) return;
    clearTimeout(timer);
    timer = void 0;
    send();
  };
  const off = source.onValues(() => {
    display();
  });
  display(true);
  return {
    get: () => held4.get(),
    async commit(value2) {
      const took = await submit(value2);
      if (!took) display(true);
      return took;
    },
    async unset() {
      const took = await submit(void 0);
      if (!took) display(true);
      return took;
    },
    type(value2) {
      if (released) return;
      typed = value2;
      clearTimeout(timer);
      timer = setTimeout(() => {
        timer = void 0;
        send();
      }, PAUSE);
    },
    flush,
    release() {
      if (released) return;
      released = true;
      off();
      flush();
    }
  };
}
function createSource(host) {
  if ("option" in host) {
    return {
      value(key) {
        const named5 = idText(host.option);
        if (typeof key === "function") {
          throw new TypeError(`The value of the board option "${named5}" is bound by its id, not through functions.`);
        }
        if (!isIdRecord(key) || key.package !== host.option.package || key.id !== host.option.id) {
          throw new Error(`The host of the board option "${named5}" holds no value ${JSON.stringify(key)}.`);
        }
        return {
          get: () => host.value(),
          submit(value2, opts) {
            if (jsonEqual(host.value(), value2)) return null;
            if (value2 === void 0) {
              return Promise.reject(new Error(`The board option "${named5}" always holds a value, so none of it is unset.`));
            }
            return host.submit(value2, opts);
          }
        };
      },
      onValues: (fn) => host.on("value", fn),
      onContext: () => () => void 0,
      inputs: () => null,
      request: (name2, args, opts) => host.request(name2, args, opts)
    };
  }
  return {
    value(key, change) {
      if (typeof key !== "string" && typeof key !== "function") {
        throw new TypeError(`A block's host holds its state args by name, not under ${JSON.stringify(key)}.`);
      }
      const read = typeof key === "function" ? key : (state2) => own(state2, key);
      const build = typeof key === "function" ? change : (value2) => ({ [key]: value2 });
      if (typeof build !== "function") {
        throw new TypeError("A binding made with a function that reads its value takes a second, which builds the change it submits.");
      }
      return {
        get: () => read(host.state()),
        submit(value2, opts) {
          const state2 = host.state();
          const next = build(value2, state2);
          return holds(state2, next) ? null : host.submit(next, opts);
        }
      };
    },
    onValues: (fn) => host.on("state", fn),
    onContext: (fn) => host.on("context", fn),
    inputs: () => host.context().inputs.map((input2) => ({ input: input2.input, revision: input2.revision })),
    request: (name2, args, opts) => host.request(name2, args, opts)
  };
}
function holds(state2, change) {
  return Object.entries(change).every(([arg, value2]) => jsonEqual(own(state2, arg), value2));
}
var PAUSE;
var init_binding = __esm({
  "srcts/binding/binding.ts"() {
    init_internal();
    PAUSE = 500;
  }
});

// srcts/binding/index.ts
var init_binding2 = __esm({
  "srcts/binding/index.ts"() {
    init_binding();
  }
});

// srcts/react/hooks.ts
import { useCallback as useCallback2, useLayoutEffect as useLayoutEffect2, useMemo, useRef as useRef2, useState as useState3, useSyncExternalStore } from "react";
function useValue(host, key, change) {
  const read = typeof key === "function" ? key : null;
  const name2 = typeof key === "function" ? null : key ?? "";
  const given = read === null || change === void 0 ? null : { read, change };
  const [value2, setValue] = useState3(() => held3(host, name2, { current: given }));
  const [error, setError] = useState3(null);
  const binding = useRef2(null);
  const functions = useRef2(given);
  useLayoutEffect2(() => {
    binding.current = start(host, name2, functions, setValue, setError);
    return () => {
      const bound = binding.current;
      binding.current = null;
      bound?.release();
    };
  }, [host, name2]);
  useLayoutEffect2(() => {
    if (read === null || change === void 0) return;
    const last = functions.current;
    if (last !== null && last.read === read && last.change === change) return;
    const moved = last === null || !readAlike(last.read, read, host.state());
    if (moved) binding.current?.release();
    functions.current = { read, change };
    if (moved) binding.current = start(host, name2, functions, setValue, setError);
  }, [read, change, host, name2]);
  return useMemo(
    () => ({
      value: value2,
      error,
      get: () => binding.current?.get() ?? held3(host, name2, functions),
      commit: (next) => binding.current?.commit(next) ?? Promise.resolve(false),
      unset: () => binding.current?.unset() ?? Promise.resolve(false),
      type: (next) => {
        binding.current?.type(next);
      },
      flush: () => {
        binding.current?.flush();
      }
    }),
    [value2, error, host, name2]
  );
}
function start(host, name2, functions, show2, refused2) {
  const options = {
    settled: (error) => {
      refused2(error === null ? null : errorMessage(error));
    },
    notifier: () => void 0
  };
  if ("option" in host) return bind(host, host.option, show2, options);
  if (name2 !== null) return bind(host, name2, show2, options);
  return bind(
    host,
    (state2) => functions.current?.read(state2),
    (value2, state2) => functions.current?.change(value2, state2) ?? {},
    show2,
    options
  );
}
function held3(host, name2, functions) {
  if ("option" in host) return host.value();
  return name2 === null ? functions.current?.read(host.state()) : own(host.state(), name2);
}
function readAlike(a, b, state2) {
  try {
    return jsonEqual(a(state2), b(state2));
  } catch {
    return false;
  }
}
function useBoard(core, select) {
  const subscribe = useCallback2(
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
        const value2 = select(board);
        last = { board, value: last !== void 0 && jsonEqual(last.value, value2) ? last.value : value2 };
      }
      return last.value;
    };
  }, [core, select]);
  return useSyncExternalStore(subscribe, read);
}
function useHistory(core) {
  const subscribe = useCallback2(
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
  const subscribe = useCallback2(
    (notify) => core.scheduler.subscribe((changed) => {
      if (changed.includes(block)) notify();
    }),
    [core, block]
  );
  return useSyncExternalStore(subscribe, () => core.scheduler.status(block));
}
function useNotified(core, about) {
  const subscribe = useCallback2(
    (notify) => core.notifications.subscribe(() => {
      notify();
    }),
    [core]
  );
  const all = useSyncExternalStore(subscribe, () => core.notifications.get());
  const [kind, id2] = about === null ? [] : Object.entries(about)[0] ?? [];
  return useMemo(
    () => kind === void 0 ? all : all.filter(
      (notification) => notification.about !== void 0 && notification.about[kind] === id2
    ),
    [all, kind, id2]
  );
}
var init_hooks = __esm({
  "srcts/react/hooks.ts"() {
    init_binding2();
    init_internal();
  }
});

// srcts/react/edits.ts
function runCommand(core, target2, args) {
  const running3 = isBatch3(target2) ? core.commands.run(target2) : core.commands.run(target2, args);
  return running3.then(
    () => true,
    () => false
  );
}
function isBatch3(target2) {
  return Array.isArray(target2);
}
var init_edits = __esm({
  "srcts/react/edits.ts"() {
  }
});

// srcts/react/storage.ts
import { useEffect, useMemo as useMemo2, useRef as useRef3, useSyncExternalStore as useSyncExternalStore2 } from "react";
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
  const changes2 = useSyncExternalStore2(followed.subscribe, followed.snapshot);
  useBoard(core);
  const drawn3 = storage !== void 0 && changes2 instanceof Error ? { plugin: storage.plugin, controls: [], failure: changes2, sharedIds: [] } : storageControls(core);
  const logged = useRef3({});
  useEffect(() => {
    const failure = drawn3?.failure;
    const shared = drawn3 === void 0 || drawn3.sharedIds.length === 0 ? void 0 : `Storage controls of one list of the plugin "${idText(drawn3.plugin)}" share the ids ${quoted(drawn3.sharedIds)}, so only the first of each draws.`;
    const last = logged.current;
    logged.current = { failure: failure?.message, shared };
    if (drawn3 === void 0) return;
    const attributes = idAttributes("blockr.plugin.class_id", drawn3.plugin);
    if (failure !== void 0 && failure.message !== last.failure) core.log("blockr.core").error(failure, attributes);
    if (shared !== void 0 && shared !== last.shared) core.log("blockr.core").error(shared, attributes);
  });
  return drawn3;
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
  let changes2 = 0;
  let failure;
  return {
    subscribe: (changed) => {
      if (found?.storage.subscribe === void 0) return () => void 0;
      try {
        return found.storage.subscribe(() => {
          changes2++;
          changed();
        });
      } catch (error) {
        failure = controlsFailure(core, found.plugin, error);
        return () => void 0;
      }
    },
    snapshot: () => failure ?? changes2
  };
}
function controlsFailure(core, plugin, error) {
  const name2 = core.plugins.appPlugins().get(plugin)?.name ?? idText(plugin);
  return new Error(`The storage controls of the plugin "${name2}" failed: ${errorMessage(error)}`, { cause: error });
}
function distinct(list, shared) {
  const seen = /* @__PURE__ */ new Set();
  const kept = [];
  for (const control of list) {
    if (!KINDS3.has(control.kind)) continue;
    if (seen.has(control.id)) {
      shared.add(control.id);
      continue;
    }
    seen.add(control.id);
    kept.push(control.kind === "menu" ? { ...control, items: distinct(control.items, shared) } : control);
  }
  return kept;
}
var KINDS3;
var init_storage = __esm({
  "srcts/react/storage.ts"() {
    init_internal();
    init_hooks();
    KINDS3 = /* @__PURE__ */ new Set(["button", "menu", "status"]);
  }
});

// srcts/react/shortcuts.ts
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
function editable(target2) {
  if (!(target2 instanceof HTMLElement)) return false;
  return target2.isContentEditable || ["INPUT", "TEXTAREA", "SELECT"].includes(target2.tagName);
}
var UNDO_SHORTCUTS, REDO_SHORTCUTS;
var init_shortcuts2 = __esm({
  "srcts/react/shortcuts.ts"() {
    init_internal();
    init_storage();
    UNDO_SHORTCUTS = ["Mod+Z"];
    REDO_SHORTCUTS = ["Mod+Shift+Z", "Mod+Y"];
  }
});

// srcts/react/module.tsx
import { Component } from "react";
import { flushSync as flushSync2 } from "react-dom";
import { createRoot as createRoot2 } from "react-dom/client";
import { jsx as jsx4 } from "react/jsx-runtime";
function reactModule(Draw) {
  return {
    render({ el, ...props }) {
      const root = createRoot2(el);
      flushSync2(() => {
        root.render(/* @__PURE__ */ jsx4(Draw, { ...props }));
      });
      return () => {
        root.unmount();
      };
    }
  };
}
var init_module = __esm({
  "srcts/react/module.tsx"() {
    init_internal();
    init_hooks();
  }
});

// srcts/react/index.ts
var init_react = __esm({
  "srcts/react/index.ts"() {
    init_hooks();
    init_edits();
    init_shortcuts2();
    init_storage();
    init_module();
  }
});

// srcts/ui/blocks.tsx
import { ComboBoxItem, Text } from "@blockr/ui";
import { jsx as jsx5, jsxs as jsxs3 } from "react/jsx-runtime";
function blockItem(board, registry, id2) {
  const block = own(board.blocks, id2);
  const cls = block === void 0 ? void 0 : registry.get(block.registry_id)?.name ?? idText(block.registry_id);
  return { id: id2, name: block?.name ?? id2, detail: cls === void 0 ? id2 : `${id2} \xB7 ${cls}` };
}
function blockTexts(item2) {
  return [item2.name, item2.detail, item2.id];
}
function blockRow(item2) {
  return /* @__PURE__ */ jsxs3(ComboBoxItem, { id: item2.id, textValue: item2.name, children: [
    /* @__PURE__ */ jsx5(Text, { slot: "label", className: "bc:shrink-0 bc:truncate", children: item2.name }),
    /* @__PURE__ */ jsx5(Text, { slot: "description", children: item2.detail })
  ] });
}
var init_blocks2 = __esm({
  "srcts/ui/blocks.tsx"() {
    init_internal();
  }
});

// srcts/ui/edits.ts
import { useMemo as useMemo3, useState as useState4 } from "react";
function useEdits(core) {
  const [refusal2, setRefusal] = useState4(null);
  return useMemo3(() => {
    const opts = { notifier: () => void 0 };
    function run(title, target2, given) {
      setRefusal(null);
      const running3 = isCommandName(target2) ? core.commands.run(target2, given, "user", opts) : typeof given === "function" ? given(target2, opts) : core.commands.run(target2, "user", opts);
      return running3.then(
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
function notifiedReasons(notifications) {
  return notifications.flatMap(({ message }) => {
    const [, ...lines] = message.split("\n");
    const failures = lines.filter((line) => line.startsWith("- "));
    return failures.length > 0 && failures.length === lines.length ? failures.map((line) => line.slice(2)) : [message];
  });
}
function isSentences(x) {
  return Array.isArray(x) && x.length > 0 && x.every((item2) => typeof item2 === "string");
}
function isCommandName(target2) {
  return !Array.isArray(target2);
}
var init_edits2 = __esm({
  "srcts/ui/edits.ts"() {
    init_internal();
  }
});

// srcts/ui/search.ts
import { useState as useState5 } from "react";
import { useFilter } from "@blockr/ui";
function useFiltered(items, texts, query) {
  const { contains } = useFilter({ sensitivity: "base" });
  const needle = query.trim();
  return needle === "" ? items : items.filter((item2) => texts(item2).some((text) => contains(text, needle)));
}
function useSearch(all, texts, none = "No options", start3 = "") {
  const [query, setQuery] = useState5(start3);
  const [started, setStarted] = useState5(start3 !== "");
  const items = useFiltered(all, texts, query);
  return {
    items,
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
var init_search = __esm({
  "srcts/ui/search.ts"() {
  }
});

// srcts/ui/table.tsx
import { useState as useState6 } from "react";
import { Button as Button2, SearchField } from "@blockr/ui";
import { jsx as jsx6, jsxs as jsxs4 } from "react/jsx-runtime";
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
function useTableView(rows, texts, size = PAGE_SIZE) {
  const [query, setQueryState] = useState6("");
  const [page, setPage] = useState6(1);
  const matching = useFiltered(rows, texts, query);
  const shown2 = Math.min(page, Math.max(1, Math.ceil(matching.length / size)));
  const first = (shown2 - 1) * size;
  const onPage = matching.slice(first, first + size);
  return {
    rows: onPage,
    query,
    setQuery: (next) => {
      setQueryState(next);
      setPage(1);
    },
    found: matching.length,
    page: pageOf(shown2, size, onPage.length, matching.length),
    setPage
  };
}
function TableSearch({ label, view }) {
  return /* @__PURE__ */ jsx6("search", { children: /* @__PURE__ */ jsx6(SearchField, { label, spellCheck: "false", autoComplete: "off", value: view.query, onChange: view.setQuery }) });
}
function Pager({ label, page, onPage }) {
  return /* @__PURE__ */ jsxs4("nav", { "aria-label": label, className: "bc:flex bc:items-center bc:justify-between bc:gap-2 bc:pt-1 bc:text-xs bc:text-muted-foreground", children: [
    /* @__PURE__ */ jsx6("span", { "aria-live": "polite", children: rowsText(page) }),
    (page.page > 1 || page.more) && /* @__PURE__ */ jsxs4("span", { className: "bc:flex bc:items-center bc:gap-2", children: [
      /* @__PURE__ */ jsx6(
        Button2,
        {
          variant: "secondary",
          isDisabled: page.page <= 1,
          onPress: () => {
            onPage(page.page - 1);
          },
          children: "Previous"
        }
      ),
      /* @__PURE__ */ jsx6("span", { children: pageText(page) }),
      /* @__PURE__ */ jsx6(
        Button2,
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
var PAGE_SIZE;
var init_table = __esm({
  "srcts/ui/table.tsx"() {
    init_search();
    PAGE_SIZE = 10;
  }
});

// srcts/ui/ui.tsx
import { useRef as useRef4, useState as useState7 } from "react";
import { flushSync as flushSync3 } from "react-dom";
import { createRoot as createRoot3 } from "react-dom/client";
import { Button as Button3, Icon as Icon2 } from "@blockr/ui";
import { jsx as jsx7, jsxs as jsxs5 } from "react/jsx-runtime";
function ActionsButton({
  ref,
  label,
  open
}) {
  const own2 = useRef4(null);
  const button = ref ?? own2;
  const [expanded, setExpanded] = useState7(false);
  return /* @__PURE__ */ jsx7(
    Button3,
    {
      ref: button,
      variant: "quiet",
      "aria-label": label,
      "aria-haspopup": "menu",
      "aria-expanded": expanded,
      onPress: () => {
        const el = button.current;
        if (el === null) return;
        let closedAlready = false;
        open(el, () => {
          closedAlready = true;
          setExpanded(false);
        });
        setExpanded(!closedAlready);
      },
      children: /* @__PURE__ */ jsx7(Icon2, { icon: Ellipsis })
    }
  );
}
function drawForm(el, form) {
  const root = createRoot3(el);
  flushSync3(() => {
    root.render(form);
  });
  return () => {
    root.unmount();
  };
}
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
        /* @__PURE__ */ jsx7("span", { className: `bc:mt-0.5 ${mark.text}`, children: /* @__PURE__ */ jsx7(SeverityIcon, { severity: "error" }) }),
        /* @__PURE__ */ jsxs5("div", { className: "bc:grid bc:min-w-0 bc:flex-1 bc:gap-1 bc:text-sm bc:break-words", children: [
          /* @__PURE__ */ jsx7("p", { className: `bc:m-0 bc:font-semibold ${mark.text}`, children: title }),
          reasons2.length === 1 ? /* @__PURE__ */ jsx7("p", { className: "bc:m-0 bc:whitespace-pre-wrap", children: reasons2[0] }) : /* @__PURE__ */ jsx7("ul", { className: "bc:m-0 bc:list-disc bc:pl-5", children: reasons2.map((reason, i) => /* @__PURE__ */ jsx7("li", { className: "bc:whitespace-pre-wrap", children: reason }, i)) })
        ] })
      ]
    }
  );
}
var classes, identifier;
var init_ui = __esm({
  "srcts/ui/ui.tsx"() {
    init_card();
    init_icons();
    classes = {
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
    identifier = { spellCheck: "false", autoCapitalize: "none", autoCorrect: "off" };
  }
});

// srcts/ui/index.ts
var init_ui2 = __esm({
  "srcts/ui/index.ts"() {
    init_blocks2();
    init_edits2();
    init_search();
    init_table();
    init_ui();
  }
});

// srcts/picker/picker.tsx
import { useMemo as useMemo4, useState as useState8 } from "react";
import { flushSync as flushSync4 } from "react-dom";
import { Button as Button4, ComboBox, ComboBoxItem as ComboBoxItem2, ComboBoxSection, Form, Select, SelectItem, Text as Text2, TextField } from "@blockr/ui";
import { jsx as jsx8, jsxs as jsxs6 } from "react/jsx-runtime";
function drawPicker(el, props) {
  return drawForm(el, /* @__PURE__ */ jsx8(BlockPicker, { ...props }));
}
function BlockPicker({ core, mode, done, filter = "", autofocus = false }) {
  const registry = core.blockRegistry();
  const edits = useEdits(core);
  const [picked, setPicked] = useState8(void 0);
  const [input2, setInput] = useState8(void 0);
  const [inputName, setInputName] = useState8("");
  const [place, setPlace] = useState8(void 0);
  const [id2, setId] = useState8("");
  const [name2, setName] = useState8("");
  const [errors, setErrors] = useState8({});
  const [busy, setBusy] = useState8(false);
  const takes = mode.kind === "after" || mode.kind === "on";
  const options = useMemo4(() => blockClasses(registry, (entry2) => !takes || entry2.inputs.length > 0), [registry, takes]);
  const search = useSearch(
    options,
    (item2) => [item2.name, item2.description, item2.registryId.id, item2.category, item2.pkg ?? "", ...item2.keywords],
    "No block class to pick.",
    filter
  );
  const pickedItem = picked === void 0 ? void 0 : options.find((item2) => item2.key === picked);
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
    flushSync4(() => {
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
        /* @__PURE__ */ jsx8(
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
              setErrors((now) => without3(now, "registry"));
            },
            children: (category) => /* @__PURE__ */ jsx8(ComboBoxSection, { id: category.id, title: category.name, items: category.items, children: (item2) => /* @__PURE__ */ jsxs6(ComboBoxItem2, { id: item2.key, textValue: item2.name, children: [
              /* @__PURE__ */ jsx8(Text2, { slot: "label", className: "bc:shrink-0 bc:truncate", children: item2.name }),
              item2.description === "" ? null : /* @__PURE__ */ jsx8(Text2, { slot: "description", children: item2.description }),
              item2.pkg === null ? null : /* @__PURE__ */ jsx8("span", { className: BADGE, children: item2.pkg })
            ] }) })
          }
        ),
        link.kind === "pick" ? /* @__PURE__ */ jsx8(
          Select,
          {
            label: link.label,
            isRequired: true,
            items: link.inputs.map((input3) => ({ id: input3 })),
            value: chosen ?? null,
            onChange: (key) => {
              if (key !== null) setInput(String(key));
            },
            children: (item2) => /* @__PURE__ */ jsx8(SelectItem, { id: item2.id, children: item2.id })
          }
        ) : null,
        link.kind === "name" ? /* @__PURE__ */ jsxs6("div", { className: places === void 0 ? "bc:grid" : "bc:grid bc:grid-cols-2 bc:items-start bc:gap-2", children: [
          /* @__PURE__ */ jsx8(
            TextField,
            {
              label: link.label,
              value: inputName,
              description: "Optional. Leave it empty for an input without a name, which the block takes in the order of its links.",
              errorMessage: errors.input,
              isInvalid: errors.input !== void 0,
              autoComplete: "off",
              onChange: (value2) => {
                setInputName(value2);
                setErrors((now) => without3(now, "input"));
              },
              onBlur: () => {
                setErrors((now) => ({ ...now, ...optional("input", inputNameError(inputName, link.taken)) }));
              }
            }
          ),
          places === void 0 ? null : /* @__PURE__ */ jsx8(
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
              children: (item2) => /* @__PURE__ */ jsx8(SelectItem, { id: item2.id, children: item2.id })
            }
          )
        ] }) : null,
        link.kind === "fixed" ? /* @__PURE__ */ jsx8("p", { className: classes.hint, children: link.line }) : null,
        link.kind === "no_free_inputs" ? /* @__PURE__ */ jsx8("p", { className: classes.alert, children: link.why }) : null,
        /* @__PURE__ */ jsxs6("div", { className: "bc:grid bc:grid-cols-2 bc:items-start bc:gap-2", children: [
          /* @__PURE__ */ jsx8(
            TextField,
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
                setErrors((now) => without3(now, "id"));
              },
              onBlur: () => {
                setErrors((now) => ({ ...now, ...optional("id", blockIdError(id2, core.store.board())) }));
              }
            }
          ),
          /* @__PURE__ */ jsx8(
            TextField,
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
        /* @__PURE__ */ jsx8("div", { children: /* @__PURE__ */ jsx8(Button4, { type: "submit", variant: "primary", isDisabled: busy || link.kind === "no_free_inputs", children: "Add block" }) }),
        /* @__PURE__ */ jsx8(Refusal, { refusal: edits.refusal })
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
  const named5 = `the input "${input2}" of "${name2}"`;
  if (free.includes(input2)) return { kind: "fixed", input: input2, line: `The new block feeds ${named5}.` };
  return { kind: "no_free_inputs", why: `A link feeds ${named5} already.` };
}
function pickedBatch(core, mode, on, args, into, before) {
  const block = typeof args.id === "string" ? args.id : core.mintId((id2) => Object.hasOwn(core.store.board().blocks, id2));
  const add = { id: core.id(CORE2, "add_block"), args: { ...args, id: block } };
  const linked = (from, to, id2) => ({
    id: core.id(CORE2, "add_link"),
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
      return [add, linked(block, mode.to, link), { id: core.id(CORE2, "change_link"), args: { id: link, before } }];
    }
    case "on":
      return on === void 0 ? [] : [add, linked(on.from, block), { id: core.id(CORE2, "change_link"), args: { id: mode.link, from: block } }];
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
  for (const item2 of items) {
    const members = categories.get(item2.category) ?? [];
    members.push(item2);
    categories.set(item2.category, members);
  }
  return [...categories].map(([name2, members]) => ({ id: `category:${name2}`, name: name2, items: members }));
}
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
function without3(errors, key) {
  return Object.fromEntries(Object.entries(errors).filter(([field]) => field !== key));
}
var BADGE;
var init_picker = __esm({
  "srcts/picker/picker.tsx"() {
    init_commands2();
    init_react();
    init_ui2();
    init_internal();
    BADGE = "bc:ml-auto bc:shrink-0 bc:rounded-sm bc:border bc:border-border bc:px-1 bc:text-xs bc:text-muted-foreground";
  }
});

// srcts/picker/index.ts
var picker_exports = {};
__export(picker_exports, {
  BlockPicker: () => BlockPicker,
  blockIdError: () => blockIdError,
  drawPicker: () => drawPicker,
  focusFirstInvalid: () => focusFirstInvalid,
  isVariadic: () => isVariadic,
  without: () => without3
});
var init_picker2 = __esm({
  "srcts/picker/index.ts"() {
    init_picker();
  }
});

// srcts/actions/link-form.tsx
var link_form_exports = {};
__export(link_form_exports, {
  createLinkForm: () => createLinkForm,
  editLinkForm: () => editLinkForm
});
import { useState as useState9 } from "react";
import { flushSync as flushSync5 } from "react-dom";
import { Button as Button5, ComboBox as ComboBox2, Form as Form2, Select as Select2, SelectItem as SelectItem2, TextField as TextField2 } from "@blockr/ui";
import { jsx as jsx9, jsxs as jsxs7 } from "react/jsx-runtime";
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
  const link = useBoard(core, (board) => own(board.links, id2));
  return link === void 0 ? null : /* @__PURE__ */ jsx9(LinkForm, { core, editing: { id: id2, link }, done });
}
function LinkForm({
  core,
  start: start3 = {},
  fixed: fixed2,
  fixedInput: fixedInput2,
  editing,
  done
}) {
  const except = editing?.id;
  const [from, setFrom] = useState9(editing?.link.from ?? start3.from);
  const [to, setTo] = useState9(editing?.link.to ?? start3.to);
  const [input2, setInput] = useState9(editing?.link.input ?? start3.input);
  const [name2, setName] = useState9(
    () => editing !== void 0 && isVariadicBlock(core.store.board(), core.blockRegistry(), editing.link.to) ? editing.link.input : ""
  );
  const [place, setPlace] = useState9(void 0);
  const [errors, setErrors] = useState9({});
  const [busy, setBusy] = useState9(false);
  const edits = useEdits(core);
  const { source, target: target2, fromOptions, toOptions, variadic: variadic2, offered, chosen, hint, taken, among, fixedLine, targetName, few } = useBoard(
    core,
    (board) => {
      const registry = core.blockRegistry();
      const others = withoutLink(board, except);
      const held4 = (block) => block !== void 0 && own(board.blocks, block) !== void 0;
      const source2 = held4(from) ? from : void 0;
      const target3 = held4(to) ? to : void 0;
      const free = target3 === void 0 ? [] : freeInputs(others, registry, target3) ?? [];
      const variadic3 = isVariadic(free);
      const offered2 = !variadic3 && editing !== void 0 && target3 === editing.link.to ? classInputs(board, registry, target3) : free;
      const chosen2 = variadic3 ? void 0 : input2 !== void 0 && offered2.includes(input2) ? input2 : free[0];
      return {
        source: source2,
        target: target3,
        ...ends(others, registry, source2, target3),
        variadic: variadic3,
        offered: offered2,
        chosen: chosen2,
        // What the form says below the input where another link feeds the one
        // picked, so that applying the form swaps the inputs of the two links.
        hint: editing !== void 0 && target3 === editing.link.to && chosen2 !== void 0 ? swapHint(board, registry, editing, chosen2) : void 0,
        taken: target3 === void 0 ? [] : namesInto(board, target3, except),
        // Where the link goes into a variadic block, the block's other links
        // and the place that the link falls in where nothing moves it, which
        // the form offers until the user picks another.
        among: target3 === void 0 || !variadic3 ? void 0 : placeAmong(board, target3, except),
        fixedLine: fixed2 === void 0 ? void 0 : fixedEnd(board, fixed2, fixed2 === "from" ? from : to, fixedInput2),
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
      ...variadic2 ? optional2("input", inputNameError(name2, taken)) : {}
    };
  }
  function batch2(source2, target3) {
    const linkInput = fixedInput2 ?? (variadic2 ? name2.trim() : chosen);
    const link = { from: source2, to: target3, ...linkInput === void 0 ? {} : { input: linkInput } };
    const moved = among !== void 0 && position !== void 0 && position !== among.place;
    const before = moved ? among.others[position - 1] ?? null : void 0;
    if (editing === void 0) {
      const id2 = core.mintId((minted) => Object.hasOwn(core.store.board().links, minted));
      const added = { id: core.id(CORE2, "add_link"), args: { id: id2, ...link } };
      return before === void 0 ? [added] : [added, { id: core.id(CORE2, "change_link"), args: { id: id2, before } }];
    }
    return [{ id: core.id(CORE2, "change_link"), args: { id: editing.id, ...link, ...before === void 0 ? {} : { before } } }];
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
    const calls = batch2(source, target2);
    setBusy(true);
    await edits.run(title, calls, done);
    setBusy(false);
  }
  return /* @__PURE__ */ jsxs7(
    Form2,
    {
      "aria-label": editing === void 0 ? "Add link" : "Change link",
      validationBehavior: "aria",
      onSubmit: (event) => {
        void submit(event);
      },
      children: [
        fixedLine === void 0 ? null : /* @__PURE__ */ jsx9("p", { className: classes.hint, children: fixedLine }),
        /* @__PURE__ */ jsxs7("div", { className: fixed2 === void 0 ? "bc:grid bc:grid-cols-2 bc:items-start bc:gap-2" : "bc:grid", children: [
          fixed2 === "from" ? null : /* @__PURE__ */ jsx9(
            ComboBox2,
            {
              label: "From",
              ...fromSearch,
              value: source ?? null,
              placeholder: "Search blocks",
              isInvalid: errors.from !== void 0,
              errorMessage: errors.from,
              onChange: (key) => {
                setFrom(key === null ? void 0 : String(key));
                setErrors((now) => without3(now, "from"));
              },
              children: blockRow
            }
          ),
          fixed2 === "to" ? null : /* @__PURE__ */ jsx9(
            ComboBox2,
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
                setErrors((now) => without3(without3(now, "to"), "input"));
              },
              children: blockRow
            }
          )
        ] }),
        target2 === void 0 || fixedInput2 !== void 0 ? null : variadic2 ? /* @__PURE__ */ jsxs7("div", { className: among === void 0 ? "bc:grid" : "bc:grid bc:grid-cols-2 bc:items-start bc:gap-2", children: [
          /* @__PURE__ */ jsx9(
            TextField2,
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
                setErrors((now) => without3(now, "input"));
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
              children: (item2) => /* @__PURE__ */ jsx9(SelectItem2, { id: item2.id, children: item2.id })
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
            children: (item2) => /* @__PURE__ */ jsx9(SelectItem2, { id: item2.id, children: item2.id })
          }
        ),
        editing === void 0 && few ? /* @__PURE__ */ jsx9("p", { className: classes.hint, children: "A link joins two blocks, so the board needs two blocks first." }) : null,
        /* @__PURE__ */ jsx9("div", { className: "bc:flex bc:gap-2", children: /* @__PURE__ */ jsx9(Button5, { type: "submit", variant: "primary", isDisabled: busy, children: editing === void 0 ? "Add link" : "Apply" }) }),
        /* @__PURE__ */ jsx9(Refusal, { refusal: edits.refusal })
      ]
    }
  );
}
function ends(board, registry, source, target2) {
  const graph = createGraph(board);
  const upstream = source === void 0 ? /* @__PURE__ */ new Set() : graph.withUpstream([source]);
  const downstream = target2 === void 0 ? /* @__PURE__ */ new Set() : graph.withDownstream([target2]);
  const ids2 = Object.keys(board.blocks);
  return {
    fromOptions: ids2.filter((id2) => !downstream.has(id2)).map((id2) => blockItem(board, registry, id2)),
    toOptions: ids2.filter((id2) => !upstream.has(id2) && takesLink(board, registry, id2)).map((id2) => blockItem(board, registry, id2))
  };
}
function swapHint(board, registry, editing, input2) {
  const other = linkFeeding(board, registry, editing.link.to, input2, editing.id);
  const from = other === void 0 ? void 0 : own(board.links, other)?.from;
  if (from === void 0) return void 0;
  return `The link from "${blockName(board, from)}" feeds "${input2}". Applying gives that link "${editing.link.input}", so the two links swap their inputs.`;
}
function placeAmong(board, to, id2) {
  const ids2 = Object.keys(board.links).filter((other) => other === id2 || own(board.links, other)?.to === to);
  const others = ids2.filter((other) => other !== id2);
  return { others, place: id2 === void 0 ? others.length + 1 : ids2.indexOf(id2) + 1 };
}
function withoutLink(board, id2) {
  if (id2 === void 0 || !Object.hasOwn(board.links, id2)) return board;
  const links = Object.fromEntries(Object.entries(board.links).filter(([other]) => other !== id2));
  return { ...board, links };
}
function optional2(key, error) {
  return error === void 0 ? {} : { [key]: error };
}
var createLinkForm, editLinkForm;
var init_link_form = __esm({
  "srcts/actions/link-form.tsx"() {
    init_commands2();
    init_graph2();
    init_picker2();
    init_react();
    init_ui2();
    init_internal();
    createLinkForm = {
      render({ el, core, target: target2, picked, done }) {
        const given = picked === void 0 ? {} : startOf(picked);
        if ("input" in target2) {
          const input2 = target2.input === "" ? {} : { input: target2.input };
          const fixedInput2 = target2.input === "" ? {} : { fixedInput: target2.input };
          return drawForm(el, /* @__PURE__ */ jsx9(LinkForm, { core, start: { ...given, to: target2.block, ...input2 }, fixed: "to", ...fixedInput2, done }));
        }
        if (!("block" in target2)) return drawForm(el, /* @__PURE__ */ jsx9(LinkForm, { core, start: given, done }));
        const { block } = target2;
        const fixed2 = given.to === block ? "to" : "from";
        const start3 = fixed2 === "to" ? { ...given, to: block } : { ...given, from: block };
        return drawForm(el, /* @__PURE__ */ jsx9(LinkForm, { core, start: start3, fixed: fixed2, done }));
      }
    };
    editLinkForm = {
      render({ el, core, target: target2, done }) {
        if (!("link" in target2)) return void 0;
        return drawForm(el, /* @__PURE__ */ jsx9(EditLink, { core, id: target2.link, done }));
      }
    };
  }
});

// srcts/actions/palette.ts
function suggestedColor(stacks) {
  const used = new Set(stacks.map((stack) => stack.color?.toLowerCase()));
  return PALETTE.find((color2) => !used.has(color2)) ?? PALETTE[stacks.length % PALETTE.length] ?? PALETTE[0];
}
var PALETTE;
var init_palette = __esm({
  "srcts/actions/palette.ts"() {
    PALETTE = ["#66c2a5", "#fc8d62", "#8da0cb", "#e78ac3", "#a6d854", "#ffd92f", "#e5c494", "#b3b3b3"];
  }
});

// srcts/actions/stack-form.tsx
var stack_form_exports = {};
__export(stack_form_exports, {
  createStackForm: () => createStackForm,
  editStackForm: () => editStackForm
});
import { useState as useState10 } from "react";
import {
  Button as Button6,
  Checkbox,
  ColorArea,
  ColorField,
  ColorPicker,
  ColorSlider,
  ColorSwatchPicker,
  ColorSwatchPickerItem,
  ComboBox as ComboBox3,
  ComboBoxSection as ComboBoxSection2,
  Form as Form3,
  TextField as TextField3
} from "@blockr/ui";
import { jsx as jsx10, jsxs as jsxs8 } from "react/jsx-runtime";
function EditStack({ core, id: id2, done }) {
  const stack = useBoard(core, (board) => own(board.stacks, id2));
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
  const fixed2 = editing === void 0 && given.length > 0;
  const [busy, setBusy] = useState10(false);
  const edits = useEdits(core);
  const { options, kept, fallbackName, line } = useBoard(core, (board) => {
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
        const item2 = blockItem(board, registry, id2);
        const other = holder.get(id2);
        return other === void 0 ? { ...item2, free: true } : { ...item2, free: false, detail: `${item2.detail} \xB7 leaves the stack ${other}` };
      }),
      kept: kept2,
      fallbackName: editing === void 0 ? suggestedName(Object.values(board.stacks)) : editing.stack.name,
      // The line that names the new stack's blocks, where the target fixes
      // them.
      line: fixed2 ? stackOf(board, kept2) : void 0
    };
  });
  const search = useSearch(options, blockTexts, "The board holds no block.");
  const sections = [
    { id: "free", title: "In no stack", items: search.items.filter((item2) => item2.free) },
    { id: "held", title: "In another stack", items: search.items.filter((item2) => !item2.free) }
  ].filter((section) => section.items.length > 0);
  function batch2() {
    const trimmed = name2.trim();
    const hex3 = color2 === null ? null : stackColor(color2);
    if (editing === void 0) {
      const id3 = core.mintId((minted) => Object.hasOwn(core.store.board().stacks, minted));
      return [{ id: core.id(CORE2, "add_stack"), args: { id: id3, blocks: kept, color: hex3, ...trimmed === "" ? {} : { name: trimmed } } }];
    }
    const { id: id2, stack } = editing;
    const changed = {
      ...trimmed === "" || trimmed === stack.name ? {} : { name: trimmed },
      ...sameBlocks(kept, stack.blocks) ? {} : { blocks: kept },
      ...sameColor(hex3, stack.color) ? {} : { color: hex3 }
    };
    return Object.keys(changed).length === 0 ? [] : [{ id: core.id(CORE2, "change_stack"), args: { id: id2, ...changed } }];
  }
  async function submit(event) {
    event.preventDefault();
    if (busy) return;
    const title = editing === void 0 ? "Could not add the stack." : `Could not change the stack "${editing.stack.name}".`;
    const calls = batch2();
    setBusy(true);
    await edits.run(title, calls, done);
    setBusy(false);
  }
  return /* @__PURE__ */ jsxs8(
    Form3,
    {
      "aria-label": editing === void 0 ? "Add stack" : "Change stack",
      validationBehavior: "aria",
      onSubmit: (event) => {
        void submit(event);
      },
      children: [
        line === void 0 ? null : /* @__PURE__ */ jsx10("p", { className: classes.hint, children: line }),
        /* @__PURE__ */ jsxs8("div", { className: "bc:grid bc:grid-cols-2 bc:items-start bc:gap-2", children: [
          /* @__PURE__ */ jsx10(
            TextField3,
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
        fixed2 ? null : /* @__PURE__ */ jsx10(
          ComboBox3,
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
        /* @__PURE__ */ jsx10("div", { className: "bc:flex bc:gap-2", children: /* @__PURE__ */ jsx10(Button6, { type: "submit", variant: "primary", isDisabled: busy, children: editing === void 0 ? "Add stack" : "Apply" }) }),
        /* @__PURE__ */ jsx10(Refusal, { refusal: edits.refusal })
      ]
    }
  );
}
function StackColor({ color: color2, onChange }) {
  const [last, setLast] = useState10(color2 ?? PALETTE[0]);
  const shown2 = color2 ?? last;
  return /* @__PURE__ */ jsxs8("fieldset", { className: classes.fieldset, children: [
    /* @__PURE__ */ jsx10("legend", { className: classes.legend, children: "Colour" }),
    /* @__PURE__ */ jsxs8("div", { className: "bc:flex bc:flex-wrap bc:items-center bc:gap-x-3 bc:gap-y-1", children: [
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
      /* @__PURE__ */ jsxs8(
        ColorPicker,
        {
          label: stackColor(shown2).toUpperCase(),
          value: shown2,
          isDisabled: color2 === null,
          onChange: (picked) => {
            setLast(picked);
            onChange(picked);
          },
          children: [
            /* @__PURE__ */ jsx10(ColorArea, { colorSpace: "hsb", xChannel: "saturation", yChannel: "brightness" }),
            /* @__PURE__ */ jsx10(ColorSlider, { colorSpace: "hsb", channel: "hue" }),
            /* @__PURE__ */ jsx10(ColorField, { label: "Hex" }),
            /* @__PURE__ */ jsx10(ColorSwatchPicker, { "aria-label": "Palette", className: "bc:max-w-36", children: PALETTE.map((hex3) => /* @__PURE__ */ jsx10(ColorSwatchPickerItem, { color: hex3 }, hex3)) })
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
var createStackForm, editStackForm;
var init_stack_form = __esm({
  "srcts/actions/stack-form.tsx"() {
    init_commands2();
    init_react();
    init_ui2();
    init_internal();
    init_palette();
    init_targets();
    createStackForm = {
      render({ el, core, target: target2, done }) {
        return drawForm(el, /* @__PURE__ */ jsx10(StackForm, { core, given: heldBlocks(core.store.board(), target2), done }));
      }
    };
    editStackForm = {
      render({ el, core, target: target2, done }) {
        if (!("stack" in target2)) return void 0;
        return drawForm(el, /* @__PURE__ */ jsx10(EditStack, { core, id: target2.stack, done }));
      }
    };
  }
});

// srcts/actions/inputs.tsx
var inputs_exports = {};
__export(inputs_exports, {
  editInputs: () => editInputs
});
import { useState as useState11 } from "react";
import { flushSync as flushSync6 } from "react-dom";
import { Button as Button7, ComboBox as ComboBox4, Form as Form4, GridList, GridListItem, Icon as Icon3, TextField as TextField4, useDragAndDrop } from "@blockr/ui";
import { jsx as jsx11, jsxs as jsxs9 } from "react/jsx-runtime";
function EditInputs({ core, block, done }) {
  const board = useBoard(core);
  if (own(board.blocks, block) === void 0) return null;
  const registry = core.blockRegistry();
  const parts = { core, done, board, registry, block, sources: sourcesOf(board, registry, block) };
  return isVariadicBlock(board, registry, block) ? /* @__PURE__ */ jsx11(VariadicInputs, { ...parts }) : /* @__PURE__ */ jsx11(FixedInputs, { ...parts });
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
  variadic: variadic2,
  prepare,
  children
}) {
  const edits = useEdits(core);
  const [busy, setBusy] = useState11(false);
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
  return /* @__PURE__ */ jsxs9(
    Form4,
    {
      "aria-label": "Change inputs",
      validationBehavior: "aria",
      className: "bc:font-sans bc:text-sm",
      onSubmit: (event) => {
        void submit(event);
      },
      children: [
        /* @__PURE__ */ jsx11("p", { className: classes.hint, children: variadic2 ? `The inputs of the block "${name2}", which it takes in this order.` : `The inputs of the block "${name2}".` }),
        children,
        /* @__PURE__ */ jsx11("div", { className: "bc:flex bc:gap-2", children: /* @__PURE__ */ jsx11(Button7, { type: "submit", variant: "primary", isDisabled: busy, children: "Apply" }) }),
        /* @__PURE__ */ jsx11(Refusal, { refusal: edits.refusal })
      ]
    }
  );
}
function FixedInputs(parts) {
  const { core, board, registry, block, sources } = parts;
  const [given, setGiven] = useState11({});
  const inputs = classInputs(board, registry, block);
  return /* @__PURE__ */ jsx11(InputsForm, { ...parts, variadic: false, prepare: () => fixedBatch(core, board, registry, block, given), children: /* @__PURE__ */ jsx11("div", { className: "bc:grid bc:gap-2", children: inputs.map((input2) => /* @__PURE__ */ jsx11(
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
  const changes2 = [];
  const adds = [];
  const minted = /* @__PURE__ */ new Set();
  for (const input2 of classInputs(board, registry, block)) {
    const source = shownSource(board, registry, block, input2, given);
    const id2 = linkFeeding(board, registry, block, input2);
    const from = id2 === void 0 ? void 0 : own(board.links, id2)?.from;
    if (id2 === void 0) {
      if (source !== null) adds.push({ id: core.id(CORE2, "add_link"), args: { id: mint(core, minted), from: source, to: block, input: input2 } });
    } else if (source === null) {
      removes.push({ id: core.id(CORE2, "remove_link"), args: { id: id2 } });
    } else if (source !== from) {
      changes2.push({ id: core.id(CORE2, "change_link"), args: { id: id2, from: source } });
    }
  }
  return [...removes, ...changes2, ...adds];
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
  return /* @__PURE__ */ jsxs9("div", { className: "bc:flex bc:items-end bc:gap-2", children: [
    /* @__PURE__ */ jsx11(
      ComboBox4,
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
    /* @__PURE__ */ jsx11("div", { className: "bc:flex bc:w-7 bc:shrink-0 bc:justify-center bc:pb-1", children: source === null ? null : /* @__PURE__ */ jsx11(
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
function VariadicInputs(parts) {
  const { core, board, block, sources } = parts;
  const [changes2, setChanges] = useState11(UNCHANGED);
  const [checked4, setChecked] = useState11(/* @__PURE__ */ new Set());
  const shown2 = shownInputs(board, block, changes2);
  const { dragAndDropHooks } = useDragAndDrop({
    getItems: (keys) => [...keys].map((key) => ({ "text/plain": String(key) })),
    onReorder(event) {
      const [moved] = [...event.keys];
      if (moved === void 0) return;
      const keys = shown2.map(({ key }) => key);
      const order = reordered(keys, String(moved), String(event.target.key), event.target.dropPosition);
      if (order !== null) {
        setChanges((now) => ({ ...now, order }));
      }
    }
  });
  const rows = shown2.map((input2, i) => ({
    id: input2.key,
    input: input2,
    place: i + 1,
    error: checked4.has(input2.key) ? nameError(board, shown2, input2.key) : void 0
  }));
  function prepare() {
    flushSync6(() => {
      setChecked(new Set(shown2.map(({ key }) => key)));
    });
    return shown2.some(({ key }) => nameError(board, shown2, key) !== void 0) ? void 0 : variadicBatch(core, board, block, shown2);
  }
  return /* @__PURE__ */ jsxs9(InputsForm, { ...parts, variadic: true, prepare, children: [
    /* @__PURE__ */ jsx11(
      GridList,
      {
        "aria-label": `Inputs of ${blockName(board, block)}`,
        items: rows,
        dragAndDropHooks,
        keyboardNavigationBehavior: "tab",
        renderEmptyState: () => "No link feeds the block yet.",
        className: "bc:gap-1.5",
        children: (row) => /* @__PURE__ */ jsx11(GridListItem, { id: row.id, textValue: inputText(board, row.input, row.place), className: ROW, children: /* @__PURE__ */ jsx11(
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
    /* @__PURE__ */ jsx11(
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
function shownInputs(board, block, changes2) {
  const removed = new Set(changes2.removed);
  const held4 = (from) => from !== void 0 && Object.hasOwn(board.blocks, from);
  const links = createGraph(board).linksInto(block).flatMap((id2) => {
    const link = own(board.links, id2);
    if (link === void 0 || removed.has(id2)) return [];
    const change = own(changes2.links, id2);
    const from = change?.from;
    return [{ key: id2, from: held4(from) ? from : link.from, input: change?.input ?? link.input }];
  });
  const inputs = [...links, ...changes2.added.filter(({ from }) => held4(from))];
  const { order } = changes2;
  if (order === void 0) return inputs;
  const place = ({ key }) => {
    const at = order.indexOf(key);
    return at === -1 ? order.length : at;
  };
  return inputs.sort((a, b) => place(a) - place(b));
}
function withChange(changes2, key, change) {
  if (changes2.added.some((input2) => input2.key === key)) {
    return { ...changes2, added: changes2.added.map((input2) => input2.key === key ? { ...input2, ...change } : input2) };
  }
  return { ...changes2, links: { ...changes2.links, [key]: { ...own(changes2.links, key), ...change } } };
}
function withRemoved(changes2, key) {
  if (changes2.added.some((input2) => input2.key === key)) {
    return { ...changes2, added: changes2.added.filter((input2) => input2.key !== key) };
  }
  return { ...changes2, removed: [...changes2.removed, key] };
}
function reordered(keys, moved, target2, position) {
  const others = keys.filter((key) => key !== moved);
  const at = others.indexOf(target2);
  if (moved === target2 || position === "on" || at === -1) return null;
  const index = position === "before" ? at : at + 1;
  const next = [...others.slice(0, index), moved, ...others.slice(index)];
  return next.every((key, i) => key === keys[i]) ? null : next;
}
function nameError(board, shown2, key) {
  const input2 = shown2.find((other) => other.key === key);
  if (input2 === void 0 || input2.input.trim() === own(board.links, key)?.input) return void 0;
  const taken = shown2.flatMap((other) => other.key === key ? [] : [other.input.trim()]);
  return inputNameError(input2.input, taken);
}
function variadicBatch(core, board, block, shown2) {
  const into = createGraph(board).linksInto(block);
  const minted = /* @__PURE__ */ new Set();
  const order = [];
  const changes2 = [];
  const adds = [];
  for (const { key, from, input: input2 } of shown2) {
    const name2 = input2.trim();
    const link = own(board.links, key);
    if (link === void 0) {
      const id2 = mint(core, minted);
      order.push(id2);
      adds.push({ id: core.id(CORE2, "add_link"), args: { id: id2, from, to: block, ...name2 === "" ? {} : { input: name2 } } });
      continue;
    }
    order.push(key);
    const args = { ...from === link.from ? {} : { from }, ...name2 === link.input ? {} : { input: name2 } };
    if (Object.keys(args).length > 0) changes2.push({ id: core.id(CORE2, "change_link"), args: { id: key, ...args } });
  }
  const kept = into.filter((id2) => order.includes(id2));
  return [
    ...into.filter((id2) => !order.includes(id2)).map((id2) => ({ id: core.id(CORE2, "remove_link"), args: { id: id2 } })),
    ...changes2,
    ...adds,
    ...moves(core, [...kept, ...minted], order)
  ];
}
function moves(core, from, to) {
  if (from.length === to.length && from.every((id2, i) => id2 === to[i])) return [];
  return to.map((id2) => ({ id: core.id(CORE2, "change_link"), args: { id: id2, before: null } }));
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
  return /* @__PURE__ */ jsxs9("div", { className: "bc:flex bc:min-w-0 bc:flex-1 bc:items-center bc:gap-2", onPointerDownCapture: holdStill, children: [
    /* @__PURE__ */ jsx11(
      ComboBox4,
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
    /* @__PURE__ */ jsx11(
      TextField4,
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
    /* @__PURE__ */ jsx11(RemoveButton, { label: `Remove ${what}`, onPress: onRemove })
  ] });
}
function holdStill(event) {
  const item2 = event.currentTarget.closest('[role="row"][draggable="true"]');
  if (item2 === null) return;
  item2.setAttribute("draggable", "false");
  const doc = item2.ownerDocument;
  const release = () => {
    item2.setAttribute("draggable", "true");
    doc.removeEventListener("pointerup", release, true);
    doc.removeEventListener("pointercancel", release, true);
  };
  doc.addEventListener("pointerup", release, true);
  doc.addEventListener("pointercancel", release, true);
}
function AddInput({ sources, onAdd }) {
  const search = useSearch(sources, blockTexts, "No block can feed the block.");
  return /* @__PURE__ */ jsx11(
    ComboBox4,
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
  return /* @__PURE__ */ jsx11(Button7, { variant: "quiet", "aria-label": label, onPress, className: "bc:size-7 bc:shrink-0 bc:justify-center bc:p-0", children: /* @__PURE__ */ jsx11("span", { title: label, className: "bc:flex bc:size-full bc:items-center bc:justify-center", children: /* @__PURE__ */ jsx11(Icon3, { icon: X, size: 10 }) }) });
}
var editInputs, UNCHANGED, ROW;
var init_inputs = __esm({
  "srcts/actions/inputs.tsx"() {
    init_commands2();
    init_graph2();
    init_icons();
    init_picker2();
    init_react();
    init_ui2();
    init_internal();
    editInputs = {
      render({ el, core, target: target2, done }) {
        if (!("block" in target2)) return void 0;
        return drawForm(el, /* @__PURE__ */ jsx11(EditInputs, { core, block: target2.block, done }));
      }
    };
    UNCHANGED = { links: {}, removed: [], added: [], next: 1 };
    ROW = "bc:rounded-md bc:border bc:border-border bc:bg-muted bc:py-1 bc:data-dragging:opacity-60";
  }
});

// srcts/options/ui.tsx
var ui_exports = {};
__export(ui_exports, {
  numberUi: () => numberUi,
  toggleButtonGroupUi: () => toggleButtonGroupUi
});
import { NumberField, ToggleButton, ToggleButtonGroup } from "@blockr/ui";
import { jsx as jsx28 } from "react/jsx-runtime";
function numberUi(label, min) {
  function NumberUi({ host }) {
    return /* @__PURE__ */ jsx28(NumberField, { bound: useValue(host), label, minValue: min, step: 1 });
  }
  return reactModule(NumberUi);
}
function toggleButtonGroupUi(label, items) {
  function ToggleButtonGroupUi({ host }) {
    return /* @__PURE__ */ jsx28(ToggleButtonGroup, { bound: useValue(host), label, disallowEmptySelection: true, children: items.map((item2) => /* @__PURE__ */ jsx28(ToggleButton, { id: item2.id, children: item2.name }, item2.id)) });
  }
  return reactModule(ToggleButtonGroupUi);
}
var init_ui3 = __esm({
  "srcts/options/ui.tsx"() {
    init_react();
  }
});

// srcts/stubs/index.ts
import "@blockr/ui/stubs";

// srcts/testing/dom.ts
if (typeof navigator !== "undefined" && navigator.userAgent.includes("HappyDOM")) {
  globalThis.IntersectionObserver = class InView {
    root = null;
    rootMargin = "0px";
    scrollMargin = "0px";
    thresholds = [0];
    #callback;
    #observed = /* @__PURE__ */ new Set();
    constructor(callback) {
      this.#callback = callback;
    }
    observe(target2) {
      this.#observed.add(target2);
      queueMicrotask(() => {
        if (!this.#observed.has(target2)) return;
        const rect = target2.getBoundingClientRect();
        const entry = {
          target: target2,
          isIntersecting: true,
          intersectionRatio: 1,
          boundingClientRect: rect,
          intersectionRect: rect,
          rootBounds: null,
          time: performance.now()
        };
        this.#callback([entry], this);
      });
    }
    unobserve(target2) {
      this.#observed.delete(target2);
    }
    disconnect() {
      this.#observed.clear();
    }
    takeRecords() {
      return [];
    }
  };
}

// srcts/stubs/block.ts
init_internal();

// srcts/stubs/util.ts
init_log2();
init_internal();
import { act } from "react";
var READY = Object.freeze({
  status: "ready",
  revision: 1,
  evaluated: 1,
  running: false,
  conditions: Object.freeze([]),
  stdout: "",
  stderr: "",
  summary: null,
  reason: null,
  keptWaiting: null,
  unsent: null
});
function stubBlockContext(given = {}) {
  const values = given.options ?? {};
  return Object.freeze({
    name: given.name ?? "Block",
    status: given.status ?? READY,
    inputs: given.inputs ?? [],
    option: (id2) => optionValue(values, id2, "context")
  });
}
function optionValue(values, id2, where) {
  const value2 = isIdRecord(id2) ? nestedValue(values, id2) : void 0;
  if (value2 === void 0) {
    const named5 = isIdRecord(id2) ? idText(id2) : JSON.stringify(id2);
    throw new Error(`The stub's ${where} holds no board option "${named5}", whose value a test gives in its \`options\`.`);
  }
  return value2;
}
function holdsValues(values, recorded) {
  return Object.entries(recorded).every(
    ([pkg, byId]) => Object.entries(byId).every(([id2, value2]) => jsonEqual(own(own(values, pkg) ?? {}, id2), value2))
  );
}
function withCore(host, core) {
  if (core !== void 0) return Object.assign(host, { core });
  return Object.defineProperty(host, "core", {
    get() {
      throw new Error("The stub's host holds no CoreApi, which a test gives in its `core`, such as the `core` of stubCore().");
    }
  });
}
function announcer(events) {
  const listeners = new Map(events.map((event) => [event, /* @__PURE__ */ new Set()]));
  return {
    listen: (event, fn) => {
      const heard = listeners.get(event);
      if (heard === void 0) {
        throw new Error(`The host announces ${events.map((name2) => `"${name2}"`).join(" and ")}, not ${JSON.stringify(event)}.`);
      }
      const wrapped = () => {
        fn();
      };
      heard.add(wrapped);
      return () => {
        heard.delete(wrapped);
      };
    },
    announce: (event) => {
      for (const fn of [...listeners.get(event) ?? []]) fn();
    }
  };
}
function raisedHolder() {
  const notified = [];
  return {
    notified,
    notify(notification) {
      const given = checkRaised(notification);
      notified.push(given);
      let withdrawn = false;
      return () => {
        if (withdrawn) return;
        withdrawn = true;
        notified.splice(notified.indexOf(given), 1);
      };
    }
  };
}
function lineHolder(pkg = null) {
  const logged = [];
  return {
    logged,
    log: writingLog(pkg, (line) => {
      logged.push(line);
    })
  };
}
function reactActs() {
  return globalThis.IS_REACT_ACT_ENVIRONMENT === true;
}
async function acting(fn) {
  return reactActs() ? await act(async () => await fn()) : await fn();
}
function actingNow(fn) {
  if (reactActs()) {
    act(fn);
  } else {
    fn();
  }
}

// srcts/stubs/block.ts
function stubBlockHost(fixture, options = {}) {
  let state2 = options.state ?? fixture.states[0] ?? {};
  let contextGiven = options.context ?? {};
  let context4 = stubBlockContext(contextGiven);
  const submitted = [];
  const requested2 = [];
  const evaluated = [];
  const on = announcer(["state", "context"]);
  const { notified, notify } = raisedHolder();
  const cls = interned(options.class?.package ?? null, options.class?.id ?? "stub");
  const { logged, log: log2 } = lineHolder(cls.package);
  const host = {
    block: options.block ?? "block",
    class: cls,
    id: interned,
    state: () => state2,
    context: () => context4,
    on: on.listen,
    submitted,
    requested: requested2,
    evaluated,
    notified,
    notify,
    logged,
    log: log2,
    submit(change) {
      if (!isObject(change)) {
        return Promise.reject(new TypeError("A submit takes the state args it changes, as an object."));
      }
      const unset = Object.entries(change).flatMap(([arg, value2]) => value2 === void 0 ? [arg] : []);
      const next = without({ ...state2, ...defined(change) }, unset);
      submitted.push(next);
      if (!fixture.states.some((listed2) => jsonEqual(listed2, next))) {
        return Promise.reject(
          new Error(`The module submitted the state ${JSON.stringify(next)}, which the fixture does not list.`)
        );
      }
      state2 = next;
      on.announce("state");
      return Promise.resolve();
    },
    request(name2, args = {}, opts = {}) {
      const given = defined(args);
      requested2.push({ name: name2, args: given, ...opts.file === void 0 ? {} : { file: opts.file } });
      if (opts.signal?.aborted === true) return Promise.reject(asError(opts.signal.reason));
      const found = fixture.requests.find(
        (call2) => call2.name === name2 && Object.keys(given).every((arg) => Object.hasOwn(call2.args, arg)) && // The host fills in a state arg from the block's state
        // where the module passes none.
        Object.entries(call2.args).every(
          ([arg, value2]) => jsonEqual(Object.hasOwn(given, arg) ? given[arg] : own(state2, arg), value2)
        ) && (call2.file === void 0 ? opts.file === void 0 : opts.file !== void 0 && sameFile(call2.file, opts.file)) && holdsValues(contextGiven.options ?? {}, call2.options)
      );
      if (found === void 0) {
        return Promise.reject(
          new Error(
            `The fixture records no answer of the request "${name2}" with the args ${JSON.stringify(given)}, on the state ${JSON.stringify(state2)} and the board options ${JSON.stringify(contextGiven.options ?? {})}.`
          )
        );
      }
      return Promise.resolve(found.answer);
    },
    async evaluate(params) {
      if (!isObject(params)) {
        throw new TypeError("A host's evaluate() takes the parameters that the block's block_eval() method reads, as an object.");
      }
      evaluated.push(params);
      return options.evaluate === void 0 ? context4.status : await options.evaluate(params);
    },
    module(id2) {
      const offered = nestedValue(options.modules ?? {}, interned(id2.package, id2.id));
      return offered === void 0 ? Promise.reject(new Error(`${id2.package} offers no module "${id2.id}".`)) : Promise.resolve(offered);
    },
    setState(next) {
      state2 = next;
      on.announce("state");
    },
    setContext(changes2) {
      contextGiven = { ...contextGiven, ...changes2 };
      context4 = stubBlockContext(contextGiven);
      on.announce("context");
    }
  };
  return withCore(host, options.core);
}
function sameFile(recorded, file) {
  return isObject(recorded) && recorded.name === file.name && recorded.type === file.type && recorded.size === file.size;
}
function defined(x) {
  return Object.fromEntries(Object.entries(x).filter(([, value2]) => value2 !== void 0));
}

// srcts/stubs/option.ts
init_internal();
function stubOptionHost(options) {
  let value2 = options.value;
  const submitted = [];
  const requested2 = [];
  const on = announcer(["value"]);
  const { notified, notify } = raisedHolder();
  const { logged, log: log2 } = lineHolder();
  const host = {
    option: options.option,
    value: () => value2,
    on: on.listen,
    submitted,
    requested: requested2,
    notified,
    notify,
    logged,
    log: log2,
    submit(next) {
      submitted.push(next);
      value2 = next;
      on.announce("value");
      return Promise.resolve();
    },
    request(name2, args = {}, opts = {}) {
      requested2.push({ name: name2, args });
      if (opts.signal?.aborted === true) return Promise.reject(asError(opts.signal.reason));
      return answer(options.requests ?? [], name2, args, `the board option "${idText(options.option)}"`);
    },
    setValue(next) {
      value2 = next;
      on.announce("value");
    }
  };
  return withCore(host, options.core);
}
function answer(answers, name2, args, of) {
  if (!isObject(args)) {
    return Promise.reject(new TypeError(`The args of the request "${name2}" are an object.`));
  }
  const found = answers.find((call2) => call2.name === name2 && jsonEqual(call2.args ?? {}, args));
  return found === void 0 ? Promise.reject(new Error(`No answer is given for the request "${name2}" of ${of} with the args ${JSON.stringify(args)}.`)) : Promise.resolve(found.answer);
}

// srcts/stubs/output.ts
init_internal();
function stubOutputHost(options = {}) {
  const first = options.fixtures?.outputs[0];
  let output = options.output ?? first?.output ?? null;
  let body = options.body ?? null;
  let params = options.params ?? (options.output === void 0 ? first?.params ?? {} : {});
  const values = options.options ?? (options.output === void 0 ? first?.options ?? {} : {});
  let loading = false;
  let error = null;
  const emitted = [];
  const asked = [];
  const requested2 = [];
  const on = announcer(["output"]);
  const { notified, notify } = raisedHolder();
  const { logged, log: log2 } = lineHolder();
  const host = {
    block: options.block ?? "block",
    output: () => output,
    body: () => body,
    params: () => params,
    option: (id2) => optionValue(values, id2, "output host"),
    id: interned,
    loading: () => loading,
    error: () => error,
    on: on.listen,
    emitted,
    asked,
    requested: requested2,
    notified,
    notify,
    logged,
    log: log2,
    setParams(next) {
      asked.push(next);
      const found = options.fixtures?.outputs.find(
        (fixture) => jsonEqual(fixture.params, next) && holdsValues(values, fixture.options)
      );
      if (found === void 0) {
        error = {
          severity: "error",
          class: ["blockr_error", "error", "condition"],
          message: `The fixtures hold no output asked with the parameters ${JSON.stringify(next)}.`
        };
      } else {
        output = found.output;
        params = next;
        error = null;
      }
      on.announce("output");
    },
    request(name2, args = {}, opts = {}) {
      const scope = opts.scope ?? "class";
      requested2.push({ name: name2, args, scope });
      if (opts.signal?.aborted === true) return Promise.reject(asError(opts.signal.reason));
      const answers = (options.requests ?? []).filter((call2) => (call2.scope ?? "class") === scope);
      return answer(answers, name2, args, scope === "class" ? "the output class" : "the renderer");
    },
    emit(name2, payload) {
      emitted.push({ name: name2, payload });
    },
    setOutput(next, nextBody = null, nextParams) {
      output = next;
      body = nextBody;
      if (nextParams !== void 0) params = nextParams;
      loading = false;
      error = null;
      on.announce("output");
    },
    setLoading(next) {
      loading = next;
      on.announce("output");
    },
    setError(next) {
      error = next;
      on.announce("output");
    }
  };
  return withCore(host, options.core);
}

// srcts/scheduler/scheduler.ts
init_graph2();
init_protocol();
init_log2();
init_trace2();
init_internal();
import { ROOT_CONTEXT } from "@opentelemetry/api";
import { action, batch, computed, effect, signal, untracked } from "@preact/signals-core";

// srcts/scheduler/evaluations.ts
init_internal();

// srcts/scheduler/status.ts
init_internal();
var NO_CONDITIONS = Object.freeze([]);
function replyOutcome(reply, revision) {
  if (reply.status === "cancelled" || reply.status === "missing") return void 0;
  const evaluated = reply;
  return {
    status: reply.status,
    revision,
    summary: evaluated.summary ?? null,
    reason: evaluated.reason ?? null,
    conditions: evaluated.conditions ?? NO_CONDITIONS,
    stdout: evaluated.stdout ?? "",
    stderr: evaluated.stderr ?? ""
  };
}
function unsent(revision, error) {
  return { revision, message: `The evaluation could not be sent to R: ${error}` };
}
function unevaluated(revision, running3) {
  return {
    status: "unevaluated",
    revision,
    evaluated: null,
    running: running3,
    conditions: NO_CONDITIONS,
    stdout: "",
    stderr: "",
    summary: null,
    reason: null,
    keptWaiting: null,
    unsent: null
  };
}
function failedToSend(failure, revision, evaluated, running3) {
  return {
    status: failure.revision === revision ? "failed" : "stale",
    revision,
    evaluated,
    running: running3,
    conditions: NO_CONDITIONS,
    stdout: "",
    stderr: "",
    summary: null,
    reason: null,
    keptWaiting: null,
    unsent: failure.message
  };
}
var REPLIED = {
  ok: "ready",
  error: "failed",
  invalid: "invalid",
  waiting: "waiting"
};
function replied(outcome, revision, running3) {
  return {
    status: outcome.revision !== revision ? "stale" : REPLIED[outcome.status],
    revision,
    evaluated: outcome.revision,
    running: running3,
    conditions: outcome.conditions,
    stdout: outcome.stdout,
    stderr: outcome.stderr,
    summary: outcome.summary,
    reason: outcome.reason,
    keptWaiting: null,
    unsent: null
  };
}
function waiting(kept, revision, evaluated, running3) {
  return {
    status: "waiting",
    revision,
    evaluated,
    running: running3,
    conditions: NO_CONDITIONS,
    stdout: "",
    stderr: "",
    summary: null,
    reason: waitingFor(kept),
    keptWaiting: kept,
    unsent: null
  };
}
function waitingFor(what) {
  if ("upstream" in what) {
    const blocks = what.upstream.length === 1 ? "block" : "blocks";
    return `This block is waiting for ${blocks} ${quoted(what.upstream)}.`;
  }
  if (what.unlinked.includes("...")) {
    return "This block is waiting for a block to be linked to it.";
  }
  const inputs = what.unlinked.length === 1 ? "input" : "inputs";
  return `This block is waiting for its ${inputs} ${quoted(what.unlinked)} to be linked.`;
}
function sameStatus(a, b) {
  return a.status === b.status && a.revision === b.revision && a.evaluated === b.evaluated && a.running === b.running && a.stdout === b.stdout && a.stderr === b.stderr && a.summary === b.summary && a.reason === b.reason && jsonEqual(a.keptWaiting, b.keptWaiting) && a.unsent === b.unsent && a.conditions.length === b.conditions.length && a.conditions.every((condition, i) => condition === b.conditions[i]);
}
function blockStatuses(input2) {
  const statuses = /* @__PURE__ */ new Map();
  const changed = [];
  for (const id2 of input2.graph.order) {
    const revision = input2.revisions.get(id2);
    if (revision === void 0) continue;
    const outcome = input2.outcomes.get(id2);
    const failure = input2.unsent.get(id2);
    const running3 = input2.running.has(id2);
    const kept = keptWaiting(input2.inputs.get(id2), statuses);
    const now = kept !== null ? waiting(kept, revision, outcome?.revision ?? null, running3) : failure !== void 0 ? failedToSend(failure, revision, outcome?.revision ?? null, running3) : outcome === void 0 ? unevaluated(revision, running3) : replied(outcome, revision, running3);
    const before = input2.before.get(id2);
    if (before !== void 0 && sameStatus(before, now)) {
      statuses.set(id2, before);
    } else {
      statuses.set(id2, Object.freeze(now));
      changed.push(id2);
    }
  }
  for (const id2 of input2.before.keys()) {
    if (!statuses.has(id2)) changed.push(id2);
  }
  return { statuses, changed };
}
function keptWaiting(inputs, statuses) {
  const unlinked = inputs?.unlinked ?? [];
  if (unlinked.length > 0) return { unlinked };
  const reads = (inputs?.recipe ?? []).flatMap((read) => read.block ?? []);
  const blocked = [...new Set(reads)].filter((up) => {
    const status = statuses.get(up)?.status;
    return status === "failed" || status === "invalid" || status === "waiting";
  });
  return blocked.length > 0 ? { upstream: blocked } : null;
}
function waitingError(id2, kept) {
  const why = waitingFor(kept);
  return new Error(
    `${why.replace(/^This block/, `Block "${id2}"`)} Its evaluation with parameters is not sent.`
  );
}

// srcts/scheduler/evaluations.ts
function createOneTime(blocks, params, priority, statuses) {
  if (params === void 0) {
    const onBoard = new Set(blocks.filter((id2) => statuses.has(id2)));
    if (onBoard.size === 0) {
      return new Error(`The board holds none of the blocks ${quoted(blocks)} to evaluate.`);
    }
    return { blocks: onBoard, priority };
  }
  if (blocks.length === 0) return new Error("An evaluation with parameters names no block.");
  const absent = blocks.filter((id2) => !statuses.has(id2));
  if (absent.length > 0) {
    const named5 = absent.length === 1 ? "block" : "blocks";
    return new Error(`The board holds no ${named5} ${quoted(absent)} to evaluate.`);
  }
  const parts = /* @__PURE__ */ new Map();
  for (const id2 of blocks) {
    const kept = statuses.get(id2)?.keptWaiting ?? null;
    if (kept !== null) return waitingError(id2, kept);
    parts.set(id2, { recipe: void 0, sent: void 0, result: void 0 });
  }
  return { priority, params, parts };
}
function settle(oneTimes, statuses) {
  const settled2 = [];
  for (const [id2, oneTime] of oneTimes) {
    if ("params" in oneTime) continue;
    const blocks = [...oneTime.blocks];
    if (blocks.some((block) => !current(statuses.get(block)))) continue;
    const result = {};
    for (const block of blocks) {
      const status = statuses.get(block);
      if (status !== void 0) result[block] = status;
    }
    settled2.push([id2, { statuses: result }]);
  }
  return { oneTimes: without2(oneTimes, settled2.map(([id2]) => id2)), settled: settled2 };
}
function left(oneTimes, gone) {
  const kept = /* @__PURE__ */ new Map();
  const settled2 = [];
  for (const [id2, oneTime] of oneTimes) {
    if (!("params" in oneTime)) {
      const blocks = new Set([...oneTime.blocks].filter((block) => !gone.has(block)));
      if (blocks.size === 0) {
        settled2.push([id2, { error: new Error("Every block of the one-time evaluation left the board.") }]);
      } else {
        kept.set(id2, blocks.size === oneTime.blocks.size ? oneTime : { ...oneTime, blocks });
      }
      continue;
    }
    const early = [...oneTime.parts].find(
      ([block, part]) => gone.has(block) && part.sent === void 0 && part.result === void 0
    );
    if (early === void 0) {
      kept.set(id2, oneTime);
    } else {
      const error = new Error(
        `Block "${early[0]}" left the board before its evaluation with parameters was sent.`
      );
      settled2.push([id2, { error }]);
    }
  }
  return { oneTimes: kept, settled: settled2 };
}
function sent(oneTimes, id2, block, evaluation) {
  return withPart(oneTimes, id2, block, { recipe: evaluation.recipe, sent: evaluation.id });
}
function answered(oneTimes, id2, block, reply, outcome, revision) {
  const oneTime = oneTimes.get(id2);
  if (oneTime === void 0 || !("params" in oneTime)) return { oneTimes, settled: [] };
  const part = oneTime.parts.get(block);
  if (part === void 0) return { oneTimes, settled: [] };
  if (outcome !== void 0) {
    const result = Object.freeze(replied(outcome, revision, false));
    const parts = new Map(oneTime.parts).set(block, { ...part, result });
    const results = [...parts].flatMap(
      ([at, { result: status }]) => status === void 0 ? [] : [[at, status]]
    );
    if (results.length < parts.size) {
      return { oneTimes: new Map(oneTimes).set(id2, { ...oneTime, parts }), settled: [] };
    }
    return {
      oneTimes: without2(oneTimes, [id2]),
      settled: [[id2, { statuses: Object.fromEntries(results) }]]
    };
  }
  if (reply.status === "missing") {
    return { oneTimes: withPart(oneTimes, id2, block, { recipe: void 0, sent: void 0 }), settled: [] };
  }
  const error = new Error(
    `R dropped the evaluation of block "${block}" with parameters, as it does for a block that leaves the board.`
  );
  return { oneTimes: without2(oneTimes, [id2]), settled: [[id2, { error }]] };
}
function neededBy(oneTimes, graph) {
  const needs = [];
  for (const oneTime of oneTimes.values()) {
    if (!("params" in oneTime)) {
      needs.push({ blocks: oneTime.blocks, priority: oneTime.priority });
      continue;
    }
    for (const [block, part] of oneTime.parts) {
      if (part.result !== void 0) continue;
      const reads = part.recipe === void 0 ? graph.upstream(block) : part.recipe.inputs.flatMap((input2) => input2.block ?? []);
      needs.push({ blocks: reads, priority: oneTime.priority });
    }
  }
  return needs;
}
function pendingEvaluations(oneTimes) {
  const pending = [];
  for (const [id2, oneTime] of oneTimes) {
    if (!("params" in oneTime)) continue;
    for (const [block, part] of oneTime.parts) {
      if (part.sent === void 0 && part.result === void 0) {
        pending.push({ oneTime: id2, block, priority: oneTime.priority });
      }
    }
  }
  return pending;
}
function current(status) {
  return status?.status !== "stale" && status?.status !== "unevaluated";
}
function withPart(oneTimes, id2, block, change) {
  const oneTime = oneTimes.get(id2);
  if (oneTime === void 0 || !("params" in oneTime)) return oneTimes;
  const part = oneTime.parts.get(block);
  if (part === void 0) return oneTimes;
  const parts = new Map(oneTime.parts).set(block, { ...part, ...change });
  return new Map(oneTimes).set(id2, { ...oneTime, parts });
}
function without2(oneTimes, ids2) {
  if (ids2.length === 0) return oneTimes;
  const kept = new Map(oneTimes);
  for (const id2 of ids2) kept.delete(id2);
  return kept;
}

// srcts/scheduler/needs.ts
function neededBlocks(graph, needs) {
  const onBoard = new Set(graph.order);
  const found = /* @__PURE__ */ new Map();
  const raise = (id2, priority) => {
    if (!onBoard.has(id2)) return;
    const was = found.get(id2);
    if (was === void 0 || priority > was) found.set(id2, priority);
  };
  for (const need of needs) {
    for (const id2 of need.blocks) raise(id2, need.priority);
  }
  for (const id2 of [...graph.order].reverse()) {
    const priority = found.get(id2);
    if (priority === void 0) continue;
    for (const up of graph.upstream(id2)) raise(up, priority);
  }
  return found;
}

// srcts/scheduler/plan.ts
var GIVE_WAY = 5e3;
function evaluationPlan(input2) {
  const { graph, revisions, statuses, needs, now } = input2;
  const sent2 = [...input2.sent];
  const asked = [...input2.asked];
  const pending = [...input2.pending];
  const index = new Map(graph.order.map((id2, i) => [id2, i]));
  const deadlines = [];
  const cancel = [];
  const cancelled2 = /* @__PURE__ */ new Set();
  const planned = /* @__PURE__ */ new Set();
  const evaluationPriority = (evaluation) => evaluation.oneTime !== void 0 ? evaluation.oneTime.priority : needs.get(evaluation.block) ?? (evaluation.background ? -1 : void 0);
  const inFlight = (id2, at) => planned.has(id2) || sent2.some(
    (evaluation) => evaluation.block === id2 && evaluation.revision === at && !evaluation.cancelled && !cancelled2.has(evaluation.id)
  );
  const needsEvaluation = (id2) => {
    const status = statuses.get(id2)?.status;
    return status === "stale" || status === "unevaluated";
  };
  const available = (id2) => {
    const at = revisions.get(id2);
    return at !== void 0 && (statuses.get(id2)?.status === "ready" || inFlight(id2, at));
  };
  const waitedSince = (evaluation, priority) => {
    let since;
    for (const other of asked) {
      if (other.id > evaluation.id) since = Math.min(since ?? other.at, other.at);
    }
    for (const other of sent2) {
      if (other.id <= evaluation.id) continue;
      if ((evaluationPriority(other) ?? -Infinity) > priority) {
        since = Math.min(since ?? other.at, other.at);
      }
    }
    return since;
  };
  const paramsFor = (id2, at) => pending.some((item2) => item2.block === id2) || sent2.some(
    (evaluation) => evaluation.oneTime !== void 0 && evaluation.block === id2 && evaluation.revision === at
  );
  let oldest = Infinity;
  for (const item2 of [...sent2, ...asked]) oldest = Math.min(oldest, item2.id);
  const drop = (evaluation) => {
    cancel.push(evaluation.id);
    cancelled2.add(evaluation.id);
  };
  for (const evaluation of sent2) {
    if (evaluation.cancelled || evaluation.oneTime !== void 0) continue;
    const at = revisions.get(evaluation.block);
    if (at === void 0) continue;
    if (at !== evaluation.revision) {
      drop(evaluation);
      continue;
    }
    const priority = evaluationPriority(evaluation);
    if (priority === void 0) {
      if (evaluation.id !== oldest) drop(evaluation);
      continue;
    }
    if (!input2.interrupt || priority >= 0) continue;
    const since = waitedSince(evaluation, priority);
    if (since === void 0) continue;
    if (now - since >= GIVE_WAY) drop(evaluation);
    else deadlines.push(since + GIVE_WAY);
  }
  const queued = [];
  for (const [id2, priority] of needs) {
    const at = revisions.get(id2);
    if (at === void 0 || !needsEvaluation(id2)) continue;
    if (inFlight(id2, at) || paramsFor(id2, at)) continue;
    queued.push({ block: id2, priority });
  }
  for (const item2 of pending) {
    queued.push({ block: item2.block, priority: item2.priority, oneTime: item2.oneTime });
  }
  queued.sort(
    (a, b) => (a.priority === b.priority ? 0 : a.priority > b.priority ? -1 : 1) || (index.get(a.block) ?? 0) - (index.get(b.block) ?? 0)
  );
  let slots = input2.queue + 1 - sent2.length;
  const send = [];
  const reject = [];
  const rejected = /* @__PURE__ */ new Set();
  if (!input2.holding) {
    for (const item2 of queued) {
      if (item2.oneTime !== void 0) {
        if (rejected.has(item2.oneTime)) continue;
        const kept = statuses.get(item2.block)?.keptWaiting ?? null;
        if (kept !== null) {
          reject.push({ oneTime: item2.oneTime, error: waitingError(item2.block, kept) });
          rejected.add(item2.oneTime);
          continue;
        }
      }
      if (slots <= 0 || !graph.upstream(item2.block).every(available)) continue;
      send.push(
        item2.oneTime === void 0 ? { block: item2.block } : { block: item2.block, oneTime: item2.oneTime }
      );
      planned.add(item2.block);
      slots -= 1;
    }
  }
  const busy = asked.length > 0 || sent2.some((evaluation) => (evaluationPriority(evaluation) ?? 0) >= 0) || queued.some((item2) => item2.priority >= 0);
  let idleSince = input2.idleSince;
  if (busy || input2.holding || !Number.isFinite(input2.delay)) {
    idleSince = void 0;
  } else {
    idleSince ??= now;
    const due = idleSince + input2.delay * 1e3;
    if (now < due) {
      deadlines.push(due);
    } else if (slots > 0 && !sent2.some((evaluation) => evaluation.background)) {
      const block = inBackground();
      if (block !== void 0) send.push({ block, background: true });
    }
  }
  return {
    cancel,
    send,
    reject,
    idleSince,
    wakeAt: deadlines.length > 0 ? Math.min(...deadlines) : void 0
  };
  function inBackground() {
    for (const id2 of graph.order) {
      if (needs.has(id2) || !needsEvaluation(id2)) continue;
      const at = revisions.get(id2);
      if (at === void 0 || inFlight(id2, at)) continue;
      if (graph.upstream(id2).every((up) => statuses.get(up)?.status === "ready")) return id2;
    }
    return void 0;
  }
}

// srcts/scheduler/recipes.ts
init_internal();
function inputsByBlock(board, graph, registry, bound) {
  const inputs = /* @__PURE__ */ new Map();
  for (const [id2, block] of Object.entries(board.blocks)) {
    const declared = registry.get(block.registry_id)?.inputs ?? [];
    const links = graph.linksInto(id2).flatMap((link) => own(board.links, link) ?? []);
    inputs.set(
      id2,
      declared.includes("...") ? variadic(declared, links, bound) : fixed(declared, links, bound)
    );
  }
  return inputs;
}
function fixed(declared, links, bound) {
  const recipe = [];
  const unlinked = [];
  for (const name2 of declared) {
    const link = links.find((candidate) => candidate.input === name2);
    if (link !== void 0) recipe.push({ input: name2, block: link.from });
    else if (bound.has(name2)) recipe.push({ input: name2 });
    else unlinked.push(name2);
  }
  return { recipe, unlinked };
}
function variadic(declared, links, bound) {
  const recipe = links.map((link) => ({ input: link.input, block: link.from }));
  for (const name2 of bound) {
    if (!links.some((link) => link.input === name2)) recipe.push({ input: name2 });
  }
  const unlinked = recipe.length === 0 ? ["..."] : [];
  for (const name2 of declared) {
    if (name2 === "...") continue;
    if (!links.some((link) => link.input === name2) && !bound.has(name2)) unlinked.push(name2);
  }
  return { recipe, unlinked };
}
function sameInputs(a, b) {
  return a.length === b.length && a.every((input2, i) => input2.input === b[i]?.input && input2.block === b[i].block);
}

// srcts/scheduler/revisions.ts
init_internal();
function counter(last = 0) {
  return () => {
    if (last >= Number.MAX_SAFE_INTEGER) {
      throw new Error(
        "The page has used up its revisions, 2^53 - 1 of them, so the scheduler has stopped. Reload the page to start again."
      );
    }
    last += 1;
    return last;
  };
}
function opening(graph, next) {
  return new Map(graph.order.map((id2) => [id2, next()]));
}
function revise(revisions, before, after, removed, next) {
  const gone = [...revisions.keys()].filter(
    (id2) => !Object.hasOwn(after.board.blocks, id2) || removed.has(id2)
  );
  const left2 = new Set(gone);
  const moved = /* @__PURE__ */ new Set();
  for (const id2 of after.graph.order) {
    const was = left2.has(id2) ? void 0 : own(before.board.blocks, id2);
    const now = own(after.board.blocks, id2);
    if (was === void 0 || now === void 0) {
      moved.add(id2);
      continue;
    }
    const same2 = was.registry_id === now.registry_id && (was.state === now.state || jsonEqual(was.state, now.state)) && sameInputs(before.inputs.get(id2)?.recipe ?? [], after.inputs.get(id2)?.recipe ?? []);
    if (!same2) moved.add(id2);
  }
  const kept = new Map([...revisions].filter(([id2]) => !left2.has(id2)));
  return { revisions: bump(after.graph, kept, moved, next), gone };
}
function bump(graph, revisions, roots, next) {
  const hit = graph.withDownstream(roots);
  const result = /* @__PURE__ */ new Map();
  for (const id2 of graph.order) {
    const at = revisions.get(id2);
    result.set(id2, at === void 0 || hit.has(id2) ? next() : at);
  }
  return result;
}

// srcts/scheduler/scheduler.ts
var NO_BOARD = { blocks: {}, links: {} };
function createScheduler(options) {
  const { store, client } = options;
  const queue = setting(options.evaluationQueue, 2, "evaluation_queue", true);
  const delay = setting(options.backgroundEvaluationDelay, Infinity, "background_evaluation_delay");
  const gated = flag(options.gateVisibility, true, "gate_visibility");
  const board = signal(void 0);
  const registry = signal(/* @__PURE__ */ new Map());
  const bound = signal(new Set(options.bound ?? []));
  const revisions = signal(/* @__PURE__ */ new Map());
  const outcomes = signal(/* @__PURE__ */ new Map());
  const unsentEvaluations = signal(/* @__PURE__ */ new Map());
  const sent2 = signal(/* @__PURE__ */ new Map());
  const asked = signal(/* @__PURE__ */ new Map());
  const demands = signal(/* @__PURE__ */ new Map());
  const oneTimes = signal(/* @__PURE__ */ new Map());
  const holding = signal(true);
  const graph = computed(() => createGraph(board.value ?? NO_BOARD));
  const inputs = computed(
    () => inputsByBlock(board.value ?? NO_BOARD, graph.value, registry.value, bound.value)
  );
  let last = /* @__PURE__ */ new Map();
  const statuses = computed(() => {
    last = blockStatuses({
      graph: graph.value,
      revisions: revisions.value,
      outcomes: outcomes.value,
      unsent: unsentEvaluations.value,
      inputs: inputs.value,
      running: running(sent2.value),
      before: last
    }).statuses;
    return last;
  });
  const needs = computed(
    () => neededBlocks(graph.value, [
      ...[...demands.value.values()].map((demand) => ({
        blocks: demand.blocks.value,
        priority: demand.priority
      })),
      ...neededBy(oneTimes.value, graph.value)
    ])
  );
  const state2 = computed(() => [
    board.value,
    registry.value,
    bound.value,
    revisions.value,
    outcomes.value,
    unsentEvaluations.value,
    sent2.value,
    asked.value,
    demands.value,
    oneTimes.value,
    holding.value
  ]);
  const controllers = /* @__PURE__ */ new Map();
  const settles = /* @__PURE__ */ new Map();
  const subscribers = /* @__PURE__ */ new Set();
  const causes = /* @__PURE__ */ new Map();
  let ids2 = 0;
  const count3 = options.nextRevision ?? counter();
  let stopped;
  const ended = () => options.signal?.aborted === true;
  const endedError = () => new Error("Another board opened.");
  let idleSince;
  let planned;
  let passTimer;
  let wakeTimer;
  function revision() {
    try {
      return count3();
    } catch (error) {
      stopped = error;
      throw error;
    }
  }
  function setRevisions(next) {
    const before = revisions.peek();
    revisions.value = next;
    const cause = activeSpanContext();
    for (const [id2, at] of next) {
      if (before.get(id2) === at) continue;
      if (cause === void 0) causes.delete(id2);
      else causes.set(id2, cause);
    }
    for (const id2 of [...causes.keys()]) {
      if (!next.has(id2)) causes.delete(id2);
    }
  }
  const opened = action((next) => {
    registry.value = store.blockRegistry();
    board.value = next;
    setRevisions(opening(graph.value, revision));
  });
  const applied = action((delta, next) => {
    const before = { board: board.value ?? next, inputs: inputs.value };
    board.value = next;
    const revised = revise(
      revisions.value,
      before,
      { board: next, inputs: inputs.value, graph: graph.value },
      new Set(delta.blocks?.rm ?? []),
      revision
    );
    setRevisions(revised.revisions);
    if (revised.gone.length === 0) return;
    const gone = new Set(revised.gone);
    outcomes.value = new Map([...outcomes.value].filter(([id2]) => !gone.has(id2)));
    unsentEvaluations.value = new Map([...unsentEvaluations.value].filter(([id2]) => !gone.has(id2)));
    update(left(oneTimes.value, gone));
    client.forget(revised.gone);
  });
  const lacking = action((missing) => {
    const lost = /* @__PURE__ */ new Set();
    for (const { block, revision: at } of missing) {
      if (revisions.value.get(block) === at && statuses.value.get(block)?.status === "ready") {
        lost.add(block);
      }
    }
    if (lost.size > 0) setRevisions(bump(graph.value, revisions.value, lost, revision));
  });
  function update(next) {
    oneTimes.value = next.oneTimes;
    for (const [id2, result] of next.settled) {
      const settle2 = settles.get(id2);
      settles.delete(id2);
      settle2?.(result);
    }
  }
  const end = action((id2, result) => {
    if (!oneTimes.value.has(id2)) return;
    const rest = new Map(oneTimes.value);
    rest.delete(id2);
    update({ oneTimes: rest, settled: [[id2, result]] });
  });
  function blockRecipe(id2) {
    const block = board.value === void 0 ? void 0 : own(board.value.blocks, id2);
    const recipe = inputs.value.get(id2)?.recipe;
    if (block === void 0 || recipe === void 0) return void 0;
    return {
      registry_id: block.registry_id,
      state: { ...block.state },
      inputs: recipe.map(
        (input2) => input2.block === void 0 ? { input: input2.input } : { input: input2.input, block: input2.block, revision: revisions.value.get(input2.block) ?? 0 }
      )
    };
  }
  function send(item2) {
    const recipe = blockRecipe(item2.block);
    const at = revisions.value.get(item2.block);
    const block = board.value === void 0 ? void 0 : own(board.value.blocks, item2.block);
    if (recipe === void 0 || at === void 0 || block === void 0) return;
    let oneTime;
    if (item2.oneTime !== void 0) {
      const found = oneTimes.value.get(item2.oneTime);
      if (found === void 0 || !("params" in found)) return;
      oneTime = { id: item2.oneTime, priority: found.priority, params: found.params };
    }
    const id2 = ++ids2;
    sent2.value = new Map(sent2.value).set(id2, {
      id: id2,
      at: Date.now(),
      block: item2.block,
      revision: at,
      oneTime: oneTime === void 0 ? void 0 : { id: oneTime.id, priority: oneTime.priority },
      background: item2.background === true,
      cancelled: false
    });
    if (oneTime !== void 0) {
      oneTimes.value = sent(oneTimes.value, oneTime.id, item2.block, { id: id2, recipe });
    }
    const controller = new AbortController();
    controllers.set(id2, controller);
    const cause = causes.get(item2.block);
    client.request(
      {
        kind: "evaluate",
        block: item2.block,
        revision: at,
        locked: block.locked,
        recipe,
        ...oneTime === void 0 ? {} : { params: oneTime.params }
      },
      {
        signal: controller.signal,
        span: { parent: ROOT_CONTEXT, ...cause === void 0 ? {} : { links: [{ context: cause }] } }
      }
    ).then(
      ({ reply }) => {
        answered2(id2, reply);
      },
      (error) => {
        unanswered(id2, error);
      }
    );
  }
  function cancel(id2) {
    const evaluation = sent2.value.get(id2);
    if (evaluation === void 0) return;
    sent2.value = new Map(sent2.value).set(id2, { ...evaluation, cancelled: true });
    controllers.get(id2)?.abort();
  }
  function done(id2) {
    const evaluation = sent2.value.get(id2);
    if (evaluation === void 0) return void 0;
    const rest = new Map(sent2.value);
    rest.delete(id2);
    sent2.value = rest;
    controllers.delete(id2);
    return evaluation;
  }
  const answered2 = action((id2, reply) => {
    const evaluation = done(id2);
    if (evaluation === void 0 || ended()) return;
    if (reply.status === "missing") lacking(reply.missing);
    const outcome = replyOutcome(reply, evaluation.revision);
    if (outcome !== void 0 && evaluation.revision === revisions.value.get(evaluation.block) && statuses.value.get(evaluation.block)?.keptWaiting === null) {
      outcomes.value = new Map(outcomes.value).set(evaluation.block, outcome);
      if (unsentEvaluations.value.has(evaluation.block)) {
        const rest = new Map(unsentEvaluations.value);
        rest.delete(evaluation.block);
        unsentEvaluations.value = rest;
      }
    }
    if (evaluation.oneTime !== void 0) {
      update(
        answered(
          oneTimes.value,
          evaluation.oneTime.id,
          evaluation.block,
          reply,
          outcome,
          evaluation.revision
        )
      );
    }
  });
  const unanswered = action((id2, error) => {
    const evaluation = done(id2);
    if (evaluation === void 0 || ended()) return;
    if (evaluation.oneTime !== void 0) {
      end(evaluation.oneTime.id, { error });
    } else if (!(error instanceof SessionEndedError) && revisions.value.get(evaluation.block) === evaluation.revision) {
      unsentEvaluations.value = new Map(unsentEvaluations.value).set(
        evaluation.block,
        unsent(evaluation.revision, errorMessage(error))
      );
    }
  });
  function schedule() {
    passTimer ??= setTimeout(pass, 0);
  }
  function wake(at) {
    if (wakeTimer !== void 0) clearTimeout(wakeTimer);
    wakeTimer = void 0;
    if (at === void 0) return;
    wakeTimer = setTimeout(
      () => {
        wakeTimer = void 0;
        pass();
      },
      Math.max(0, at - Date.now())
    );
  }
  function pass() {
    passTimer = void 0;
    batch(() => {
      if (stopped === void 0 && board.value !== void 0) {
        const plan = evaluationPlan({
          graph: graph.value,
          revisions: revisions.value,
          statuses: statuses.value,
          needs: needs.value,
          sent: sent2.value.values(),
          asked: asked.value.values(),
          pending: pendingEvaluations(oneTimes.value),
          queue,
          interrupt: client.capabilities().has("interrupt"),
          holding: holding.value,
          now: Date.now(),
          idleSince,
          delay
        });
        idleSince = plan.idleSince;
        for (const id2 of plan.cancel) cancel(id2);
        for (const { oneTime, error } of plan.reject) end(oneTime, { error });
        for (const item2 of plan.send) send(item2);
        wake(plan.wakeAt);
      }
      planned = state2.value;
    });
  }
  function resendable(request) {
    if (request.kind === "output" || request.output !== void 0) return true;
    if (request.registry_id === void 0) return false;
    const entry = store.blockRegistry().get(request.registry_id);
    return entry === void 0 || own(entry.requests, request.name)?.action !== true;
  }
  function demanding(id2, owner, blocks, priority) {
    let demanded;
    if (typeof blocks === "function") {
      demanded = computed(() => {
        const of = board.value;
        if (of === void 0) return /* @__PURE__ */ new Set();
        return untracked(() => {
          try {
            return new Set(blocks(of));
          } catch (error) {
            log.error(
              new Error(
                `The demand of ${owner} threw, so it demands nothing until it returns: ${errorMessage(error)}`,
                { cause: error }
              )
            );
            return /* @__PURE__ */ new Set();
          }
        });
      });
    } else {
      demanded = signal(new Set(blocks));
    }
    demands.value = new Map(demands.value).set(id2, { owner, priority, blocks: demanded });
  }
  if (!gated) {
    demanding(++ids2, "blockr.core", (all) => Object.keys(all.blocks), 0);
  }
  if (store.hasBoard()) opened(store.board());
  let heard = /* @__PURE__ */ new Map();
  const dispose = effect(() => {
    const now = statuses.value;
    const settled2 = settle(oneTimes.value, now);
    if (settled2.settled.length > 0) {
      untracked(() => {
        update(settled2);
      });
    }
    const changed = changedSince(heard, now);
    heard = now;
    if (changed.length > 0) {
      untracked(() => {
        for (const fn of [...subscribers]) {
          try {
            fn(changed);
          } catch (error) {
            log.error(asError(error));
          }
        }
      });
    }
    if (state2.value !== planned) schedule();
  });
  const offStore = store.subscribe((change, next) => {
    if ("opened" in change || board.peek() === void 0) opened(next);
    else applied(change.delta, next);
  });
  function stop() {
    stopped = endedError();
    if (passTimer !== void 0) clearTimeout(passTimer);
    passTimer = void 0;
    wake(void 0);
    dispose();
    offStore();
    subscribers.clear();
    const error = endedError();
    update({ oneTimes: /* @__PURE__ */ new Map(), settled: [...oneTimes.peek().keys()].map((id2) => [id2, { error }]) });
  }
  if (ended()) stop();
  else options.signal?.addEventListener("abort", stop, { once: true });
  return {
    demand: action((owner, blocks, { priority } = {}) => {
      const id2 = ++ids2;
      demanding(id2, owner, blocks, checked(priority));
      return {
        set: action((next, { priority: given } = {}) => {
          const demand = demands.value.get(id2);
          if (demand === void 0) {
            throw new Error(`The demand of ${owner} was released, so it can no longer be set.`);
          }
          demanding(id2, owner, next, given === void 0 ? demand.priority : checked(given));
        }),
        release: action(() => {
          if (!demands.value.has(id2)) return;
          const rest = new Map(demands.value);
          rest.delete(id2);
          demands.value = rest;
        })
      };
    }),
    evaluate: action((blocks, params, { priority, signal: abort } = {}) => {
      if (ended()) return Promise.reject(endedError());
      const at = priority ?? 0;
      const invalid = priorityError(at);
      if (invalid !== void 0) return Promise.reject(invalid);
      if (abort?.aborted === true) return Promise.reject(asError(abort.reason));
      return new Promise((resolve, reject) => {
        const id2 = ++ids2;
        const onAbort2 = () => {
          end(id2, { error: abort?.reason });
        };
        abort?.addEventListener("abort", onAbort2, { once: true });
        settles.set(id2, (result) => {
          abort?.removeEventListener("abort", onAbort2);
          if ("error" in result) reject(asError(result.error));
          else resolve(result.statuses);
        });
        const oneTime = createOneTime([...new Set(blocks)], params, at, statuses.value);
        if (oneTime instanceof Error) {
          update({ oneTimes: oneTimes.value, settled: [[id2, { error: oneTime }]] });
        } else {
          oneTimes.value = new Map(oneTimes.value).set(id2, oneTime);
        }
      });
    }),
    invalidate: action((id2) => {
      if (!revisions.value.has(id2)) return;
      setRevisions(bump(graph.value, revisions.value, /* @__PURE__ */ new Set([id2]), revision));
    }),
    status: (id2) => statuses.peek().get(id2),
    subscribe(fn) {
      const wrapped = (changed) => {
        fn(changed);
      };
      subscribers.add(wrapped);
      return () => {
        subscribers.delete(wrapped);
      };
    },
    async request(request, requestOptions = {}) {
      const inCaller = keepContext();
      const block = request.kind === "output" ? own(board.peek()?.blocks ?? {}, request.block) : void 0;
      const span = {
        ...requestOptions.span,
        attributes: {
          ...block === void 0 ? {} : idAttributes("blockr.block.registry_id", block.registry_id),
          ...requestOptions.span?.attributes
        }
      };
      for (; ; ) {
        if (ended()) throw endedError();
        const id2 = ++ids2;
        asked.value = new Map(asked.peek()).set(id2, { id: id2, at: Date.now() });
        try {
          const result = await inCaller(() => client.request(request, { ...requestOptions, span }));
          if (result.reply.status === "missing") lacking(result.reply.missing);
          return result;
        } catch (error) {
          if (error instanceof SessionEndedError && resendable(request) && !ended()) continue;
          throw error;
        } finally {
          const rest = new Map(asked.peek());
          rest.delete(id2);
          asked.value = rest;
        }
      }
    },
    inputs: (id2) => inputs.peek().get(id2),
    start: action(() => {
      holding.value = false;
    }),
    session: action(() => {
      setRevisions(bump(graph.value, revisions.value, new Set(revisions.value.keys()), revision));
    })
  };
}
function running(sent2) {
  return new Set([...sent2.values()].map((evaluation) => evaluation.block));
}
function changedSince(before, now) {
  const changed = [];
  for (const [id2, status] of now) {
    if (before.get(id2) !== status) changed.push(id2);
  }
  for (const id2 of before.keys()) {
    if (!now.has(id2)) changed.push(id2);
  }
  return changed;
}
function setting(value2, fallback, name2, counts = false) {
  if (value2 === void 0) return fallback;
  const number = typeof value2 === "string" ? asNumber(value2) : value2;
  if (number === -1) return Infinity;
  if (typeof number === "number" && Number.isFinite(number) && number >= 0 && (!counts || Number.isInteger(number))) {
    return number;
  }
  throw new RangeError(
    `The blockr option ${name2} is ${shown(value2)}, where it takes ${counts ? "a whole number" : "a number"} of 0 or more, or -1.`
  );
}
function flag(value2, fallback, name2) {
  if (value2 === void 0) return fallback;
  const logical = typeof value2 === "string" ? asLogical(value2) : value2;
  if (typeof logical === "boolean") return logical;
  throw new TypeError(`The blockr option ${name2} is ${shown(value2)}, where it takes TRUE or FALSE.`);
}
function shown(value2) {
  return typeof value2 === "number" ? String(value2) : JSON.stringify(value2);
}
function checked(priority) {
  const at = priority ?? 0;
  const invalid = priorityError(at);
  if (invalid !== void 0) throw invalid;
  return at;
}
function priorityError(priority) {
  return typeof priority !== "number" || Number.isNaN(priority) ? new TypeError(`An evaluation priority is a number, not ${String(priority)}.`) : void 0;
}

// srcts/mount/block.ts
init_store2();
init_log2();
init_internal();

// srcts/mount/answers.ts
init_log2();
init_internal();
function createAnswers(scheduler, signal5) {
  const kept = /* @__PURE__ */ new Map();
  const flights = /* @__PURE__ */ new Map();
  signal5?.addEventListener(
    "abort",
    () => {
      kept.clear();
      const given = [...flights.values()];
      flights.clear();
      for (const flight of given) flight.controller.abort();
    },
    { once: true }
  );
  scheduler.subscribe(() => {
    sweep();
  });
  function current2(request) {
    return requestReads(request).every(
      (read) => read.block === void 0 || scheduler.status(read.block)?.revision === read.revision
    );
  }
  function sweep() {
    for (const [key, { request }] of kept) {
      if (!current2(request)) kept.delete(key);
    }
  }
  function start3(ask, key) {
    const controller = new AbortController();
    const progress = /* @__PURE__ */ new Set();
    const done = scheduler.request(ask.request, {
      ...ask.body === void 0 ? {} : { body: ask.body },
      signal: controller.signal,
      progress(note) {
        for (const caller of [...progress]) {
          try {
            caller.fn(note);
          } catch (error) {
            log.error(asError(error));
          }
        }
      }
    }).then((answer2) => {
      if (key !== void 0 && ask.share === "keep" && answer2.reply.status === "ok" && current2(ask.request)) {
        kept.set(key, { answer: answer2, request: ask.request });
      }
      return answer2;
    }).finally(() => {
      if (key !== void 0 && flights.get(key) === flight) flights.delete(key);
    });
    done.catch(() => void 0);
    const flight = { done, controller, progress, callers: 0 };
    if (key !== void 0) flights.set(key, flight);
    return flight;
  }
  function join(flight, key, signal6, progress) {
    flight.callers += 1;
    const listener = progress === void 0 ? void 0 : { fn: progress };
    if (listener !== void 0) flight.progress.add(listener);
    return new Promise((resolve, reject) => {
      let left2 = false;
      const leave2 = () => {
        left2 = true;
        flight.callers -= 1;
        if (listener !== void 0) flight.progress.delete(listener);
        signal6?.removeEventListener("abort", abort);
      };
      const abort = () => {
        leave2();
        reject(asError(signal6?.reason));
        if (flight.callers === 0) {
          if (key !== void 0 && flights.get(key) === flight) flights.delete(key);
          flight.controller.abort();
        }
      };
      signal6?.addEventListener("abort", abort, { once: true });
      flight.done.then(
        (answer2) => {
          if (left2) return;
          leave2();
          resolve(answer2);
        },
        (error) => {
          if (left2) return;
          leave2();
          reject(asError(error));
        }
      );
    });
  }
  return {
    ask(ask, { signal: signal6, progress } = {}) {
      if (signal6?.aborted === true) return Promise.reject(asError(signal6.reason));
      const key = ask.share === "once" ? void 0 : requestKey(ask.request);
      const answer2 = key === void 0 ? void 0 : kept.get(key)?.answer;
      if (answer2 !== void 0) return Promise.resolve(answer2);
      const flight = (key === void 0 ? void 0 : flights.get(key)) ?? start3(ask, key);
      return join(flight, key, signal6, progress);
    },
    size: () => kept.size
  };
}
function requestKey(request) {
  if (request.type === "block_class") {
    return JSON.stringify(
      sorted([
        request.type,
        request.registry_id,
        request.name,
        request.args,
        request.options ?? {},
        request.reads
      ])
    );
  }
  return JSON.stringify(
    sorted([
      request.type,
      request.type === "renderer" ? request.renderer : null,
      request.output,
      request.name,
      request.args,
      request.options,
      request.params
    ])
  );
}
function requestReads(request) {
  return request.type === "block_class" ? request.reads : [request.output];
}
function sorted(x) {
  if (Array.isArray(x)) return x.map(sorted);
  if (isObject(x)) {
    const object2 = x;
    return Object.fromEntries(
      Object.keys(object2).sort().map((name2) => [name2, sorted(object2[name2] ?? null)])
    );
  }
  return x;
}

// srcts/mount/load.ts
init_log2();
init_internal();
var API = 1;
var ModuleError = class extends Error {
  /** The module's URL, without the query that R adds. */
  module;
  /** The module's package, or null for a module that an app script serves. */
  package;
  constructor(module, pkg, what, options) {
    const name2 = module.replace(/[?#].*$/, "");
    super(`The module ${name2} ${pkg === null ? "from no package" : `of ${pkg}`} ${what}`, options);
    this.name = "ModuleError";
    this.module = name2;
    this.package = pkg;
  }
};
function createLoader(options = {}) {
  const importer = options.importer ?? importModule;
  const stylesheet = options.stylesheet ?? linkStylesheet;
  const modules = options.modules ?? (() => ({}));
  const changed = options.changed ?? (() => void 0);
  const imported = /* @__PURE__ */ new Map();
  const sheets = /* @__PURE__ */ new Map();
  function once2(cache, url, load2) {
    let loading = cache.get(url);
    if (loading === void 0) {
      loading = load2(url);
      cache.set(url, loading);
    }
    return loading;
  }
  async function load(source, pkg) {
    if (pkg !== null && !imported.has(source.module)) {
      const versions = changed(pkg);
      if (versions !== void 0) {
        throw new ModuleError(
          source.module,
          pkg,
          `is not loaded: R now runs ${pkg} ${versions.now}, where the page loaded ${versions.loaded}. Reload the page to load it.`
        );
      }
    }
    const sheet = source.css === void 0 ? Promise.resolve() : once2(sheets, source.css, stylesheet).catch((error) => {
      log.error(new ModuleError(source.module, pkg, `has a stylesheet that failed to load: ${errorMessage(error)}`, { cause: error }));
    });
    const exports = once2(imported, source.module, importer);
    await sheet;
    try {
      return await exports;
    } catch (error) {
      throw new ModuleError(source.module, pkg, `failed to load: ${errorMessage(error)}`, { cause: error });
    }
  }
  return {
    load,
    module(id2) {
      const source = nestedValue(modules(), id2);
      if (source === void 0) {
        return Promise.reject(new Error(`${id2.package} offers no module "${id2.id}".`));
      }
      return load(source, id2.package);
    }
  };
}
function importModule(url) {
  return import(
    /* @vite-ignore */
    new URL(url, document.baseURI).href
  );
}
function linkStylesheet(url) {
  return new Promise((resolve, reject) => {
    const link = document.createElement("link");
    link.rel = "stylesheet";
    link.href = url;
    link.addEventListener("load", () => {
      resolve();
    }, { once: true });
    link.addEventListener("error", () => {
      reject(new Error(`${url} could not be loaded.`));
    }, { once: true });
    document.head.append(link);
  });
}

// srcts/mount/measure.ts
var FALLBACK = { bg: "#ffffff", fg: "#000000", accent: "#2563eb" };
var ACCENT = "--bk-color-primary";
function domMeasure() {
  return {
    info(el) {
      const rect = el.getBoundingClientRect();
      const width = Math.round(rect.width);
      const height = Math.round(rect.height);
      if (width <= 0 || height <= 0) return null;
      const style = getComputedStyle(el);
      return {
        width,
        height,
        pixel_ratio: window.devicePixelRatio > 0 ? window.devicePixelRatio : 1,
        bg: visibleBackground(el) ?? FALLBACK.bg,
        fg: asHex(style.color) ?? FALLBACK.fg,
        accent: asHex(style.getPropertyValue(ACCENT).trim()) ?? FALLBACK.accent,
        font: style.fontFamily
      };
    },
    watch(el, fn) {
      const stops = [];
      if (typeof ResizeObserver === "function") {
        const resized = new ResizeObserver(() => {
          fn();
        });
        resized.observe(el);
        stops.push(() => {
          resized.disconnect();
        });
      }
      const themed = new MutationObserver(() => {
        fn();
      });
      themed.observe(document.documentElement, {
        attributes: true,
        attributeFilter: ["data-bk-mode", "class", "style"]
      });
      stops.push(() => {
        themed.disconnect();
      });
      stops.push(watchRatio(fn));
      return () => {
        for (const stop of stops) stop();
      };
    }
  };
}
function watchRatio(fn) {
  if (typeof matchMedia !== "function") return () => void 0;
  let query;
  const changed = () => {
    listen();
    fn();
  };
  function listen() {
    query?.removeEventListener("change", changed);
    query = matchMedia(`(resolution: ${String(window.devicePixelRatio)}dppx)`);
    query.addEventListener("change", changed);
  }
  listen();
  return () => {
    query?.removeEventListener("change", changed);
  };
}
var WHITE = [255, 255, 255, 1];
function visibleBackground(el) {
  const layers = [];
  for (let at = el; at !== null; at = at.parentElement) {
    const value2 = getComputedStyle(at).backgroundColor;
    if (value2 === "") continue;
    const colour = asRgba(value2);
    if (colour === null) return null;
    if (colour[3] >= 1) return hex2(layers.reduceRight(over, colour));
    if (colour[3] > 0) layers.push(colour);
  }
  return hex2(layers.reduceRight(over, behindPage()));
}
function behindPage() {
  const probe = document.createElement("div");
  probe.style.cssText = "display: none; background-color: Canvas";
  document.documentElement.append(probe);
  const colour = asRgba(getComputedStyle(probe).backgroundColor);
  probe.remove();
  return colour !== null && colour[3] >= 1 ? colour : WHITE;
}
function over(behind, [r, g, b, alpha]) {
  const mix = (front, back) => front * alpha + back * (1 - alpha);
  return [mix(r, behind[0]), mix(g, behind[1]), mix(b, behind[2]), 1];
}
function asHex(colour) {
  const rgba = asRgba(colour);
  return rgba === null ? null : hex2(rgba);
}
var RGB = /^rgba?\(\s*(\d+(?:\.\d+)?)[\s,]+(\d+(?:\.\d+)?)[\s,]+(\d+(?:\.\d+)?)(?:\s*[,/]\s*(\d+(?:\.\d+)?)(%?))?\s*\)$/;
function asRgba(colour) {
  const text = colour.trim();
  if (text === "") return null;
  if (text === "transparent") return [0, 0, 0, 0];
  const long = /^#[0-9a-f]{3}$/i.test(text) ? text.replace(/[0-9a-f]/gi, "$&$&") : text;
  if (/^#[0-9a-f]{6}$/i.test(long)) {
    const [r = 0, g = 0, b = 0] = [1, 3, 5].map((at) => parseInt(long.slice(at, at + 2), 16));
    return [r, g, b, 1];
  }
  const rgb = RGB.exec(text);
  if (rgb !== null) {
    const [, r = "0", g = "0", b = "0", alpha = "1", percent] = rgb;
    return [Number(r), Number(g), Number(b), Math.min(1, Number(alpha) / (percent === "%" ? 100 : 1))];
  }
  return drawn(text);
}
function hex2([r, g, b]) {
  return `#${[r, g, b].map((c) => Math.round(Math.min(255, Math.max(0, c))).toString(16).padStart(2, "0")).join("")}`;
}
function drawn(colour) {
  try {
    const context4 = document.createElement("canvas").getContext("2d", { willReadFrequently: true });
    if (context4 === null) return null;
    context4.fillStyle = "#000000";
    context4.fillStyle = colour;
    context4.fillRect(0, 0, 1, 1);
    const [r = 0, g = 0, b = 0, alpha = 0] = context4.getImageData(0, 0, 1, 1).data;
    return [r, g, b, alpha / 255];
  } catch {
    return null;
  }
}

// srcts/mount/option.ts
init_log2();
init_internal();

// srcts/mount/requests.ts
init_trace2();
init_internal();
var ATTEMPTS = 3;
var RequestError = class extends Error {
  /** The status of R's reply, or null where the request did not go to R. */
  status;
  /** The conditions of R's reply, none where the request did not go to R. */
  conditions;
  /**
   * Each block that the request reads and that is not ready, with its status,
   * whatever the type of the request.
   * The request of an output reads the block of the output, which is not
   * ready where no result of it is in sight.
   */
  notReady;
  /**
   * Each input that the request reads and that no link feeds.
   * Only a block class's request reads inputs, so only it fills `unlinked`.
   */
  unlinked;
  constructor(message, fields = {}) {
    const conditions = fields.conditions ?? [];
    super([message, ...conditions.map((condition) => `- ${condition.message}`)].join("\n"));
    this.name = "RequestError";
    this.status = fields.status ?? null;
    this.conditions = conditions;
    this.notReady = fields.notReady ?? [];
    this.unlinked = fields.unlinked ?? [];
  }
};
async function blockRequest(deps, block, entry, name2, given, opts) {
  const spec = own(entry.requests, name2);
  if (spec === void 0) {
    throw new Error(`The block class "${idText(entry)}" has no request "${name2}".`);
  }
  if (!isObject(given)) {
    throw new TypeError(`The args of the request "${name2}" are an object of state args and parameters.`);
  }
  if (opts.file !== void 0 && spec.file !== true) {
    throw new TypeError(
      `The request "${name2}" of the block class "${idText(entry)}" takes no file, since its new_block_request() names no argument for one.`
    );
  }
  const notifier = givenNotifier(opts, `the request "${name2}" of block "${block}"`);
  const share = spec.action === true || opts.file !== void 0 ? "once" : spec.volatile === true ? "merge" : "keep";
  const what = `The request "${name2}" of block "${block}"`;
  const module = sourceModule({ block }, entry.package);
  const inCaller = keepContext();
  for (let attempt3 = 1; ; attempt3++) {
    const reads = await evaluateReads(deps, block, entry, name2, spec.inputs, opts.signal);
    if (!deps.bound()) throw deps.unboundError();
    const board = deps.store.board();
    const state2 = own(board.blocks, block)?.state;
    if (state2 === void 0) throw new Error(`Block "${block}" left the board, so its request "${name2}" did not go to R.`);
    const args = {};
    for (const arg of spec.state_args) {
      const value2 = own(state2, arg);
      if (value2 !== void 0 && !Object.hasOwn(given, arg)) args[arg] = value2;
    }
    for (const [arg, value2] of Object.entries(given)) {
      if (value2 !== void 0) args[arg] = value2;
    }
    const options = {};
    for (const id2 of spec.options) {
      const value2 = nestedValue(board.options, internedRecord(id2));
      if (value2 !== void 0) (options[id2.package] ??= {})[id2.id] = value2;
    }
    const request = {
      kind: "request",
      type: "block_class",
      registry_id: interned(entry.package, entry.id),
      block,
      name: name2,
      args,
      reads,
      ...spec.options.length === 0 ? {} : { options }
    };
    const { reply, body } = await inCaller(
      () => deps.answers.ask(
        { request, share, ...opts.file === void 0 ? {} : { body: opts.file } },
        {
          ...opts.signal === void 0 ? {} : { signal: opts.signal },
          ...opts.progress === void 0 ? {} : { progress: opts.progress.bind(opts) }
        }
      )
    );
    if (!deps.bound()) throw deps.unboundError();
    const conditions = "conditions" in reply ? reply.conditions : [];
    switch (reply.status) {
      case "ok":
        deps.replied(module, { type: "block_class", name: name2 }, conditions, notifier);
        if (body !== null) return body;
        return "value" in reply && reply.value !== void 0 ? reply.value : null;
      case "missing":
        if (attempt3 < ATTEMPTS) continue;
        throw new RequestError(`${what} gave up, since R kept lacking the results it reads.`, {
          status: "missing"
        });
      case "cancelled":
        throw new RequestError(`R cancelled the request "${name2}" of block "${block}".`, { status: "cancelled" });
      default:
        deps.replied(module, { type: "block_class", name: name2 }, conditions, notifier);
        throw new RequestError(`R replied ${reply.status} to the request "${name2}" of block "${block}".`, {
          status: reply.status,
          conditions
        });
    }
  }
}
async function evaluateReads(deps, block, entry, name2, names, signal5) {
  const what = `The request "${name2}" of block "${block}"`;
  if (names.length === 0) return [];
  const inputs = deps.scheduler.inputs(block);
  if (inputs === void 0) throw new Error(`Block "${block}" left the board, so its request "${name2}" did not go to R.`);
  const unlinked = inputs.unlinked.filter((input2) => names.includes(input2));
  if (unlinked.length > 0) {
    throw new RequestError(
      `${what} did not go to R, since no link feeds its ${unlinked.length === 1 ? "input" : "inputs"} ${quoted(unlinked)}.`,
      { unlinked }
    );
  }
  const read = inputs.recipe.filter(
    (input2) => names.includes(input2.input) || names.includes("...") && !entry.inputs.includes(input2.input)
  );
  const upstream = [...new Set(read.flatMap((input2) => input2.block ?? []))];
  if (upstream.length === 0) return read.map((input2) => ({ input: input2.input }));
  const statuses = await deps.scheduler.evaluate(upstream, void 0, signal5 === void 0 ? {} : { signal: signal5 });
  const notReady = read.flatMap((input2) => {
    if (input2.block === void 0) return [];
    const status = own(statuses, input2.block);
    return status === void 0 || status.status === "ready" ? [] : [{ block: input2.block, status, input: input2.input }];
  });
  if (notReady.length > 0) {
    const listed2 = notReady.map(({ input: input2, status }) => `"${input2}" reads ${status.status}`);
    throw new RequestError(`${what} did not go to R, since an input it reads is not ready: ${listed2.join(", ")}.`, {
      notReady
    });
  }
  return read.map(
    (input2) => input2.block === void 0 ? { input: input2.input } : { input: input2.input, block: input2.block, revision: own(statuses, input2.block)?.revision ?? 0 }
  );
}

// srcts/mount/shared.ts
init_log2();
init_internal();
function moduleExports(exports, module, pkg) {
  if (!isObject(exports) || typeof exports.api !== "number") {
    throw new ModuleError(module, pkg, "declares no major of core's JS API, as `export const api = 1`.");
  }
  if (exports.api !== API) {
    throw new ModuleError(
      module,
      pkg,
      `was built against major ${String(exports.api)} of core's JS API, where core's is ${String(API)}.`
    );
  }
  return exports;
}
function mountableModule(exports, module, pkg) {
  const mod = moduleExports(exports, module, pkg).default;
  if (!isObject(mod) || typeof mod.render !== "function") {
    throw new ModuleError(module, pkg, "has no default export with a render() function.");
  }
  return mod;
}
function optionReader(values, named5, unnamed) {
  return (given) => {
    const id2 = givenOptionId(given, "option()");
    if (!named5.includes(id2)) throw new Error(unnamed(idText(id2)));
    return nestedValue(values, id2);
  };
}
function withoutOptions(module, ids2) {
  return `Without the board option${ids2.length === 1 ? "" : "s"} ${quoted(ids2.map(idText))}, ${module} cannot draw.`;
}
function showError(el, message) {
  const box = document.createElement("div");
  box.setAttribute("role", "alert");
  box.className = "bc:rounded-sm bc:border bc:border-destructive bc:p-2 bc:font-sans bc:text-sm bc:text-destructive-text bc:whitespace-pre-wrap";
  box.textContent = message;
  el.replaceChildren(box);
}
function attempt(fn) {
  try {
    fn();
  } catch (error) {
    log.error(asError(error));
  }
}
function onAbort(signal5, fn) {
  signal5.addEventListener("abort", fn, { once: true });
  return () => {
    signal5.removeEventListener("abort", fn);
  };
}
var REPLACED = "Another board opened, so core mounts nothing more of the board before.";
function announceTo(listeners, ...args) {
  for (const fn of [...listeners]) {
    attempt(() => {
      fn(...args);
    });
  }
}

// srcts/mount/option.ts
function mountOption(deps, el, given) {
  const { store } = deps;
  if (deps.replaced.aborted) throw new Error(REPLACED);
  const option = givenOptionId(given, "mountOption()");
  const named5 = idText(option);
  const def = store.options.registered().get(option);
  if (def === void 0) {
    throw new Error(`No package registers the board option "${named5}" whose UI to mount.`);
  }
  const module = sourceModule({ option }, option.package);
  const controller = new AbortController();
  const ended = () => controller.signal.aborted;
  const listeners = /* @__PURE__ */ new Set();
  let value2;
  let seen = store.board().options;
  let cleanup;
  let stopKeeping;
  const notified = /* @__PURE__ */ new Set();
  function bound() {
    return !deps.replaced.aborted;
  }
  const unboundError = () => new Error(`Another board opened, so the host of the board option "${named5}" no longer changes it.`);
  function current2() {
    return nestedValue(store.board().options, option);
  }
  const host = {
    option,
    value: () => value2,
    on(event, fn) {
      const heard = event;
      if (heard !== "value") {
        throw new Error(`The host of a board option announces "value", not ${JSON.stringify(event)}.`);
      }
      const wrapped = () => {
        fn();
      };
      listeners.add(wrapped);
      return () => {
        listeners.delete(wrapped);
      };
    },
    async submit(next, opts) {
      if (!bound()) throw unboundError();
      const notifier = givenNotifier(opts, `a submit of the board option "${named5}"`);
      try {
        await deps.commands.run(interned("blockr.core", "set_option"), { id: option, value: next });
      } catch (error) {
        deps.refused(error, { option }, notifier);
        throw error;
      }
    },
    request(name2, args = {}, opts = {}) {
      if (typeof name2 !== "string" || name2 === "") {
        return Promise.reject(new TypeError("A request of a board option is named by a non-empty string."));
      }
      if (!isObject(args)) return Promise.reject(new TypeError(`The args of the request "${name2}" are an object.`));
      if (!bound()) return Promise.reject(unboundError());
      return optionRequest(deps, module, option, name2, args, opts);
    },
    notify(notification) {
      const given2 = checkRaised(notification);
      if (ended()) return () => void 0;
      const withdraw = deps.notify(module, given2);
      const mine = () => {
        notified.delete(mine);
        withdraw();
      };
      notified.add(mine);
      return mine;
    },
    log: createLog(module.package ?? null),
    core: deps.core
  };
  const offStore = store.subscribe((_change, board) => {
    if (board.options === seen) return;
    seen = board.options;
    const next = current2();
    if (next === void 0 || next === value2) return;
    value2 = next;
    announceTo(listeners);
  });
  const offEnd = onAbort(deps.replaced, end);
  function end() {
    if (ended()) return;
    controller.abort();
    offEnd();
    offStore();
    stopKeeping?.();
    listeners.clear();
    for (const withdraw of [...notified]) withdraw();
    if (cleanup !== void 0) attempt(cleanup);
    el.replaceChildren();
  }
  void (async () => {
    const kept = deps.keepOptions([option], `the UI of the board option "${named5}"`, end);
    stopKeeping = kept.stop;
    const failures = await kept.added;
    if (ended()) return;
    value2 = current2();
    if (value2 === void 0 && failures.length > 0) {
      kept.stop();
      return;
    }
    try {
      const rendered = await def.ui.render({ el, host, signal: controller.signal });
      if (typeof rendered !== "function") return;
      if (ended()) attempt(rendered);
      else cleanup = rendered;
    } catch (error) {
      fail(new Error(`The UI of the board option "${named5}" failed in render(): ${errorMessage(error)}`, { cause: error }));
    }
  })();
  function fail(error) {
    if (ended()) return;
    log.error(asError(error));
    deps.raise(coreNotification("module_failed", "error", errorMessage(error), { module }));
  }
  return end;
}
async function optionRequest(deps, module, option, name2, args, opts) {
  const named5 = idText(option);
  const notifier = givenNotifier(opts, `the request "${name2}" of the board option "${named5}"`);
  const { reply, body } = await deps.scheduler.request(
    { kind: "request", type: "option", option, name: name2, args: { ...args } },
    {
      ...opts.file === void 0 ? {} : { body: opts.file },
      ...opts.signal === void 0 ? {} : { signal: opts.signal },
      ...opts.progress === void 0 ? {} : { progress: opts.progress.bind(opts) }
    }
  );
  const conditions = "conditions" in reply ? reply.conditions : [];
  switch (reply.status) {
    case "ok":
      deps.replied(module, { type: "option", name: name2 }, conditions, notifier);
      if (body !== null) return body;
      return "value" in reply && reply.value !== void 0 ? reply.value : null;
    case "cancelled":
      throw new RequestError(`R cancelled the request "${name2}" of the board option "${named5}".`, { status: "cancelled" });
    default:
      deps.replied(module, { type: "option", name: name2 }, conditions, notifier);
      throw new RequestError(`R replied ${reply.status} to the request "${name2}" of the board option "${named5}".`, {
        status: reply.status,
        conditions
      });
  }
}

// srcts/mount/output.ts
init_internal();
init_log2();
init_trace2();
var SETTLE_MS = 150;
var ATTEMPTS2 = 3;
var EMPTY = Object.freeze({});
function createShelves() {
  const shelves = /* @__PURE__ */ new Map();
  const giveUp = (shelf) => {
    for (const flight of shelf.flights.values()) flight.controller.abort();
    shelf.flights.clear();
  };
  return {
    of(block) {
      let shelf = shelves.get(block);
      if (shelf === void 0) {
        shelf = { params: {}, last: void 0, notified: [], mounts: /* @__PURE__ */ new Set(), flights: /* @__PURE__ */ new Map() };
        shelves.set(block, shelf);
      }
      return shelf;
    },
    drop(block) {
      const shelf = shelves.get(block);
      if (shelf === void 0) return;
      giveUp(shelf);
      shelves.delete(block);
    }
  };
}
function coreFailure(code, message) {
  return { kind: "core", code, message };
}
function whyFailed(reply, block) {
  const conditions = "conditions" in reply ? reply.conditions : [];
  const error = conditions.find((condition) => condition.severity === "error");
  return error ?? coreFailure("output_unanswered", `R failed to make the output of block "${block}".`);
}
function mountOutput(deps, el, block) {
  const { store, scheduler, loader, measure } = deps;
  if (deps.replaced.aborted) throw new Error(REPLACED);
  const found = own(store.board().blocks, block);
  if (found === void 0) {
    throw new Error(`The board holds no block "${block}" whose output to mount.`);
  }
  const entry = store.blockRegistry().get(found.registry_id);
  if (entry === void 0) {
    throw new Error(`The block registry has no class "${idText(found.registry_id)}" for block "${block}".`);
  }
  const shelf = deps.shelves.of(block);
  const controller = new AbortController();
  const ended = () => controller.signal.aborted;
  const outputOptions = (entry.output_options ?? []).map(internedRecord);
  const className = idText(entry);
  const expected = /* @__PURE__ */ new Map();
  const ready = /* @__PURE__ */ new Map();
  const preparing = /* @__PURE__ */ new Map();
  let info = measure.info(el);
  let held4;
  let asking;
  let error = null;
  let drawing;
  let options = store.board().options;
  const waiting2 = /* @__PURE__ */ new Set();
  const broken = /* @__PURE__ */ new WeakSet();
  function bound() {
    return !ended() && !deps.replaced.aborted && Object.hasOwn(store.board().blocks, block);
  }
  const unboundError = () => new Error(
    deps.replaced.aborted ? `Another board opened, so the host of the output of block "${block}" no longer asks R.` : `Block "${block}" left the board, so the host of its output no longer asks R.`
  );
  const rendererModule = (renderer) => sourceModule({ block }, renderer.package, rendererIdOf(renderer));
  function prepare(given) {
    const id2 = rendererIdOf(given);
    let loading = preparing.get(id2);
    if (loading === void 0) {
      loading = (async () => {
        const pkg = given.package;
        const source = given.css === void 0 ? { module: given.module } : { module: given.module, css: given.css };
        const mod = mountableModule(await loader.load(source, pkg), given.module, pkg);
        return { renderer: given, mod };
      })();
      preparing.set(id2, loading);
    }
    return loading;
  }
  function expect(given) {
    const id2 = rendererIdOf(given);
    if (expected.has(id2)) return;
    expected.set(id2, given);
    prepare(given).then(
      (prepared) => {
        if (ended()) return;
        ready.set(id2, prepared);
        sync();
      },
      (failure) => {
        fail(failure, given);
      }
    );
  }
  function named5() {
    if ([...expected.keys()].some((id2) => !ready.has(id2))) return void 0;
    return outputOptions;
  }
  function values(ids2) {
    const options2 = store.board().options;
    return nestedRecord(
      ids2.flatMap((id2) => {
        const value2 = nestedValue(options2, id2);
        return value2 === void 0 ? [] : [[id2, value2]];
      })
    );
  }
  function onScreen() {
    return info !== null && deps.onScreen.holds(el, block);
  }
  function wanted() {
    if (info === null) return void 0;
    if (waiting2.size === 0 && !onScreen()) return void 0;
    const ids2 = named5();
    if (ids2 === void 0) return void 0;
    if (ids2.some((id2) => nestedValue(store.board().options, id2) === void 0)) return void 0;
    const status = scheduler.status(block);
    if (status?.status !== "ready") return void 0;
    return { asked: { revision: status.revision, options: values(ids2), info, params: shelf.params }, ids: ids2 };
  }
  function fits2(asked, want, ids2) {
    if (asked.revision !== want.revision || !jsonEqual(asked.info, want.info)) return false;
    if (!jsonEqual(asked.params, want.params)) return false;
    return ids2.every((id2) => jsonEqual(nestedValue(asked.options, id2), nestedValue(want.options, id2)));
  }
  function sync() {
    if (ended()) return;
    const want = wanted();
    if (want !== void 0) {
      if (held4 !== void 0 && fits2(held4.asked, want.asked, want.ids)) {
        stopAsking();
      } else if (shelf.last !== void 0 && shelf.last !== held4 && fits2(shelf.last.asked, want.asked, want.ids)) {
        stopAsking();
        take(shelf.last);
      } else {
        const key = outputRequestKey(want.asked);
        if (asking?.key !== key) {
          stopAsking();
          asking = join(key, want.asked);
          announce2();
        }
      }
    }
    draw();
    wake();
  }
  function stopAsking() {
    if (asking === void 0) return;
    asking.leave();
    asking = void 0;
    announce2();
  }
  function join(key, asked) {
    let flight = shelf.flights.get(key);
    if (flight === void 0) {
      const aborted = new AbortController();
      const done = scheduler.request(
        { kind: "output", block, revision: asked.revision, options: asked.options, info: asked.info, params: asked.params },
        { signal: aborted.signal }
      ).then((answer2) => {
        if (answer2.reply.status === "ok" && "output" in answer2.reply && !deps.replaced.aborted) {
          shelf.last = { asked, output: answer2.reply.output, body: answer2.body };
        }
        heard(answer2.reply);
        return answer2;
      });
      const started = { done, controller: aborted, callers: 0 };
      void done.catch((failure) => {
        if (!aborted.signal.aborted) unanswered(errorMessage(failure));
      }).finally(() => {
        if (shelf.flights.get(key) === started) shelf.flights.delete(key);
      });
      shelf.flights.set(key, started);
      flight = started;
    }
    const mine = flight;
    mine.callers += 1;
    let left2 = false;
    const ask = {
      key,
      leave() {
        if (left2) return;
        left2 = true;
        mine.callers -= 1;
        if (mine.callers === 0) {
          if (shelf.flights.get(key) === mine) shelf.flights.delete(key);
          mine.controller.abort();
        }
      }
    };
    mine.done.then(
      (answer2) => {
        if (left2) return;
        left2 = true;
        mine.callers -= 1;
        if (asking === ask) asking = void 0;
        received(asked, answer2);
      },
      (failure) => {
        if (left2) return;
        left2 = true;
        mine.callers -= 1;
        if (asking === ask) asking = void 0;
        if (!ended()) failed3(coreFailure("output_unanswered", errorMessage(failure)));
      }
    );
    return ask;
  }
  function received(asked, { reply, body }) {
    if (ended()) return;
    switch (reply.status) {
      case "ok":
        take({ asked, output: reply.output, body });
        return;
      case "error":
        failed3(whyFailed(reply, block));
        return;
      default:
        announce2();
    }
  }
  function heard(reply) {
    if (deps.replaced.aborted) return;
    if (reply.status === "ok" && "output" in reply) {
      hold(reply.conditions);
    } else if (reply.status === "error") {
      const why = whyFailed(reply, block);
      hold("conditions" in reply ? reply.conditions : [], "kind" in why ? [why] : []);
    }
  }
  function unanswered(message) {
    if (!deps.replaced.aborted) hold([], [coreFailure("output_unanswered", message)]);
  }
  function hold(byR, byCore = []) {
    const before = shelf.notified;
    const fromR = (condition) => deps.raise({
      severity: condition.severity,
      message: condition.message,
      source: { kind: "r", class: condition.class, request: { type: "output" } },
      about: { block }
    });
    const fromCore = (failure) => deps.raise({ severity: "error", message: failure.message, source: { kind: "core", code: failure.code }, about: { block } });
    shelf.notified = [...byR.map(fromR), ...byCore.map(fromCore)];
    for (const withdraw of before) withdraw();
  }
  function failed3(why) {
    error = why;
    announce2();
  }
  function fail(failure, by2) {
    if (ended() || broken.has(failure)) return;
    broken.add(failure);
    log.error(asError(failure));
    deps.raise(coreNotification("module_failed", "error", errorMessage(failure), { module: rendererModule(by2) }));
  }
  function take(next) {
    held4 = next;
    error = null;
    const named6 = next.output.renderer;
    expect(named6);
    if (drawing !== void 0 && rendererIdOf(drawing.prepared.renderer) !== rendererIdOf(named6)) unmountRenderer();
    draw();
    announce2();
    wake();
  }
  function draw() {
    if (held4 === void 0 || drawing !== void 0 || !onScreen()) return;
    const named6 = held4.output.renderer;
    prepare(named6).then(
      (prepared) => {
        if (ended() || drawing !== void 0 || held4 === void 0 || rendererIdOf(held4.output.renderer) !== rendererIdOf(prepared.renderer) || !onScreen()) {
          return;
        }
        mountRenderer(prepared);
      },
      (failure) => {
        fail(failure, named6);
      }
    );
  }
  function mountRenderer(prepared) {
    const signal5 = new AbortController();
    const current3 = { prepared, host: outputHost(prepared), controller: signal5, cleanup: void 0 };
    drawing = current3;
    el.replaceChildren();
    void (async () => {
      try {
        const rendered = await prepared.mod.render({ el, host: current3.host, signal: signal5.signal });
        if (typeof rendered !== "function") return;
        if (signal5.signal.aborted) attempt(rendered);
        else current3.cleanup = rendered;
      } catch (failure) {
        if (signal5.signal.aborted) return;
        const pkg = prepared.renderer.package;
        const why = new ModuleError(prepared.renderer.module, pkg, `failed in render(): ${errorMessage(failure)}`, {
          cause: failure
        });
        el.replaceChildren();
        fail(why, prepared.renderer);
      }
    })();
  }
  function unmountRenderer() {
    const current3 = drawing;
    if (current3 === void 0) return;
    drawing = void 0;
    current3.host.drop();
    current3.controller.abort();
    if (current3.cleanup !== void 0) attempt(current3.cleanup);
    el.replaceChildren();
  }
  function announce2() {
    drawing?.host.announce();
  }
  function wake() {
    announceTo(waiting2);
  }
  function optionsFor(asked) {
    const now = store.board().options;
    return nestedRecord(
      outputOptions.flatMap((id2) => {
        const value2 = (asked === void 0 ? void 0 : nestedValue(asked.options, id2)) ?? nestedValue(now, id2);
        return value2 === void 0 ? [] : [[id2, value2]];
      })
    );
  }
  function replaceParams(value2) {
    if (!bound()) return;
    const next = frozenCopy(value2);
    if (jsonEqual(next, shelf.params)) return;
    shelf.params = next;
    announceTo(shelf.mounts);
  }
  function current2(name2, signal5) {
    return new Promise((resolve, reject) => {
      const settle2 = () => {
        if (!bound()) {
          reject(unboundError());
          return true;
        }
        if (signal5?.aborted === true) {
          reject(asError(signal5.reason));
          return true;
        }
        const status = scheduler.status(block);
        if (status === void 0) {
          reject(unboundError());
          return true;
        }
        if (status.status === "failed" || status.status === "invalid" || status.status === "waiting") {
          reject(
            new RequestError(
              `The request "${name2}" of the output of block "${block}" did not go to R, since the block reads ${status.status}.`,
              { notReady: [{ block, status }] }
            )
          );
          return true;
        }
        if (status.status === "ready" && held4?.asked.revision === status.revision) {
          resolve(held4);
          return true;
        }
        return false;
      };
      if (settle2()) return;
      const check2 = () => {
        if (settle2()) stop();
      };
      const stop = () => {
        waiting2.delete(check2);
        signal5?.removeEventListener("abort", check2);
      };
      waiting2.add(check2);
      signal5?.addEventListener("abort", check2, { once: true });
      sync();
    });
  }
  async function request(prepared, name2, args, opts) {
    const what = `The request "${name2}" of the output of block "${block}"`;
    const notifier = givenNotifier(opts, `the request "${name2}" of the output of block "${block}"`);
    const module = rendererModule(prepared.renderer);
    const requested2 = { type: opts.scope === "renderer" ? "renderer" : "output_class", name: name2 };
    const inCaller = keepContext();
    for (let attempt3 = 1; ; attempt3++) {
      const target2 = await current2(name2, opts.signal);
      const output = { block, revision: target2.asked.revision };
      const fields = { output, name: name2, args: { ...args }, options: target2.asked.options, params: target2.asked.params };
      const asked = opts.scope === "renderer" ? { kind: "request", type: "renderer", renderer: rendererIdOf(prepared.renderer), ...fields } : { kind: "request", type: "output_class", ...fields };
      const { reply, body } = await inCaller(
        () => deps.answers.ask(
          { request: asked, share: opts.file === void 0 ? "keep" : "once", ...opts.file === void 0 ? {} : { body: opts.file } },
          {
            ...opts.signal === void 0 ? {} : { signal: opts.signal },
            ...opts.progress === void 0 ? {} : { progress: opts.progress.bind(opts) }
          }
        )
      );
      if (!bound()) throw unboundError();
      const conditions = "conditions" in reply ? reply.conditions : [];
      switch (reply.status) {
        case "ok":
          deps.replied(module, requested2, conditions, notifier);
          if (body !== null) return body;
          return "value" in reply && reply.value !== void 0 ? reply.value : null;
        case "missing":
          if (attempt3 < ATTEMPTS2) continue;
          throw new RequestError(`${what} gave up, since R kept lacking the result it reads.`, { status: "missing" });
        case "cancelled":
          throw new RequestError(`R cancelled ${what.charAt(0).toLowerCase()}${what.slice(1)}.`, { status: "cancelled" });
        default:
          deps.replied(module, requested2, conditions, notifier);
          throw new RequestError(`R replied ${reply.status} to ${what.charAt(0).toLowerCase()}${what.slice(1)}.`, {
            status: reply.status,
            conditions
          });
      }
    }
  }
  function checkRequest(name2, args, opts) {
    if (typeof name2 !== "string" || name2 === "") return new TypeError("A request of an output is named by a non-empty string.");
    if (!isObject(args)) return new TypeError(`The args of the request "${name2}" are an object.`);
    if (!isObject(opts)) return new TypeError(`The options of the request "${name2}" are an object.`);
    const scope = opts.scope;
    if (scope !== void 0 && scope !== "class" && scope !== "renderer") {
      return new TypeError(`A request of an output has the scope "class" or "renderer", not ${JSON.stringify(scope)}.`);
    }
    return void 0;
  }
  function outputHost(prepared) {
    const listeners = /* @__PURE__ */ new Set();
    let named6;
    let following = true;
    const notified = /* @__PURE__ */ new Set();
    const module = rendererModule(prepared.renderer);
    return {
      block,
      output: () => held4?.output ?? null,
      body: () => held4?.body ?? null,
      params: () => held4?.asked.params ?? EMPTY,
      id: interned,
      option(id2) {
        let memo2 = named6;
        if (memo2 === void 0 || memo2.for !== held4) {
          const read = optionReader(
            optionsFor(held4?.asked),
            outputOptions,
            (unnamed) => `The output family of block class "${className}" names no board option "${unnamed}" in R, so the renderer "${idText(prepared.renderer)}" cannot read it.`
          );
          memo2 = { for: held4, read };
          named6 = memo2;
        }
        return memo2.read(id2);
      },
      loading: () => asking !== void 0,
      error: () => error,
      on(event, fn) {
        const heard2 = event;
        if (heard2 !== "output") {
          throw new Error(`The host of an output announces "output", not ${JSON.stringify(event)}.`);
        }
        const wrapped = () => {
          fn();
        };
        listeners.add(wrapped);
        return () => {
          listeners.delete(wrapped);
        };
      },
      setParams(params) {
        if (!isObject(params)) throw new TypeError("An output's parameters are an object.");
        if (following) replaceParams(params);
      },
      request(name2, args = {}, opts = {}) {
        const invalid = checkRequest(name2, args, opts);
        if (invalid !== void 0) return Promise.reject(invalid);
        if (!following || !bound()) return Promise.reject(unboundError());
        return request(prepared, name2, args, opts);
      },
      emit(name2, payload) {
        if (following && bound()) deps.emit({ block, name: name2, payload });
      },
      notify(notification) {
        const given = checkRaised(notification);
        if (!following || !bound()) return () => void 0;
        const withdraw = deps.notify(module, given);
        const mine = () => {
          notified.delete(mine);
          withdraw();
        };
        notified.add(mine);
        return mine;
      },
      log: createLog(module.package ?? null),
      core: deps.core,
      announce() {
        if (following) announceTo(listeners);
      },
      drop() {
        following = false;
        listeners.clear();
        for (const withdraw of [...notified]) withdraw();
      }
    };
  }
  const offOnScreen = deps.onScreen.subscribe(sync);
  const offStore = store.subscribe((_change, next) => {
    if (!Object.hasOwn(next.blocks, block)) {
      end();
      return;
    }
    if (next.options === options) return;
    options = next.options;
    sync();
  });
  const offScheduler = scheduler.subscribe((changed) => {
    if (changed.includes(block)) sync();
  });
  shelf.mounts.add(sync);
  let settling;
  const stopWatching = measure.watch(el, () => {
    if (settling !== void 0) clearTimeout(settling);
    settling = setTimeout(
      () => {
        settling = void 0;
        const next = measure.info(el);
        if (jsonEqual(next, info)) return;
        info = next;
        sync();
      },
      info === null ? 0 : SETTLE_MS
    );
  });
  const offEnd = onAbort(deps.replaced, end);
  const by = `the outputs of block class "${className}"`;
  const keepingOutputOptions = deps.keepOptions(outputOptions, by, lackOutputOptions);
  void keepingOutputOptions.added.then((failures) => {
    if (failures.length > 0) lackOutputOptions();
  });
  function lackOutputOptions() {
    if (ended()) return;
    const missing = outputOptions.filter((id2) => nestedValue(store.board().options, id2) === void 0);
    failed3(coreFailure("board_option_failed", withoutOptions(by, missing)));
  }
  function end() {
    if (ended()) return;
    controller.abort();
    offEnd();
    offOnScreen();
    offStore();
    offScheduler();
    keepingOutputOptions.stop();
    shelf.mounts.delete(sync);
    stopWatching();
    if (settling !== void 0) clearTimeout(settling);
    asking?.leave();
    asking = void 0;
    unmountRenderer();
    el.replaceChildren();
    wake();
  }
  for (const given of entry.renderers ?? []) expect(given);
  if (shelf.last !== void 0) take(shelf.last);
  sync();
  return end;
}
function outputRequestKey(asked) {
  return JSON.stringify([asked.revision, sorted2(asked.options), sorted2(asked.info), sorted2(asked.params)]);
}
function sorted2(x) {
  if (Array.isArray(x)) return x.map(sorted2);
  if (isObject(x)) {
    const object2 = x;
    return Object.fromEntries(
      Object.keys(object2).sort().map((name2) => [name2, sorted2(object2[name2] ?? null)])
    );
  }
  return x;
}
function rendererIdOf(renderer) {
  return interned(renderer.package, renderer.id);
}

// srcts/mount/user-picks.ts
init_log2();
init_store2();
init_internal();
function pickKey(id2) {
  return `blockr/board_option/${id2.package}/${id2.id}`;
}
function createUserPicks(storage) {
  const made2 = /* @__PURE__ */ new Map();
  function stored(key) {
    let text;
    try {
      text = storage?.getItem(key) ?? null;
    } catch {
      return void 0;
    }
    if (text === null) return void 0;
    let pick2;
    try {
      pick2 = JSON.parse(text);
    } catch {
      return void 0;
    }
    if (!isObject(pick2) || !Object.hasOwn(pick2, "value") || !isVersion(pick2.version)) return void 0;
    return { value: pick2.value, version: pick2.version };
  }
  return {
    get(id2) {
      const key = pickKey(id2);
      return made2.has(key) ? made2.get(key) : stored(key);
    },
    set(id2, pick2) {
      const key = pickKey(id2);
      made2.set(key, pick2);
      try {
        if (storage === void 0) throw new Error("The browser gives no local storage.");
        storage.setItem(key, JSON.stringify({ value: pick2.value, version: pick2.version }));
      } catch (error) {
        log.warn(
          `The browser did not keep the pick of the board option "${idText(id2)}", which holds for this page alone: ${errorMessage(error)}`
        );
      }
    },
    remove(id2) {
      const key = pickKey(id2);
      made2.delete(key);
      try {
        storage?.removeItem(key);
      } catch {
      }
    }
  };
}
function pageLocalStorage() {
  try {
    return globalThis.localStorage;
  } catch {
    return void 0;
  }
}
function memoryStorage(items = {}) {
  const held4 = new Map(Object.entries(items));
  return {
    getItem: (key) => held4.get(key) ?? null,
    setItem: (key, value2) => {
      held4.set(key, value2);
    },
    removeItem: (key) => {
      held4.delete(key);
    }
  };
}

// srcts/mount/block.ts
var CORE = "blockr.core";
var SET_OPTION = interned(CORE, "set_option");
var CHANGE_BLOCK = interned(CORE, "change_block");
var NO_STATUS = Object.freeze(unevaluated(0, false));
var EVERY_OUTPUT_ON_SCREEN = { holds: () => true, subscribe: () => () => void 0 };
function createMounts(options) {
  const { store, commands, scheduler, loader } = options;
  const replaced2 = options.signal ?? new AbortController().signal;
  const answers = createAnswers(scheduler, replaced2);
  const shelves = createShelves();
  const measure = options.measure ?? domMeasure();
  const emit = options.emit ?? (() => void 0);
  const raise = options.raise ?? raiseNothing;
  const replied2 = options.replied ?? repliedNothing;
  const notify = options.notify ?? notifyNothing;
  const refused2 = options.refused ?? refusedNothing;
  const listedOptions = options.listedOptions ?? {};
  const onScreen = options.onScreen ?? EVERY_OUTPUT_ON_SCREEN;
  store.subscribe((change) => {
    if ("opened" in change) return;
    for (const id2 of change.delta.blocks?.rm ?? []) shelves.drop(id2);
  });
  const userPicks = options.userPicks ?? createUserPicks(memoryStorage());
  const pickVersion = (id2) => store.options.registered().get(id2)?.scope === "user" ? nestedValue(listedOptions, id2)?.version : void 0;
  store.subscribe((change) => {
    if ("opened" in change || change.origin === CORE) return;
    for (const { id: id2, value: value2 } of change.delta.options?.set ?? []) {
      const version = pickVersion(id2);
      if (version !== void 0) userPicks.set(id2, { value: value2, version });
    }
    for (const id2 of change.delta.options?.unset ?? []) {
      if (pickVersion(id2) !== void 0) userPicks.remove(id2);
    }
  });
  const resolving = /* @__PURE__ */ new Map();
  const reported = /* @__PURE__ */ new Set();
  function failure(option, message) {
    if (!replaced2.aborted && !reported.has(message)) {
      reported.add(message);
      log.error(message);
      const concerns = store.options.registered().has(option) ? { module: sourceModule({ option }, option.package) } : { about: { option } };
      raise(coreNotification("board_option_failed", "error", message, concerns));
    }
    return [message];
  }
  function resolveDefault(id2, def) {
    const pending = resolving.get(id2);
    if (pending !== void 0) return pending;
    const given = def.default;
    const started = typeof given === "function" ? Promise.resolve().then(() => given(options.core())) : Promise.resolve(given);
    resolving.set(id2, started);
    const settled2 = () => {
      if (resolving.get(id2) === started) resolving.delete(id2);
    };
    started.then(settled2, settled2);
    return started;
  }
  async function addOptions(ids2, by) {
    const failures = await Promise.all(
      [...new Set(ids2)].map(async (id2) => {
        if (nestedValue(store.board().options, id2) !== void 0) return [];
        const def = store.options.registered().get(id2);
        if (def === void 0) {
          return failure(id2, `The board option "${idText(id2)}", which ${by} requires, is defined by no package loaded.`);
        }
        const picked = boardPick(def);
        let value2;
        try {
          value2 = await (picked === void 0 ? resolveDefault(id2, def) : Promise.resolve(picked));
        } catch (error) {
          return failure(id2, `The default of the board option "${idText(id2)}", which ${by} requires, failed: ${errorMessage(error)}`);
        }
        if (replaced2.aborted || nestedValue(store.board().options, id2) !== void 0) return [];
        try {
          await commands.run(SET_OPTION, { id: id2, value: value2 }, CORE);
        } catch (error) {
          return failure(
            id2,
            `The default of the board option "${idText(id2)}", which ${by} requires, did not go onto the board: ${errorMessage(error)}`
          );
        }
        return [];
      })
    );
    return failures.flat();
  }
  function boardPick(def) {
    const { id: id2 } = def;
    const version = pickVersion(id2);
    if (version === void 0) return void 0;
    const pick2 = userPicks.get(id2);
    if (pick2 === void 0) return void 0;
    if (pick2.version > version) {
      log.debug(
        `Core takes the default of the board option "${idText(id2)}" and leaves the user's pick of it alone, which records version ${String(pick2.version)} of its shape, while R gives version ${String(version)}.`
      );
      return void 0;
    }
    try {
      const value2 = pick2.version === version ? pick2.value : migratedOption(def, pick2.value, pick2.version);
      store.dryRun({ options: { set: [{ id: id2, value: value2 }] } });
      return value2;
    } catch (error) {
      userPicks.remove(id2);
      const why = error instanceof StoreError ? error.failures.join(" ") : errorMessage(error);
      log.warn(`Core forgot the user's pick of the board option "${idText(id2)}" and takes its default instead: ${why}`);
      return void 0;
    }
  }
  function keepOptions(ids2, by, failed3 = () => void 0) {
    if (ids2.length === 0) return { added: Promise.resolve([]), stop: () => void 0 };
    let stopped = false;
    const off = store.subscribe((change, board) => {
      if ("opened" in change) return;
      const removed = (change.delta.options?.unset ?? []).filter(
        (id2) => ids2.includes(id2) && nestedValue(board.options, id2) === void 0
      );
      if (removed.length === 0) return;
      void addOptions(removed, by).then((failures) => {
        if (!stopped && failures.length > 0) failed3(failures);
      });
    });
    return {
      added: addOptions(ids2, by),
      stop: () => {
        stopped = true;
        off();
      }
    };
  }
  function mountBlock(el, block) {
    if (replaced2.aborted) throw new Error(REPLACED);
    const found = own(store.board().blocks, block);
    if (found === void 0) {
      throw new Error(`The board holds no block "${block}" to mount.`);
    }
    const entry = store.blockRegistry().get(found.registry_id);
    if (entry === void 0) {
      throw new Error(`The block registry has no class "${idText(found.registry_id)}" for block "${block}".`);
    }
    const pkg = entry.package;
    const module = sourceModule({ block }, pkg);
    const by = `the UI module of block class "${idText(entry)}"`;
    const controller = new AbortController();
    const { signal: signal5 } = controller;
    const ended = () => signal5.aborted;
    let cleanup;
    let stopKeeping;
    const end = () => {
      if (ended()) return;
      offEnd();
      host.drop();
      stopKeeping?.();
      controller.abort();
      if (cleanup !== void 0) attempt(cleanup);
      el.replaceChildren();
    };
    const host = blockHost({
      store,
      commands,
      scheduler,
      loader,
      answers,
      core: options.core(),
      block,
      entry,
      module,
      replaced: replaced2,
      replied: replied2,
      notify,
      refused: refused2,
      unbound: end
    });
    const offEnd = onAbort(replaced2, end);
    void (async () => {
      let exports;
      try {
        exports = await loader.load({ module: entry.module, ...entry.css === void 0 ? {} : { css: entry.css } }, pkg);
      } catch (error) {
        fail(error);
        return;
      }
      if (ended()) return;
      let mod;
      try {
        mod = mountableModule(exports, entry.module, pkg);
      } catch (error) {
        fail(error);
        return;
      }
      const named5 = classOptions(entry);
      const kept = keepOptions(named5, by, () => {
        if (ended()) return;
        end();
        lacking(named5);
      });
      stopKeeping = kept.stop;
      const failures = await kept.added;
      if (ended()) return;
      if (failures.length > 0) {
        kept.stop();
        lacking(named5);
        return;
      }
      host.name(named5);
      try {
        const rendered = await mod.render({ el, host, signal: signal5 });
        if (typeof rendered !== "function") return;
        if (ended()) attempt(rendered);
        else cleanup = rendered;
      } catch (error) {
        fail(new ModuleError(entry.module, pkg, `failed in render(): ${errorMessage(error)}`, { cause: error }));
      }
    })();
    function fail(error) {
      if (ended()) return;
      log.error(asError(error));
      raise(coreNotification("module_failed", "error", errorMessage(error), { module }));
    }
    function lacking(ids2) {
      const missing = ids2.filter((id2) => nestedValue(store.board().options, id2) === void 0);
      raise(coreNotification("module_failed", "error", withoutOptions(by, missing), { module }));
    }
    return end;
  }
  return {
    mountBlock,
    mountOutput: (el, block) => mountOutput(
      {
        store,
        scheduler,
        loader,
        answers,
        shelves,
        measure,
        replaced: replaced2,
        addOptions,
        keepOptions,
        emit,
        raise,
        replied: replied2,
        notify,
        onScreen,
        core: options.core()
      },
      el,
      block
    ),
    mountOption: (el, option) => mountOption(
      { store, commands, scheduler, replaced: replaced2, keepOptions, raise, replied: replied2, notify, refused: refused2, core: options.core() },
      el,
      option
    ),
    addOptions,
    keepOptions
  };
}
function classOptions(entry) {
  const read = Object.values(entry.requests).flatMap((request) => request.options);
  return [...new Set([...entry.options ?? [], ...read].map(internedRecord))];
}
var contextValues = /* @__PURE__ */ new WeakMap();
function blockHost(deps) {
  const { store, commands, scheduler, block, entry } = deps;
  let seen = store.board();
  let named5 = [];
  let state2 = mountedBlock(seen)?.state ?? {};
  let context4 = blockContext(mountedBlock(seen));
  let following = true;
  let gone = false;
  const listeners = { state: /* @__PURE__ */ new Set(), context: /* @__PURE__ */ new Set() };
  const notified = /* @__PURE__ */ new Set();
  function mountedBlock(board) {
    return own(board.blocks, block);
  }
  function blockContext(now) {
    const recipe = scheduler.inputs(block)?.recipe ?? [];
    const values = Object.freeze(
      nestedRecord(
        named5.flatMap((id2) => {
          const value2 = nestedValue(seen.options, id2);
          return value2 === void 0 ? [] : [[id2, value2]];
        })
      )
    );
    const context5 = Object.freeze({
      name: now?.name ?? "",
      status: scheduler.status(block) ?? NO_STATUS,
      inputs: Object.freeze(
        recipe.flatMap(
          (input2) => input2.block === void 0 ? [] : [Object.freeze({ input: input2.input, revision: scheduler.status(input2.block)?.revision ?? 0 })]
        )
      ),
      option: optionReader(
        values,
        named5,
        (id2) => `The block class "${idText(entry)}" names no board option "${id2}" in R, so its UI module cannot read it.`
      )
    });
    contextValues.set(context5, values);
    return context5;
  }
  function bound() {
    return !gone && !deps.replaced.aborted && Object.hasOwn(store.board().blocks, block);
  }
  function announce2(event) {
    for (const fn of [...listeners[event]]) {
      try {
        fn();
      } catch (error) {
        log.error(asError(error));
      }
    }
  }
  function refresh() {
    const now = mountedBlock(seen);
    if (now === void 0) {
      unbind();
      return;
    }
    const stateChanged = now.state !== state2;
    if (stateChanged) state2 = now.state;
    const next = blockContext(now);
    const contextChanged = !sameContext(context4, next);
    if (contextChanged) context4 = next;
    if (stateChanged) announce2("state");
    if (contextChanged) announce2("context");
  }
  function unbind() {
    if (gone) return;
    gone = true;
    stop();
    deps.unbound();
  }
  const offStore = store.subscribe((_change, board) => {
    seen = board;
    refresh();
  });
  const offScheduler = scheduler.subscribe(() => {
    if (following && store.board() === seen) refresh();
  });
  function stop() {
    following = false;
    offStore();
    offScheduler();
  }
  const unboundError = () => new Error(
    deps.replaced.aborted ? `Another board opened, so the host of block "${block}" no longer changes it.` : `Block "${block}" left the board, so its host no longer changes it.`
  );
  return {
    block,
    class: interned(entry.package, entry.id),
    state: () => state2,
    context: () => context4,
    on(event, fn) {
      const heard = own(listeners, event);
      if (heard === void 0) {
        throw new Error(`A block's host announces "state" and "context", not ${JSON.stringify(event)}.`);
      }
      const wrapped = () => {
        fn();
      };
      heard.add(wrapped);
      return () => {
        heard.delete(wrapped);
      };
    },
    // The store commits what the command sets before submit() returns, as it
    // commits every command that does not prepare.
    async submit(change, opts) {
      if (!bound()) throw unboundError();
      if (!isObject(change)) throw new TypeError("A submit takes the state args it changes, as an object.");
      const notifier = givenNotifier(opts, `a submit of block "${block}"`);
      const set = Object.fromEntries(Object.entries(change).filter(([, value2]) => value2 !== void 0));
      const unset = Object.entries(change).flatMap(([arg, value2]) => value2 === void 0 ? [arg] : []);
      try {
        await commands.run(CHANGE_BLOCK, { id: block, state: set, ...unset.length === 0 ? {} : { unset } });
      } catch (error) {
        deps.refused(error, { block }, notifier);
        throw error;
      }
    },
    request(name2, args = {}, opts = {}) {
      if (!bound()) return Promise.reject(unboundError());
      return blockRequest({ ...deps, bound, unboundError }, block, entry, name2, args, opts);
    },
    async evaluate(params) {
      if (!bound()) throw unboundError();
      if (!isObject(params)) {
        throw new TypeError("A host's evaluate() takes the parameters that the block's block_eval() method reads, as an object.");
      }
      const statuses = await scheduler.evaluate([block], params);
      const status = own(statuses, block);
      if (status === void 0) throw unboundError();
      return status;
    },
    id: interned,
    module(id2) {
      return deps.loader.module(givenModuleId(id2));
    },
    notify(notification) {
      const given = checkRaised(notification);
      if (!following) return () => void 0;
      const withdraw = deps.notify(deps.module, given);
      const mine = () => {
        notified.delete(mine);
        withdraw();
      };
      notified.add(mine);
      return mine;
    },
    log: createLog(deps.module.package ?? null),
    core: deps.core,
    name(options) {
      named5 = options;
      context4 = blockContext(mountedBlock(seen));
    },
    drop() {
      stop();
      for (const withdraw of [...notified]) withdraw();
    }
  };
}
function sameContext(a, b) {
  return a.name === b.name && a.status === b.status && a.inputs.length === b.inputs.length && a.inputs.every((input2, i) => input2.input === b.inputs[i]?.input && input2.revision === b.inputs[i].revision) && jsonEqual(contextValues.get(a) ?? {}, contextValues.get(b) ?? {});
}

// srcts/stubs/mount.ts
async function mount(exports, host, el = document.createElement("div")) {
  const mod = mountableModule(exports, "under test", null);
  const controller = new AbortController();
  const cleanup = await mod.render({ el, host, signal: controller.signal });
  return {
    el,
    signal: controller.signal,
    unmount() {
      if (controller.signal.aborted) return;
      controller.abort();
      if (typeof cleanup === "function") cleanup();
    }
  };
}

// srcts/core/blockr-options.ts
init_protocol();
init_internal();
function createBlockrOptions(client) {
  const found = /* @__PURE__ */ new Map();
  let batch2;
  function ask(name2) {
    let asked = found.get(name2);
    if (asked === void 0) {
      asked = new Promise((resolve, reject) => {
        if (batch2 === void 0) {
          const sending = /* @__PURE__ */ new Map();
          batch2 = sending;
          void Promise.resolve().then(() => {
            if (batch2 === sending) batch2 = void 0;
            void send(sending);
          });
        }
        batch2.set(name2, { resolve, reject });
      });
      found.set(name2, asked);
    }
    return asked;
  }
  async function send(names) {
    const asked = [...names.keys()];
    let values;
    try {
      values = await requestBlockrOptions(client, asked);
    } catch (error) {
      const failure = new Error(`R sent no values of the blockr options ${quoted(asked)}: ${errorMessage(error)}`, { cause: error });
      for (const [name2, settle2] of names) {
        found.delete(name2);
        settle2.reject(failure);
      }
      return;
    }
    for (const [name2, settle2] of names) {
      settle2.resolve(Object.hasOwn(values, name2) ? values[name2] ?? null : void 0);
    }
  }
  return {
    async read(name2) {
      if (typeof name2 !== "string" || name2 === "") {
        throw new TypeError("A blockr option is read by its name, a non-empty string.");
      }
      return ask(name2);
    }
  };
}
async function requestBlockrOptions(client, names) {
  for (; ; ) {
    let reply;
    try {
      ({ reply } = await client.request({ kind: "blockr_options", names }));
    } catch (error) {
      if (error instanceof SessionEndedError) continue;
      throw error;
    }
    if (reply.status !== "ok" || !("values" in reply)) {
      const said = "conditions" in reply ? reply.conditions.map((c) => c.message).join(" ") : "";
      throw new Error(`R replied ${reply.status}. ${said}`.trim());
    }
    return reply.values;
  }
}

// srcts/actions/actions.ts
init_commands2();
init_log2();
init_internal();

// srcts/actions/advanced.ts
init_log2();
init_internal();

// srcts/actions/given.ts
init_internal();
function targetGiven(given) {
  if (isObject(given) && Object.keys(given).length === 1) {
    if (given.board === true) return Object.freeze({ board: true });
    const { selection } = given;
    if (Array.isArray(selection) && selection.every(isBoardObject)) {
      return Object.freeze({ selection: Object.freeze(selection.map((object2) => Object.freeze(internedObject({ ...object2 })))) });
    }
    if (isBoardObject(given)) return Object.freeze(internedObject({ ...given }));
  }
  if (isObject(given) && Object.keys(given).length === 2 && Object.hasOwn(given, "block") && Object.hasOwn(given, "input")) {
    const { block, input: input2 } = given;
    if (typeof block === "string" && block !== "" && typeof input2 === "string") return Object.freeze({ block, input: input2 });
  }
  throw new TypeError(
    `A board action acts on the board, as { board: true }, on a board object, as { block: "a" }, on an input of a block, as { block: "a", input: "x" }, or on a selection of board objects, as { selection: [{ block: "a" }, { link: "ab" }] }, not ${JSON.stringify(given)}.`
  );
}
function isElement(value2) {
  return isObject(value2) && typeof value2.focus === "function" && typeof value2.getBoundingClientRect === "function";
}

// srcts/actions/quick.ts
init_log2();
init_internal();
var SUBJECTS = {
  quick: "The quick action of the board action",
  pick: "A row of the quick action of the board action",
  submit: "A row of the quick action of the board action"
};
var GAVE = {
  quick: 'It gave no level of rows, as { rows: [{ kind: "item", label: "Head", pick: () => [] }] }.',
  pick: "It gave neither a batch of commands nor a level of rows.",
  submit: 'It gave no batch of commands, as [{ id: core.id("blockr.core", "change_block"), args: { id: "a", name: "Head" } }].'
};
var NO_BATCH = 'It gave no batch of commands, as [{ id: core.id("blockr.core", "remove_block"), args: { id: "a" } }].';
var NO_LEVEL = "It gave no level for the target, and the board action has no advanced action to open in its place.";
var MENU = "Board actions";
var FIRST = ["add", "edit", "clipboard"];
var LAST = "remove";
function inMenuOrder(actions) {
  const seen = [...new Set(actions.map(({ category }) => category))].filter(
    (category) => !FIRST.includes(category) && category !== LAST
  );
  const order = [...FIRST, ...seen, LAST];
  return [...actions].sort((a, b) => order.indexOf(a.category) - order.indexOf(b.category));
}
function openMenu(start3, parts) {
  const stack = [];
  const listeners = /* @__PURE__ */ new Set();
  let ended = false;
  let levels = 0;
  let view;
  function changed() {
    view = void 0;
    for (const fn of [...listeners]) fn();
  }
  function now() {
    view ??= shownNow();
    return view;
  }
  function entry(action3, state2, actions) {
    return {
      id: ++levels,
      action: action3,
      ...actions === void 0 ? {} : { actions },
      state: state2,
      filter: "",
      values: /* @__PURE__ */ new Map(),
      tried: /* @__PURE__ */ new Set(),
      ticks: /* @__PURE__ */ new Map()
    };
  }
  function place(state2, action3, replacing) {
    const next = entry(action3, state2);
    if (replacing === void 0) stack.push(next);
    else stack.splice(stack.indexOf(replacing), 1, next);
    changed();
    return next;
  }
  function end(ran) {
    if (ended) return;
    ended = true;
    stack.length = 0;
    changed();
    listeners.clear();
    parts.closed(ran);
  }
  function finish(batch2, action3) {
    if (batch2.length === 0) {
      end();
      return Promise.resolve();
    }
    return closing(parts.run(batch2, action3));
  }
  function closing(ran) {
    ran.catch(() => void 0);
    end(ran);
    return ran;
  }
  function settle2(given, action3, what, replacing) {
    let value2;
    try {
      value2 = given();
    } catch (error) {
      place(failure(action3, what, error), action3, replacing);
      return Promise.resolve();
    }
    if (!isThenable(value2)) return outcome(value2, action3, what, replacing);
    const loading = place({ kind: "loading" }, action3, replacing);
    const current2 = () => !ended && stack.at(-1) === loading;
    return Promise.resolve(value2).then(
      (resolved) => current2() ? outcome(resolved, action3, what, loading) : void 0,
      (error) => {
        if (current2()) place(failure(action3, what, error), action3, loading);
      }
    );
  }
  function outcome(value2, action3, what, replacing) {
    if (what === "quick" && value2 === void 0) {
      if (action3.advanced !== void 0) return advanced(action3, {});
      place(failure(action3, what, new TypeError(NO_LEVEL)), action3, replacing);
      return Promise.resolve();
    }
    if (what !== "quick" && isBatch2(value2)) return finish(value2, action3);
    const checked4 = what === "submit" ? void 0 : checkedLevel(value2);
    if (checked4 !== void 0 && "level" in checked4) {
      place({ kind: "level", level: checked4.level }, action3, replacing);
      return Promise.resolve();
    }
    place(failure(action3, what, new TypeError(checked4?.why ?? GAVE[what])), action3, replacing);
    return Promise.resolve();
  }
  function failure(action3, what, error) {
    log.error(new Error(`${SUBJECTS[what]} "${idText(action3)}" failed: ${errorMessage(error)}`, { cause: error }));
    return { kind: "error", message: errorMessage(error) };
  }
  function shownNow() {
    const current2 = stack.at(-1);
    const back = stack.length > 1;
    if (current2 === void 0) return { level: { id: 0, label: MENU, advanced: false, back: false, loading: false, rows: [] }, rows: [] };
    const { id: id2, state: state2 } = current2;
    const label = current2.action?.label ?? MENU;
    if (state2.kind === "loading") return { level: { id: id2, label, advanced: false, back, loading: true, rows: [] }, rows: [] };
    if (state2.kind === "error") {
      return { level: { id: id2, label, advanced: false, back, loading: false, error: state2.message, rows: [] }, rows: [] };
    }
    const { title, filter } = state2.level;
    const rows = filtered(state2.level, filter === true ? folded(current2.filter.trim()) : "");
    return {
      level: {
        id: id2,
        label: title ?? label,
        ...title === void 0 ? {} : { title },
        ...filter === true ? { filter: current2.filter } : {},
        advanced: current2.action?.advanced !== void 0,
        back,
        loading: false,
        rows: rows.map((showing) => shownRow(current2, showing))
      },
      rows
    };
  }
  function shownRow(current2, { row, index, choices }) {
    if (row.kind === "item") {
      const { label, heading, icon, detail, category, checked: checked4 } = row;
      return {
        kind: "item",
        label,
        ...heading === void 0 ? {} : { heading },
        ...icon === void 0 ? {} : { icon },
        ...detail === void 0 ? {} : { detail },
        ...category === void 0 ? {} : { category },
        ...checked4 === void 0 ? {} : { checked: checked4 },
        ...row.advanced !== void 0 && current2.action?.advanced !== void 0 ? { advanced: true } : {}
      };
    }
    if (row.kind === "multi") {
      const ticked2 = ticks(current2, index, row);
      return {
        kind: "multi",
        label: row.label,
        choices: (choices ?? row.choices).map(({ id: id2, label }) => ({ id: id2, label, picked: ticked2.has(id2) }))
      };
    }
    const value2 = current2.values.get(index) ?? row.value ?? "";
    const refusal2 = current2.tried.has(index) ? refused2(current2, row, value2) : void 0;
    return { kind: "text", label: row.label, value: value2, ...refusal2 === void 0 ? {} : { refusal: refusal2 } };
  }
  function refused2(current2, row, value2) {
    if (row.check === void 0) return void 0;
    try {
      const why = row.check(value2);
      return typeof why === "string" && why !== "" ? why : void 0;
    } catch (error) {
      if (current2.action !== void 0) failure(current2.action, "submit", error);
      return errorMessage(error);
    }
  }
  function at(index) {
    const current2 = stack.at(-1);
    if (ended || current2?.state.kind !== "level") return void 0;
    const found = index === void 0 ? void 0 : now().rows[index];
    return found === void 0 ? { current: current2 } : { current: current2, found };
  }
  function enter(action3) {
    if (action3.run !== void 0) return closing(parts.trigger(action3));
    if (action3.quick !== void 0) return settle2(() => action3.quick?.(parts.board(), parts.target, parts.core()), action3, "quick");
    return advanced(action3, {});
  }
  function advanced(action3, opened) {
    let resolve = () => void 0;
    let reject = () => void 0;
    const ran = closing(
      new Promise((resolved, rejected) => {
        resolve = resolved;
        reject = rejected;
      })
    );
    parts.advanced(action3, opened).then(resolve, reject);
    return ran;
  }
  function openAdvanced(index) {
    const shown2 = at(index);
    if (shown2 === void 0) return Promise.resolve();
    const { current: current2, found } = shown2;
    const { action: action3, state: state2 } = current2;
    if (action3?.advanced === void 0 || state2.kind !== "level") return Promise.resolve();
    let picked = state2.level.picked;
    if (index !== void 0) {
      const row = found?.row;
      if (row?.kind !== "item" || row.advanced === void 0) return Promise.resolve();
      picked = row.advanced;
    }
    if (!parts.applies(action3)) {
      end();
      return Promise.resolve();
    }
    return advanced(action3, {
      ...picked === void 0 ? {} : { picked },
      ...state2.level.filter === true ? { filter: current2.filter } : {}
    });
  }
  function submit(current2, row, index, action3) {
    const value2 = current2.values.get(index) ?? row.value ?? "";
    current2.tried.add(index);
    if (refused2(current2, row, value2) !== void 0) {
      changed();
      return Promise.resolve();
    }
    return settle2(() => row.submit(value2), action3, "submit");
  }
  function applied(current2) {
    const { action: action3, state: state2 } = current2;
    if (action3 === void 0 || state2.kind !== "level") return [];
    return state2.level.rows.flatMap((row, index) => {
      if (row.kind !== "multi" || !current2.ticks.has(index)) return [];
      const ticked2 = ticks(current2, index, row);
      const before = row.choices.filter((choice) => choice.picked).map(({ id: id2 }) => id2);
      const picked = row.choices.filter((choice) => ticked2.has(choice.id)).map(({ id: id2 }) => id2);
      if (picked.length === before.length && picked.every((id2, i) => id2 === before[i])) return [];
      try {
        const batch2 = row.apply(picked);
        if (!isBatch2(batch2)) throw new TypeError(NO_BATCH);
        return batch2;
      } catch (error) {
        parts.failed(action3, new Error(`${SUBJECTS.submit} "${idText(action3)}" failed: ${errorMessage(error)}`, { cause: error }));
        return [];
      }
    });
  }
  function pick2(index) {
    const shown2 = at(index);
    if (shown2 === void 0) return Promise.resolve();
    const { current: current2, found } = shown2;
    if (index === void 0) {
      const rows = now().rows;
      const first = rows.findIndex(({ row: row3 }) => row3.kind !== "text");
      const row2 = rows[first];
      if (row2?.row.kind === "multi") {
        const choice = (row2.choices ?? row2.row.choices)[0];
        if (choice !== void 0) tick(first, choice.id);
        return Promise.resolve();
      }
      return row2 === void 0 ? Promise.resolve() : pick2(first);
    }
    if (found === void 0) return Promise.resolve();
    const action3 = current2.actions?.[found.index];
    if (action3 !== void 0) {
      if (parts.applies(action3)) return enter(action3);
      end();
      return Promise.resolve();
    }
    const { row } = found;
    if (current2.action === void 0) return Promise.resolve();
    if (row.kind === "item") return settle2(() => row.pick(), current2.action, "pick");
    if (row.kind === "text") return submit(current2, row, found.index, current2.action);
    return Promise.resolve();
  }
  function tick(index, choice) {
    const shown2 = at(index);
    const row = shown2?.found?.row;
    if (shown2?.found === void 0 || row?.kind !== "multi" || !row.choices.some(({ id: id2 }) => id2 === choice)) return;
    const { current: current2, found } = shown2;
    const ticked2 = new Set(ticks(current2, found.index, row));
    if (ticked2.has(choice)) ticked2.delete(choice);
    else ticked2.add(choice);
    current2.ticks.set(found.index, ticked2);
    changed();
  }
  if ("actions" in start3) {
    const board = parts.board();
    const actions = inMenuOrder(start3.actions);
    stack.push(
      entry(void 0, { kind: "level", level: { rows: actions.map((action3) => actionRow(action3, board, parts.target)) } }, actions)
    );
  } else {
    void enter(start3.action);
  }
  return {
    get: () => now().level,
    subscribe(fn) {
      if (ended) return () => void 0;
      const wrapped = () => {
        fn();
      };
      listeners.add(wrapped);
      return () => {
        listeners.delete(wrapped);
      };
    },
    closed: () => ended,
    pick: pick2,
    openAdvanced,
    tick,
    type(value2, index) {
      const shown2 = at(index);
      if (shown2 === void 0) return;
      const { current: current2, found } = shown2;
      if (index === void 0) {
        if (current2.state.kind !== "level" || current2.state.level.filter !== true || current2.filter === value2) return;
        current2.filter = value2;
        changed();
        return;
      }
      if (found?.row.kind !== "text") return;
      current2.values.set(found.index, value2);
      changed();
    },
    escape() {
      if (ended) return;
      if (stack.length > 1) {
        stack.pop();
        changed();
        return;
      }
      end();
    },
    close() {
      const current2 = stack.at(-1);
      if (ended || current2 === void 0) return Promise.resolve();
      const batch2 = applied(current2);
      if (current2.action !== void 0) return finish(batch2, current2.action);
      end();
      return Promise.resolve();
    },
    drop() {
      end();
    }
  };
}
function ticks(current2, index, row) {
  return current2.ticks.get(index) ?? new Set(row.choices.filter((choice) => choice.picked).map(({ id: id2 }) => id2));
}
function filtered(level, query) {
  return level.rows.flatMap((row, index) => {
    if (query === "" || row.kind === "text") return [{ row, index }];
    if (row.kind === "item") return [row.label, row.detail ?? ""].some((text) => folded(text).includes(query)) ? [{ row, index }] : [];
    if (folded(row.label).includes(query)) return [{ row, index }];
    const choices = row.choices.filter((choice) => folded(choice.label).includes(query));
    return choices.length === 0 ? [] : [{ row, index, choices }];
  });
}
function actionRow(action3, board, target2) {
  let detail;
  try {
    const given = action3.detail?.(board, target2);
    if (typeof given === "string" && given !== "") detail = given;
  } catch (error) {
    log.error(new Error(`The detail of the board action "${idText(action3)}" failed: ${errorMessage(error)}`, { cause: error }));
  }
  return {
    kind: "item",
    label: action3.label,
    ...action3.icon === void 0 ? {} : { icon: action3.icon },
    ...detail === void 0 ? {} : { detail },
    category: action3.category,
    pick: () => []
  };
}
function levelItem(label, level) {
  return { kind: "item", label, pick: () => level };
}
function nameRow(value2, submit) {
  return {
    kind: "text",
    label: "Name",
    value: value2,
    check: (given) => given.trim() === "" ? "A name cannot be empty." : void 0,
    submit: (given) => submit(given.trim())
  };
}
function isBatch2(value2) {
  return Array.isArray(value2) && value2.every((call2) => isObject(call2) && isIdRecord(call2.id));
}
var LEVEL_PROPERTIES = [
  ["title", "string", true],
  ["filter", "boolean", true]
];
var ROW_PROPERTIES = {
  item: [
    ["heading", "string", true],
    ["icon", "string", true],
    ["detail", "string", true],
    ["category", "string", true],
    ["checked", "boolean", true],
    ["pick", "function", false]
  ],
  multi: [["apply", "function", false]],
  text: [
    ["value", "string", true],
    ["check", "function", true],
    ["submit", "function", false]
  ]
};
var CHOICE_PROPERTIES = [
  ["id", "string", false],
  ["label", "string", false],
  ["picked", "boolean", false]
];
function checkedLevel(value2) {
  if (!isObject(value2) || !Array.isArray(value2.rows)) return void 0;
  const rows = value2.rows;
  const why = propertiesFailure(value2, LEVEL_PROPERTIES) ?? rows.map(rowFailure).find((found) => found !== void 0);
  return why === void 0 ? { level: value2 } : { why: `In the level that it gave, ${why}.` };
}
function rowFailure(row, index) {
  if (!isObject(row)) return `${numbered("row", index)} is not an object`;
  const at = numbered("row", index, row.label);
  if (typeof row.label !== "string") return `the property label of ${at} is not a string`;
  if (row.label === "") return `the property label of ${at} is empty`;
  const properties = typeof row.kind === "string" ? own(ROW_PROPERTIES, row.kind) : void 0;
  if (properties === void 0) return `the property kind of ${at} is not one of ${quoted(Object.keys(ROW_PROPERTIES))}`;
  return propertiesFailure(row, properties, at) ?? (row.kind === "multi" ? choicesFailure(row.choices, at) : void 0);
}
function choicesFailure(choices, multi) {
  if (!Array.isArray(choices)) return `the property choices of ${multi} is not an array`;
  return choices.map(
    (choice, index) => isObject(choice) ? propertiesFailure(choice, CHOICE_PROPERTIES, `${numbered("choice", index, choice.label)} of ${multi}`) : `${numbered("choice", index)} of ${multi} is not an object`
  ).find((found) => found !== void 0);
}
function propertiesFailure(object2, properties, of) {
  const failed3 = properties.find(([name3, type2, optional3]) => typeof object2[name3] !== type2 && !(optional3 && object2[name3] === void 0));
  if (failed3 === void 0) return void 0;
  const [name2, type] = failed3;
  return `the property ${name2}${of === void 0 ? "" : ` of ${of}`} is not a ${type}`;
}
function numbered(what, index, label) {
  const at = `${what} ${String(index + 1)}`;
  return typeof label === "string" && label !== "" ? `${at} ("${label}")` : at;
}
function isThenable(value2) {
  return (typeof value2 === "object" || typeof value2 === "function") && value2 !== null && typeof value2.then === "function";
}
function folded(text) {
  return text.normalize("NFD").replace(/\p{Diacritic}/gu, "").toLocaleLowerCase();
}

// srcts/actions/advanced.ts
var DIALOG = /* @__PURE__ */ Symbol("core's dialog");
var FRONTEND = /* @__PURE__ */ Symbol("the frontend's place");
function createAdvanced(parts) {
  const { store } = parts;
  const places = /* @__PURE__ */ new Map();
  if (parts.signal !== void 0) {
    onAbort(parts.signal, () => {
      for (const shown2 of [...places.values()]) close(shown2);
    });
  }
  function render2(el, action3, target2, given, finish, left2) {
    const module = action3.advanced;
    const controller = new AbortController();
    const { signal: signal5 } = controller;
    let cleanup;
    let pending = false;
    const gone = () => !signal5.aborted && !pending && !held4(target2);
    const offStore = store.subscribe(() => {
      if (gone()) left2();
    });
    const end2 = () => {
      if (signal5.aborted) return;
      controller.abort();
      offStore();
      offBoard();
      if (cleanup !== void 0) attempt(cleanup);
      el.replaceChildren();
    };
    const offBoard = parts.signal === void 0 ? () => void 0 : onAbort(parts.signal, end2);
    const done = (calls, opts) => {
      if (signal5.aborted) {
        return Promise.reject(new Error(`The advanced action of the board action "${idText(action3)}" has ended, so its done() runs nothing.`));
      }
      if (pending) {
        return Promise.reject(new Error(`The advanced action of the board action "${idText(action3)}" runs a done() already.`));
      }
      let notifier;
      try {
        notifier = givenNotifier(opts, "done()");
      } catch (error) {
        return Promise.reject(asError(error));
      }
      const batch2 = calls;
      if (batch2 !== void 0 && !isBatch2(batch2)) {
        return Promise.reject(
          new TypeError(
            `The done() of the advanced action of the board action "${idText(action3)}" takes a batch of commands, as [{ id: core.id("blockr.core", "remove_block"), args: { id: "a" } }], or none.`
          )
        );
      }
      pending = true;
      return finish(batch2, notifier).finally(() => {
        pending = false;
        if (gone()) left2();
      });
    };
    const took = (rendered) => {
      if (typeof rendered !== "function") return;
      if (signal5.aborted) attempt(rendered);
      else cleanup = rendered;
    };
    if (module !== void 0) {
      let rendered;
      try {
        rendered = module.render({ el, core: parts.core(), target: target2, ...given, signal: signal5, done });
      } catch (error) {
        failed3(action3, error);
        return end2;
      }
      if (isThenable2(rendered)) {
        Promise.resolve(rendered).then(took, (error) => {
          if (!signal5.aborted) failed3(action3, error);
        });
      } else {
        took(rendered);
      }
    }
    return end2;
  }
  function failed3(action3, error) {
    const why = new Error(`The advanced action of the board action "${idText(action3)}" failed in render(): ${errorMessage(error)}`, { cause: error });
    log.error(why);
    const plugin = parts.classOf(action3);
    parts.raise(
      coreNotification("module_failed", "error", why.message, plugin === void 0 ? {} : { module: sourceModule({ plugin }, plugin.package) })
    );
  }
  function held4(target2) {
    if (!store.hasBoard()) return false;
    if ("board" in target2) return true;
    const board = store.board();
    const plugins2 = parts.core().plugins.appPlugins();
    const objects = "selection" in target2 ? target2.selection : ["input" in target2 ? { block: target2.block } : target2];
    return objects.every((object2) => holdsObject(board, object2, plugins2));
  }
  function mountIn(shown2, el) {
    if (!isElement(el)) {
      throw new TypeError("The `el` of mount() is the element in which core renders the advanced action.");
    }
    const mounting = {};
    shown2.latest = mounting;
    let unmount;
    let stopped = false;
    queueMicrotask(() => {
      if (shown2.closed || shown2.latest !== mounting) return;
      const before = shown2.unmount;
      shown2.unmount = void 0;
      before?.();
      if (stopped) return;
      if (!held4(shown2.target)) {
        end(shown2);
        return;
      }
      const { picked, filter } = shown2.opening;
      const given = { ...picked === void 0 ? {} : { picked }, ...filter === void 0 ? {} : { filter } };
      unmount = render2(
        el,
        shown2.action,
        shown2.target,
        given,
        (calls, notifier) => finishShown(shown2, calls, notifier),
        () => {
          end(shown2);
        }
      );
      shown2.unmount = unmount;
    });
    return () => {
      stopped = true;
      queueMicrotask(() => {
        if (unmount === void 0) return;
        if (shown2.unmount === unmount) shown2.unmount = void 0;
        unmount();
      });
    };
  }
  async function finishShown(shown2, calls, notifier) {
    if (calls !== void 0 && calls.length > 0) {
      const { opening: opening2 } = shown2;
      await parts.run(calls, {
        ...opening2.call === void 0 ? {} : { call: opening2.call },
        extend: opening2.extend,
        notifier: notifier ?? opening2.notifier
      });
    }
    end(shown2);
  }
  function end(shown2) {
    if (shown2.closed) return;
    close(shown2);
    attempt(shown2.ended);
  }
  function close(shown2) {
    if (shown2.closed) return;
    shown2.closed = true;
    const { unmount } = shown2;
    shown2.unmount = void 0;
    unmount?.();
    shown2.settle();
    if (places.get(shown2.key) === shown2) places.delete(shown2.key);
  }
  function showIn(shown2, args) {
    const { action: action3, place } = shown2;
    const at = { el: shown2.opening.el, id: interned(action3.package, action3.id), ...parts.signal === void 0 ? {} : { signal: parts.signal } };
    if (place === DIALOG) return parts.dialog(args, at);
    let returned;
    try {
      returned = place(args);
    } catch (error) {
      log.error(
        new Error(`The place that was to show the advanced action of the board action "${idText(action3)}" failed, so core's dialog shows it: ${errorMessage(error)}`, {
          cause: error
        })
      );
      if (places.get(shown2.key) === shown2) places.delete(shown2.key);
      shown2.place = DIALOG;
      shown2.key = DIALOG;
      replace(shown2);
      return parts.dialog(args, at);
    }
    if (typeof returned === "function") return returned;
    log.error(`The place that shows the advanced action of the board action "${idText(action3)}" returned no function, which core calls once done() ends it.`);
    return () => void 0;
  }
  function replace(shown2) {
    const before = places.get(shown2.key);
    if (before !== void 0) {
      if (before.place === DIALOG) attempt(before.ended);
      close(before);
    }
    places.set(shown2.key, shown2);
  }
  return {
    open(action3, target2, opening2) {
      if (parts.signal?.aborted === true || action3.advanced === void 0) return Promise.resolve();
      return new Promise((resolve) => {
        const caller = opening2.place;
        const frontend = caller === void 0 ? parts.frontend() : void 0;
        const place = caller?.show ?? frontend ?? DIALOG;
        const key = caller !== void 0 ? caller.key : frontend !== void 0 ? FRONTEND : DIALOG;
        const shown2 = {
          action: action3,
          target: target2,
          opening: opening2,
          place,
          key,
          unmount: void 0,
          latest: void 0,
          closed: false,
          ended: () => void 0,
          settle: resolve
        };
        replace(shown2);
        const args = Object.freeze({
          title: action3.label,
          target: target2,
          mount: (el) => mountIn(shown2, el),
          // The call close() ends the advanced action at once.
          // Core unmounts the advanced action once the work in which the
          // place called close() is done.
          // Core queues the unmount before the promise of open() resolves, so
          // that what waits for the promise finds the advanced action
          // unmounted.
          close: () => {
            const { unmount } = shown2;
            shown2.unmount = void 0;
            if (unmount !== void 0) queueMicrotask(unmount);
            close(shown2);
          }
        });
        shown2.ended = showIn(shown2, args);
      });
    },
    mount(el, action3, target2, picked) {
      if (parts.signal?.aborted === true || !held4(target2) || !parts.applies(action3, target2)) return () => void 0;
      const given = picked === void 0 ? {} : { picked };
      let stopped = false;
      let current2;
      const stop = () => {
        stopped = true;
        current2?.();
        current2 = void 0;
      };
      const again = () => {
        current2?.();
        current2 = void 0;
        if (stopped || parts.signal?.aborted === true) return;
        if (!held4(target2)) {
          stop();
          return;
        }
        current2 = render2(el, action3, target2, given, finish, stop);
      };
      const finish = async (calls, notifier) => {
        if (calls !== void 0 && calls.length > 0) {
          await parts.run(calls, notifier === void 0 ? {} : { notifier });
        }
        again();
      };
      queueMicrotask(again);
      return () => {
        stopped = true;
        queueMicrotask(stop);
      };
    }
  };
}
var showDialog = (args, at) => {
  const doc = at.el.ownerDocument;
  const host = doc.createElement("div");
  doc.body.append(host);
  let open = true;
  let unmount;
  const offAbort = at.signal === void 0 ? () => void 0 : onAbort(at.signal, hide);
  function hide() {
    if (!open) return;
    open = false;
    offAbort();
    if (unmount !== void 0) attempt(unmount);
    host.remove();
    args.close();
    const active = doc.activeElement;
    if ((active === null || active === doc.body) && at.el.isConnected) at.el.focus({ preventScroll: true });
  }
  Promise.resolve().then(() => (init_dialog(), dialog_exports)).then(
    ({ drawDialog: drawDialog2 }) => {
      if (open) unmount = drawDialog2(host, args, hide);
    },
    (error) => {
      log.error(new Error(`Core's dialog failed to load, so it does not show the advanced action of the board action "${idText(at.id)}": ${errorMessage(error)}`, { cause: error }));
      hide();
    }
  );
  return () => {
    hide();
  };
};
function isThenable2(value2) {
  return (typeof value2 === "object" || typeof value2 === "function") && value2 !== null && typeof value2.then === "function";
}

// srcts/actions/core.ts
init_commands2();
init_internal();

// srcts/actions/add.ts
init_commands2();
init_internal();

// srcts/actions/icons.ts
init_icons();
var BLOCK = iconMarkup(Box);
var LINK = iconMarkup(Link);
var STACK = iconMarkup(Layers);
var TRASH = iconMarkup(Trash);
function swatch(color2) {
  const fill = color2 === null ? 'fill="none" stroke="currentColor" stroke-width="1.25"' : `fill="${escaped(color2)}"`;
  return `<svg width="14" height="14" viewBox="0 0 16 16" aria-hidden="true"><rect x="2.5" y="2.5" width="11" height="11" rx="3" ${fill}/></svg>`;
}
function escaped(color2) {
  return color2.replace(/[&<>"']/g, (char) => `&#${String(char.charCodeAt(0))};`);
}

// srcts/actions/add.ts
init_targets();
function addingBoardActions(registry) {
  const adds = (taking2) => [...registry().values()].some((entry) => !taking2 || hasInput(entry));
  return [
    {
      id: "add_block_action",
      label: "Add block",
      icon: BLOCK,
      on: ["board"],
      category: "add",
      offers: (_board, _target, lock) => !lock.board && adds(false),
      quick: (_board, _target, core) => classLevel(core, false, (entry, block) => [addBlockCall(entry, block)]),
      advanced: pickerModule(() => ({ kind: "add" })),
      role: "add_block_role"
    },
    {
      id: "append_block_action",
      label: "Append block",
      icon: BLOCK,
      on: ["block"],
      category: "add",
      offers: (board, target2, lock) => !lock.board && heldBlock(board, target2) !== void 0 && adds(true),
      quick: (_board, target2, core) => classLevel(core, true, (entry, block, board) => {
        const from = heldBlock(board, target2);
        return from === void 0 ? [] : [addBlockCall(entry, block), addLinkCall(from, block, newBlockInput(entry))];
      }),
      advanced: pickerModule((target2) => "block" in target2 ? { kind: "after", from: target2.block } : void 0),
      role: "append_block_role"
    },
    {
      id: "prepend_block_action",
      label: "Prepend block",
      icon: BLOCK,
      on: ["block", "input"],
      category: "add",
      offers: (board, target2, lock) => !lock.board && freeInputOf(board, registry(), target2) !== void 0 && adds(false),
      quick: (_board, target2, core) => classLevel(core, false, (entry, block, board) => {
        const to = heldBlock(board, target2);
        const input2 = inputOf(target2) ?? freeInputOf(board, core.blockRegistry(), target2);
        return to === void 0 ? [] : [addBlockCall(entry, block), addLinkCall(block, to, input2)];
      }),
      advanced: pickerModule((target2) => {
        if (!("block" in target2)) return void 0;
        const input2 = inputOf(target2);
        return { kind: "before", to: target2.block, ...input2 === void 0 ? {} : { input: input2 } };
      }),
      role: "prepend_block_role"
    },
    {
      id: "insert_block_action",
      label: "Insert block",
      icon: BLOCK,
      on: ["link"],
      category: "add",
      offers: (board, target2, lock) => !lock.board && "link" in target2 && Object.hasOwn(board.links, target2.link) && adds(true),
      quick: (_board, target2, core) => classLevel(core, true, (entry, block, board) => {
        const id2 = "link" in target2 ? target2.link : void 0;
        const link = id2 === void 0 ? void 0 : own(board.links, id2);
        return id2 === void 0 || link === void 0 ? [] : [
          addBlockCall(entry, block),
          addLinkCall(link.from, block, newBlockInput(entry)),
          { id: interned(CORE2, "change_link"), args: { id: id2, from: block } }
        ];
      }),
      advanced: pickerModule((target2) => "link" in target2 ? { kind: "on", link: target2.link } : void 0),
      role: "insert_block_role"
    }
  ];
}
function hasInput(entry) {
  return entry.inputs.length > 0;
}
function classLevel(core, taking2, batch2) {
  const registry = core.blockRegistry();
  return {
    filter: true,
    rows: blockClasses(registry, (entry) => !taking2 || hasInput(entry)).map((item2) => ({
      kind: "item",
      label: item2.name,
      heading: item2.category,
      ...item2.icon === "" ? {} : { icon: item2.icon },
      ...item2.pkg === null ? {} : { detail: item2.pkg },
      pick() {
        const entry = registry.get(item2.registryId);
        const board = core.store.board();
        if (entry === void 0) return [];
        return batch2(entry, core.mintId((id2) => Object.hasOwn(board.blocks, id2)), board);
      }
    }))
  };
}
function addBlockCall(entry, block) {
  return { id: interned(CORE2, "add_block"), args: { registry_id: { package: entry.package, id: entry.id }, id: block } };
}
function addLinkCall(from, to, input2) {
  return { id: interned(CORE2, "add_link"), args: { from, to, ...input2 === void 0 ? {} : { input: input2 } } };
}
function newBlockInput(entry) {
  return entry.inputs.includes("...") ? "" : entry.inputs[0];
}
function freeInputOf(board, registry, target2) {
  const block = heldBlock(board, target2);
  const free = block === void 0 ? void 0 : freeInputs(board, registry, block);
  const input2 = inputOf(target2);
  if (input2 === void 0) return free?.[0];
  return free?.includes(input2) === true ? input2 : void 0;
}
function pickerModule(mode) {
  const focused = /* @__PURE__ */ new WeakSet();
  return {
    async render({ el, core, target: target2, filter, signal: signal5, done }) {
      const at = mode(target2);
      if (at === void 0) return void 0;
      const autofocus = filter !== void 0 || focused.delete(el);
      const { drawPicker: drawPicker2 } = await Promise.resolve().then(() => (init_picker2(), picker_exports));
      if (signal5.aborted) return void 0;
      return drawPicker2(el, {
        core,
        mode: at,
        ...filter === void 0 ? {} : { filter },
        autofocus,
        done: (calls, opts) => {
          if (el.contains(el.ownerDocument.activeElement)) focused.add(el);
          return done(calls, opts).finally(() => {
            focused.delete(el);
          });
        }
      });
    }
  };
}

// srcts/actions/clipboard.ts
async function copyText(doc, text) {
  const { clipboard } = doc.defaultView?.navigator ?? {};
  if (clipboard === void 0) return copyCommand(doc, text);
  try {
    await clipboard.writeText(text);
    return true;
  } catch {
    return copyCommand(doc, text);
  }
}
function copyCommand(doc, text) {
  const before = doc.activeElement;
  const field = doc.createElement("textarea");
  field.value = text;
  field.setAttribute("readonly", "");
  field.style.cssText = "position: fixed; inset-block-start: 0; opacity: 0;";
  doc.body.append(field);
  field.select();
  try {
    return doc.execCommand("copy");
  } catch {
    return false;
  } finally {
    field.remove();
    if (before instanceof HTMLElement) before.focus({ preventScroll: true });
  }
}

// srcts/actions/links.ts
init_commands2();
init_graph2();
init_internal();
init_targets();
var CREATE_LINK = "add_link_action";
var EDIT_LINK = "edit_link_action";
var ADD_LINK = interned(CORE2, "add_link");
var CHANGE_LINK = interned(CORE2, "change_link");
function createLinkAction(parts) {
  return {
    id: CREATE_LINK,
    label: "Create link",
    icon: LINK,
    on: ["block", "input", "board"],
    category: "add",
    offers(board, target2, lock) {
      if (lock.board) return false;
      const joining2 = joiningOn(board, parts);
      if ("board" in target2) return [...joining2.takers].some((to) => fedBy(joining2, to, true).length > 0);
      const block = heldBlock(board, target2);
      if (block === void 0) return false;
      const input2 = inputOf(target2);
      if (input2 !== void 0) return fedBy(joining2, block, true, input2).length > 0;
      return feeds(joining2, block, true).length > 0 || fedBy(joining2, block, true).length > 0;
    },
    quick(board, target2, core) {
      const block = heldBlock(board, target2);
      if (block === void 0) return void 0;
      const joining2 = joiningOn(board, parts);
      const input2 = inputOf(target2);
      if (input2 !== void 0) {
        const rows2 = fedBy(joining2, block, false, input2).map(
          (from) => ({ ...quickBlock(board, joining2.registry, from), heading: "Take from", pick: () => newLink(core, parts, from, block, input2) })
        );
        return rows2.length === 0 ? void 0 : { filter: true, rows: rows2 };
      }
      const rows = [
        ...feeds(joining2, block).map(
          (to) => ({ ...quickBlock(board, joining2.registry, to), heading: "Send to", pick: () => newLink(core, parts, block, to) })
        ),
        ...fedBy(joining2, block).map(
          (from) => ({ ...quickBlock(board, joining2.registry, from), heading: "Take from", pick: () => newLink(core, parts, from, block) })
        )
      ];
      return rows.length === 0 ? void 0 : { filter: true, rows };
    },
    advanced: loadedModule(async () => (await Promise.resolve().then(() => (init_link_form(), link_form_exports))).createLinkForm),
    role: "add_link_role"
  };
}
function editLinkAction(parts) {
  return {
    id: EDIT_LINK,
    label: "Edit link",
    on: ["link"],
    category: "edit",
    offers: (board, target2, lock) => !lock.board && heldLink(board, target2) !== void 0,
    quick(board, target2) {
      const held4 = heldLink(board, target2);
      if (held4 === void 0) return void 0;
      const [id2, link] = held4;
      const registry = parts.blockRegistry();
      const into = blockName(board, link.to);
      const rows = [];
      const sources = sourceRows(board, registry, parts, id2, link);
      if (sources.length > 0) {
        rows.push(levelItem("Change source\u2026", { title: `Feed ${into} from`, filter: true, rows: sources }));
      }
      if (isVariadicBlock(board, registry, link.to)) {
        rows.push(levelItem("Rename input\u2026", { title: `Rename input of ${into}`, rows: [renameRow(board, id2, link)] }));
      } else {
        const inputs = inputRows(board, registry, parts, id2, link);
        if (inputs.length > 0) rows.push(levelItem("Move to input\u2026", { title: `Move to which input of ${into}?`, rows: inputs }));
      }
      return rows.length === 0 ? void 0 : { rows };
    },
    advanced: loadedModule(async () => (await Promise.resolve().then(() => (init_link_form(), link_form_exports))).editLinkForm),
    role: "edit_link_role"
  };
}
function newLink(core, parts, from, to, input2) {
  const board = core.store.board();
  const adding = (into) => [
    {
      id: ADD_LINK,
      args: { id: core.mintId((id2) => Object.hasOwn(core.store.board().links, id2)), from, to, ...into === void 0 ? {} : { input: into } }
    }
  ];
  if (input2 !== void 0) return adding(input2);
  const free = freeInputs(board, parts.blockRegistry(), to) ?? [];
  if (free.length < 2) return adding();
  return {
    title: `Into which input of ${blockName(board, to)}?`,
    picked: { from, to },
    rows: free.filter((input3) => parts.preflight(ADD_LINK, { from, to, input: input3 })).map((input3) => ({ kind: "item", label: input3, pick: () => adding(input3) }))
  };
}
function joiningOn(board, parts) {
  const registry = parts.blockRegistry();
  return {
    board,
    registry,
    graph: createGraph(board),
    takers: new Set(Object.keys(board.blocks).filter((block) => takesLink(board, registry, block))),
    preflight: parts.preflight
  };
}
function feeds(joining2, block, first = false) {
  const upstream = joining2.graph.withUpstream([block]);
  return passing(
    [...joining2.takers].filter((to) => !upstream.has(to)),
    (to) => joining2.preflight(ADD_LINK, { from: block, to }),
    first
  );
}
function fedBy(joining2, block, first = false, input2) {
  const takes = input2 === void 0 ? joining2.takers.has(block) : freeInputs(joining2.board, joining2.registry, block)?.includes(input2) === true;
  if (!takes) return [];
  const downstream = joining2.graph.withDownstream([block]);
  return passing(
    Object.keys(joining2.board.blocks).filter((from) => !downstream.has(from)),
    (from) => joining2.preflight(ADD_LINK, { from, to: block, ...input2 === void 0 ? {} : { input: input2 } }),
    first
  );
}
function passing(blocks, check2, first) {
  if (!first) return blocks.filter(check2);
  const found = blocks.find(check2);
  return found === void 0 ? [] : [found];
}
function sourceRows(board, registry, parts, id2, link) {
  const downstream = createGraph(board).withDownstream([link.to]);
  return Object.keys(board.blocks).filter((from) => from !== link.from && !downstream.has(from) && parts.preflight(CHANGE_LINK, { id: id2, from })).map((from) => ({ ...quickBlock(board, registry, from), pick: () => [{ id: CHANGE_LINK, args: { id: id2, from } }] }));
}
function inputRows(board, registry, parts, id2, link) {
  return classInputs(board, registry, link.to).filter((input2) => input2 !== link.input && parts.preflight(CHANGE_LINK, { id: id2, input: input2 })).map((input2) => {
    const other = linkFeeding(board, registry, link.to, input2, id2);
    const from = other === void 0 ? void 0 : own(board.links, other)?.from;
    return {
      kind: "item",
      label: input2,
      ...from === void 0 ? {} : { detail: `swaps with ${blockName(board, from)}` },
      pick: () => [{ id: CHANGE_LINK, args: { id: id2, input: input2 } }]
    };
  });
}
function renameRow(board, id2, link) {
  const taken = namesInto(board, link.to, id2);
  return {
    kind: "text",
    label: "Name",
    value: link.input,
    check: (value2) => inputNameError(value2, taken),
    submit(value2) {
      const input2 = value2.trim();
      return input2 === link.input ? [] : [{ id: CHANGE_LINK, args: { id: id2, input: input2 } }];
    }
  };
}
function quickBlock(board, registry, block) {
  const registryId2 = own(board.blocks, block)?.registry_id;
  const icon = registryId2 === void 0 ? void 0 : registry.get(registryId2)?.icon;
  return { kind: "item", label: blockName(board, block), detail: block, ...icon === void 0 || icon === "" ? {} : { icon } };
}
function heldLink(board, target2) {
  if (!("link" in target2)) return void 0;
  const link = own(board.links, target2.link);
  return link === void 0 ? void 0 : [target2.link, link];
}

// srcts/actions/stacks.ts
init_commands2();
init_internal();
init_palette();
init_targets();
var CREATE_STACK = "add_stack_action";
var EDIT_STACK = "edit_stack_action";
var ADD_TO_STACK = "add_to_stack_action";
var MOVE_TO_STACK = "move_to_stack_action";
var REMOVE_FROM_STACK = "remove_from_stack_action";
var ADD_STACK = interned(CORE2, "add_stack");
var CHANGE_STACK = interned(CORE2, "change_stack");
function createStackAction() {
  return {
    id: CREATE_STACK,
    label: "Create stack",
    icon: STACK,
    on: ["block", "selection", "board"],
    category: "add",
    offers: (board, target2, lock) => !lock.board && ("board" in target2 || heldBlocks(board, target2).length > 0),
    quick(board, target2, core) {
      const blocks = heldBlocks(board, target2);
      if (!("board" in target2) && blocks.length === 0) return void 0;
      const rows = [nameRow(suggestedName(Object.values(board.stacks)), (name2) => newStack(core, blocks, name2))];
      return blocks.length === 0 ? { rows } : { title: `New stack of ${blocksLabel(board, blocks)}`, rows };
    },
    advanced: loadedModule(async () => (await Promise.resolve().then(() => (init_stack_form(), stack_form_exports))).createStackForm),
    role: "add_stack_role"
  };
}
function editStackAction() {
  return {
    id: EDIT_STACK,
    label: "Edit stack",
    on: ["stack"],
    category: "edit",
    offers: (board, target2, lock) => !lock.board && heldStack(board, target2) !== void 0,
    quick(board, target2) {
      const held4 = heldStack(board, target2);
      if (held4 === void 0) return void 0;
      const [id2, stack] = held4;
      return {
        rows: [
          levelItem("Colour\u2026", { title: `Colour of ${stack.name}`, rows: colourRows(board, id2, stack) }),
          levelItem("Blocks\u2026", { title: `Blocks in ${stack.name}`, filter: true, rows: [blocksRow(board, id2, stack)] })
        ]
      };
    },
    advanced: loadedModule(async () => (await Promise.resolve().then(() => (init_stack_form(), stack_form_exports))).editStackForm),
    role: "edit_stack_role"
  };
}
function addToStackAction() {
  return {
    id: ADD_TO_STACK,
    label: "Add to stack",
    icon: STACK,
    on: ["block", "selection"],
    category: "edit",
    offers: (board, target2, lock) => !lock.board && joining(board, target2, false) !== void 0,
    quick: (board, target2) => joinLevel(board, target2, false),
    role: "add_to_stack_role"
  };
}
function moveToStackAction() {
  return {
    id: MOVE_TO_STACK,
    label: "Move to stack",
    icon: STACK,
    on: ["block", "selection"],
    category: "edit",
    offers: (board, target2, lock) => !lock.board && joining(board, target2, true) !== void 0,
    quick: (board, target2) => joinLevel(board, target2, true),
    role: "move_to_stack_role"
  };
}
function removeFromStackAction() {
  return {
    id: REMOVE_FROM_STACK,
    label: "Remove from stack",
    on: ["block", "selection"],
    category: "edit",
    offers: (board, target2, lock) => !lock.board && leaving(board, heldBlocks(board, target2)).length > 0,
    run: (board, target2) => leaving(board, heldBlocks(board, target2)),
    role: "remove_from_stack_role"
  };
}
function newStack(core, blocks, name2) {
  return [
    {
      id: ADD_STACK,
      args: {
        id: core.mintId((id2) => Object.hasOwn(core.store.board().stacks, id2)),
        name: name2,
        color: suggestedColor(Object.values(core.store.board().stacks)),
        blocks
      }
    }
  ];
}
function joining(board, target2, stacked) {
  const blocks = heldBlocks(board, target2);
  const holds2 = (stack) => blocks.some((block) => stack.blocks.includes(block));
  const all = Object.entries(board.stacks);
  if (blocks.length === 0 || all.some(([, stack]) => holds2(stack)) !== stacked) return void 0;
  const stacks = all.filter(([, stack]) => blocks.some((block) => !stack.blocks.includes(block)));
  return stacks.length === 0 ? void 0 : { blocks, stacks };
}
function joinLevel(board, target2, stacked) {
  const joined = joining(board, target2, stacked);
  if (joined === void 0) return void 0;
  const { blocks, stacks } = joined;
  return {
    title: `${stacked ? "Move" : "Add"} ${blocksLabel(board, blocks)} to`,
    rows: stacks.map(
      ([id2, stack]) => ({
        kind: "item",
        label: stack.name,
        icon: swatch(stack.color),
        detail: count2(stack.blocks.length),
        pick: () => [{ id: CHANGE_STACK, args: { id: id2, blocks: [...stack.blocks, ...blocks.filter((block) => !stack.blocks.includes(block))] } }]
      })
    )
  };
}
function leaving(board, blocks) {
  return Object.entries(board.stacks).filter(([, stack]) => stack.blocks.some((block) => blocks.includes(block))).map(([id2, stack]) => ({ id: CHANGE_STACK, args: { id: id2, blocks: stack.blocks.filter((block) => !blocks.includes(block)) } }));
}
function colourRows(board, id2, stack) {
  const used = new Set(
    Object.entries(board.stacks).filter(([other]) => other !== id2).map(([, other]) => other.color?.toLowerCase())
  );
  const current2 = stack.color?.toLowerCase();
  return [
    { kind: "item", label: "Current", icon: swatch(stack.color), detail: stack.color === null ? "None" : stack.color.toUpperCase(), pick: () => [] },
    ...PALETTE.filter((color2) => color2 !== current2 && !used.has(color2)).map(
      (color2) => ({
        kind: "item",
        label: color2.toUpperCase(),
        icon: swatch(color2),
        pick: () => [{ id: CHANGE_STACK, args: { id: id2, color: color2 } }]
      })
    )
  ];
}
function blocksRow(board, id2, stack) {
  const stacked = new Set(Object.values(board.stacks).flatMap((other) => other.blocks));
  const members = stack.blocks.filter((block) => Object.hasOwn(board.blocks, block));
  const free = Object.keys(board.blocks).filter((block) => !stacked.has(block));
  return {
    kind: "multi",
    label: "Blocks",
    choices: [
      ...members.map((block) => ({ id: block, label: blockName(board, block), picked: true })),
      ...free.map((block) => ({ id: block, label: blockName(board, block), picked: false }))
    ],
    apply: (picked) => [{ id: CHANGE_STACK, args: { id: id2, blocks: [...picked] } }]
  };
}
function count2(blocks) {
  return blocks === 1 ? "1 block" : `${String(blocks)} blocks`;
}
function blocksLabel(board, blocks) {
  const [only] = blocks;
  return blocks.length === 1 && only !== void 0 ? blockName(board, only) : count2(blocks.length);
}
function heldStack(board, target2) {
  if (!("stack" in target2)) return void 0;
  const stack = own(board.stacks, target2.stack);
  return stack === void 0 ? void 0 : [target2.stack, stack];
}

// srcts/actions/core.ts
init_targets();
function coreBoardActions(parts) {
  const { raise } = parts;
  return [
    ...addingBoardActions(parts.blockRegistry),
    createLinkAction(parts),
    createStackAction(),
    {
      id: "rename_action",
      label: "Rename",
      on: ["block", "stack"],
      category: "edit",
      offers: (board, target2, lock) => !lock.board && named2(board, target2) !== void 0,
      quick(board, target2) {
        const object2 = named2(board, target2);
        if (object2 === void 0) return void 0;
        return {
          rows: [nameRow(object2.name, (name2) => name2 === object2.name ? [] : [{ id: object2.command, args: { id: object2.id, name: name2 } }])]
        };
      },
      role: "rename_role"
    },
    editLinkAction(parts),
    {
      id: "edit_inputs_action",
      label: "Edit inputs",
      on: ["block"],
      category: "edit",
      offers(board, target2, lock) {
        const block = blockOf(target2);
        return !lock.board && block !== void 0 && classInputs(board, parts.blockRegistry(), block).length > 0;
      },
      advanced: loadedModule(async () => (await Promise.resolve().then(() => (init_inputs(), inputs_exports))).editInputs),
      role: "edit_inputs_role"
    },
    editStackAction(),
    addToStackAction(),
    moveToStackAction(),
    removeFromStackAction(),
    {
      id: "copy_block_id_action",
      label: "Copy block ID",
      detail: (_board, target2) => blockOf(target2),
      on: ["block"],
      category: "clipboard",
      offers: (board, target2) => heldBlock(board, target2) !== void 0,
      async run(_board, target2) {
        const block = blockOf(target2);
        if (block === void 0) return void 0;
        if (!await copyText(document, block)) {
          raise(
            coreNotification("copy_failed", "error", `The browser did not let core copy the block ID "${block}".`, {
              about: { block }
            })
          );
        }
        return void 0;
      }
    },
    {
      id: "remove_block_action",
      label: "Remove block",
      icon: TRASH,
      on: ["block"],
      category: "remove",
      offers: (board, target2, lock) => !lock.board && heldBlock(board, target2) !== void 0,
      run: (_board, target2) => removing(interned(CORE2, "remove_block"), blockOf(target2)),
      role: "remove_block_role"
    },
    {
      id: "remove_link_action",
      label: "Remove link",
      icon: TRASH,
      on: ["link"],
      category: "remove",
      offers: (board, target2, lock) => !lock.board && "link" in target2 && Object.hasOwn(board.links, target2.link),
      run: (_board, target2) => removing(interned(CORE2, "remove_link"), "link" in target2 ? target2.link : void 0),
      role: "remove_link_role"
    },
    {
      id: "remove_stack_action",
      label: "Remove stack",
      icon: TRASH,
      on: ["stack"],
      category: "remove",
      offers: (board, target2, lock) => !lock.board && "stack" in target2 && Object.hasOwn(board.stacks, target2.stack),
      run: (_board, target2) => removing(interned(CORE2, "remove_stack"), "stack" in target2 ? target2.stack : void 0),
      role: "remove_stack_role"
    },
    {
      id: "remove_selected_action",
      label: "Remove",
      icon: TRASH,
      on: ["selection"],
      category: "remove",
      offers: (board, target2, lock) => !lock.board && removals(board, target2).length > 0,
      run: (board, target2) => removals(board, target2),
      role: "remove_selected_role"
    }
  ];
}
function named2(board, target2) {
  if ("block" in target2) {
    const block = own(board.blocks, target2.block);
    return block === void 0 ? void 0 : { id: target2.block, name: block.name, command: interned(CORE2, "change_block") };
  }
  if ("stack" in target2) {
    const stack = own(board.stacks, target2.stack);
    return stack === void 0 ? void 0 : { id: target2.stack, name: stack.name, command: interned(CORE2, "change_stack") };
  }
  return void 0;
}
function removing(command2, id2) {
  return id2 === void 0 ? void 0 : [{ id: command2, args: { id: id2 } }];
}
function removals(board, target2) {
  if (!("selection" in target2)) return [];
  const removing2 = (kind) => held2(board, target2, kind).map((id2) => ({ id: interned(CORE2, `remove_${kind}`), args: { id: id2 } }));
  return [...removing2("link"), ...removing2("block"), ...removing2("stack")];
}

// srcts/actions/roles.ts
init_internal();
init_targets();
var CORE_ROLES = [
  // Adds a block on its own.
  { id: "add_block_role", on: ["board"], default: "add_block_action", advanced: true },
  // Adds a block that takes the result of the block, through a link from it.
  { id: "append_block_role", on: ["block"], default: "append_block_action" },
  // Adds a block that feeds the block, through a link into one of its inputs,
  // or on an input, into that input. On the next place of a variadic block,
  // the link goes into that block, as on the block, under any name or none and
  // at any place among its links.
  { id: "prepend_block_role", on: ["block", "input"], default: "prepend_block_action" },
  // Adds a block on the link, which then comes from the new block, while a
  // new link feeds the new block from the block that the link came from.
  { id: "insert_block_role", on: ["link"], default: "insert_block_action" },
  // Adds a link that starts or ends at the block, or any link on the board.
  // On an input, the link goes into that input. On the next place of a
  // variadic block, it goes into that block, under any name or none and at
  // any place among its links.
  { id: "add_link_role", on: ["block", "input", "board"], default: "add_link_action", advanced: true },
  // Adds a stack of exactly the blocks that the target holds, or of any
  // blocks on the board.
  { id: "add_stack_role", on: ["block", "selection", "board"], default: "add_stack_action", advanced: true },
  // Renames the block or the stack.
  { id: "rename_role", on: ["block", "stack"], default: "rename_action" },
  // Changes the link, its ends, its input or its place among the links into
  // its block.
  { id: "edit_link_role", on: ["link"], default: "edit_link_action" },
  // Changes the links into the block's inputs: removes, changes, adds and
  // moves any number of them.
  { id: "edit_inputs_role", on: ["block"], default: "edit_inputs_action" },
  // Changes the stack, its name, its colour or its blocks.
  { id: "edit_stack_role", on: ["stack"], default: "edit_stack_action" },
  // Puts the blocks that the target holds into a stack that the board holds,
  // where no stack holds one of them.
  { id: "add_to_stack_role", on: ["block", "selection"], default: "add_to_stack_action" },
  // Moves the blocks that the target holds into a stack that the board holds,
  // where a stack holds one of them.
  { id: "move_to_stack_role", on: ["block", "selection"], default: "move_to_stack_action" },
  // Takes the blocks that the target holds out of the stacks that hold them.
  { id: "remove_from_stack_role", on: ["block", "selection"], default: "remove_from_stack_action" },
  // Removes the block, the link or the stack.
  { id: "remove_block_role", on: ["block"], default: "remove_block_action" },
  { id: "remove_link_role", on: ["link"], default: "remove_link_action" },
  { id: "remove_stack_role", on: ["stack"], default: "remove_stack_action" },
  // Removes every link, block and stack of the selection.
  { id: "remove_selected_role", on: ["selection"], default: "remove_selected_action" }
];
function checkedPlayer(role, action3) {
  if (action3 === void 0) return { why: "no package registers that board action" };
  if (action3.role !== role.id) {
    return { why: action3.role === void 0 ? "that board action names no role" : `that board action names the role "${action3.role}"` };
  }
  if (action3.on.length !== role.on.length || action3.on.some((kind) => !role.on.includes(kind))) {
    return { why: `the on of that board action names ${quoted(action3.on)}, where the targets of the role are ${quoted(role.on)}` };
  }
  if (role.advanced === true && action3.advanced === void 0) {
    return { why: "that board action has no advanced action, which callers of the role mount" };
  }
  return { player: action3 };
}
function checkedRoles(plugin, given, taken, actions) {
  const of = `The plugin class "${idText(plugin)}"`;
  if (!Array.isArray(given)) {
    throw new Error(`${of} gives roles that are no array.`);
  }
  const pkg = plugin.package;
  const ids2 = new Map(taken);
  return given.map((role) => {
    if (!isObject(role)) {
      throw new Error(`${of} gives a role that is no object.`);
    }
    const { id: id2 } = role;
    if (typeof id2 !== "string" || id2 === "") {
      throw new Error(`${of} gives a role whose id ${JSON.stringify(id2)} is no string, as "append_block_role".`);
    }
    const other = ids2.get(id2);
    if (other !== void 0) {
      throw new Error(`${of}, of the package ${pkg}, gives the role "${id2}", which the package ${other} gives already.`);
    }
    ids2.set(id2, pkg);
    const named5 = `${of} gives the role "${id2}"`;
    const kinds = kindsFailure(role.on, "is empty, so that no board action could play it");
    if (kinds !== void 0) {
      throw new Error(`${named5}, whose on ${kinds}.`);
    }
    const fallback = role.default;
    if (typeof fallback !== "string" || fallback === "") {
      throw new Error(
        `${named5}, whose default ${JSON.stringify(fallback)} is no id of a board action of the class, as "append_block_action".`
      );
    }
    if (role.advanced !== void 0 && role.advanced !== true) {
      throw new Error(`${named5}, whose advanced is neither true nor left out.`);
    }
    const checked4 = role;
    const listed2 = actions.find((action3) => action3.id === fallback);
    const found = checkedPlayer(checked4, listed2);
    if ("why" in found) {
      const why = listed2 === void 0 ? "it is no board action that the class lists" : found.why;
      throw new Error(`${named5}, whose default "${fallback}" cannot play it, since ${why}.`);
    }
    return checked4;
  });
}

// srcts/actions/actions.ts
init_targets();
var NO_BOARD2 = "Core opens no board, since the blockr option board_actions holds for every board of the app.";
function createBoardActions(parts) {
  let registered = coreBoardActions(parts).map((action3) => Object.freeze({ ...action3, package: CORE2 }));
  const classes2 = /* @__PURE__ */ new Map();
  const roles2 = new Map(
    CORE_ROLES.map((role) => [role.id, { role, plugin: void 0 }])
  );
  const fallbackOf = (role) => {
    const held4 = roles2.get(role);
    if (held4 === void 0) return void 0;
    return find({ package: held4.plugin?.package ?? CORE2, id: held4.role.default });
  };
  const find = (id2) => registered.find((each) => each.package === id2.package && each.id === id2.id);
  const players = /* @__PURE__ */ new Map();
  let offered;
  function player(role) {
    const action3 = players.get(role);
    return action3 !== void 0 && registered.includes(action3) ? action3 : void 0;
  }
  function inMenus() {
    const places = new Map(registered.map((action3, i) => [action3, i]));
    const placeOf = (action3, i) => {
      const fallback = action3.role === void 0 ? void 0 : fallbackOf(action3.role);
      return (fallback === void 0 ? void 0 : places.get(fallback)) ?? i;
    };
    return registered.map((action3, i) => ({ action: action3, at: placeOf(action3, i), i })).filter(({ action: action3 }) => action3.role === void 0 || player(action3.role) === action3).sort((a, b) => a.at - b.at || a.i - b.i).map(({ action: action3 }) => action3);
  }
  return {
    register(plugin, givenActions, givenRoles) {
      if (givenActions === void 0 && givenRoles === void 0) return () => void 0;
      const actions = givenActions === void 0 ? [] : checked2(plugin, givenActions, new Set(registered.filter((each) => each.package === plugin.package).map(({ id: id2 }) => id2)));
      const taken = () => new Map([...roles2.values()].map(({ role, plugin: by }) => [role.id, by === void 0 ? CORE2 : by.package]));
      const listed2 = givenRoles === void 0 ? [] : checkedRoles(plugin, givenRoles, taken(), actions);
      registered = [...registered, ...actions];
      for (const action3 of actions) classes2.set(action3, plugin);
      for (const role of listed2) roles2.set(role.id, { role, plugin });
      offered = void 0;
      return () => {
        registered = registered.filter((action3) => !actions.includes(action3));
        for (const action3 of actions) classes2.delete(action3);
        for (const role of listed2) {
          if (roles2.get(role.id)?.role === role) roles2.delete(role.id);
          players.delete(role.id);
        }
        offered = void 0;
      };
    },
    registered: () => registered,
    classOf: (action3) => classes2.get(action3),
    role: (id2) => roles2.get(id2)?.role,
    choosePlayers(value2) {
      const picks = picksOf(value2);
      players.clear();
      offered = void 0;
      const failures = [];
      for (const [role, id2] of picks) {
        if (!roles2.has(role)) failures.push(`${picking(id2, role)}, but no package registers that role.`);
      }
      for (const { role } of roles2.values()) {
        const pick2 = picks.get(role.id);
        const found = checkedPlayer(role, pick2 === void 0 ? fallbackOf(role.id) : find(pick2));
        if ("player" in found) players.set(role.id, found.player);
        else if (pick2 !== void 0) failures.push(`${picking(pick2, role.id)}, but ${found.why}.`);
      }
      if (failures.length > 0) throw new Error([...failures, NO_BOARD2].join("\n"));
    },
    player,
    offered() {
      offered ??= inMenus();
      return offered;
    }
  };
}
function picking(action3, role) {
  return `The blockr option board_actions picks the board action "${idText(action3)}" to play the role "${role}"`;
}
function picksOf(value2) {
  if (value2 === void 0 || Array.isArray(value2) && value2.length === 0) return /* @__PURE__ */ new Map();
  if (isObject(value2)) {
    const entries2 = Object.entries(value2);
    if (entries2.every((entry) => isIdRecord(entry[1]))) {
      return new Map(entries2.map(([role, pick2]) => [role, pick2]));
    }
  }
  throw new Error(
    [
      `The blockr option board_actions holds ${JSON.stringify(value2)}, where it picks a board action for a role by the role's id and the board action's package and id, as list(append_block_role = list(package = "mykit", id = "append_block_action")) does in R.`,
      NO_BOARD2
    ].join("\n")
  );
}
function checked2(plugin, given, taken) {
  const of = `The plugin class "${idText(plugin)}"`;
  if (!Array.isArray(given)) {
    throw new Error(`${of} gives board actions that are no array.`);
  }
  const ids2 = new Set(taken);
  return given.map((action3) => {
    if (!isObject(action3)) {
      throw new Error(`${of} gives a board action that is no object.`);
    }
    const { id: id2 } = action3;
    if (typeof id2 !== "string" || id2 === "") {
      throw new Error(`${of} gives a board action whose id ${JSON.stringify(id2)} is no non-empty string, as "remove_block_action".`);
    }
    const named5 = `${of} gives the board action "${id2}"`;
    if (action3.package !== void 0 && action3.package !== plugin.package) {
      throw new Error(`${named5} with the package ${JSON.stringify(action3.package)}, where core sets the package of its class, ${plugin.package}.`);
    }
    if (ids2.has(id2)) {
      throw new Error(`${named5}, which has the id of another board action of ${plugin.package}.`);
    }
    ids2.add(id2);
    if (typeof action3.label !== "string" || action3.label === "") {
      throw new Error(`${named5} without a label.`);
    }
    if (action3.icon !== void 0 && typeof action3.icon !== "string") {
      throw new Error(`${named5}, whose icon is no string of SVG markup.`);
    }
    const kinds = kindsFailure(action3.on, "is empty, so that no menu would offer it");
    if (kinds !== void 0) {
      throw new Error(`${named5}, whose on ${kinds}.`);
    }
    if (typeof action3.category !== "string" || action3.category === "") {
      throw new Error(`${named5} without a category.`);
    }
    for (const member of ["detail", "offers", "run", "quick"]) {
      if (action3[member] !== void 0 && typeof action3[member] !== "function") {
        throw new Error(`${named5}, whose ${member} is no function.`);
      }
    }
    const { advanced } = action3;
    if (advanced !== void 0 && (!isObject(advanced) || typeof advanced.render !== "function")) {
      throw new Error(`${named5}, whose advanced has no render() function.`);
    }
    const asks = ["quick", "advanced"].filter((member) => action3[member] !== void 0);
    if (action3.run !== void 0 && asks.length > 0) {
      throw new Error(`${named5}, which has run beside ${asks.join(" and ")}, while run is for a board action that asks the user nothing.`);
    }
    if (action3.run === void 0 && asks.length === 0) {
      throw new Error(`${named5}, which has none of run, quick and advanced.`);
    }
    const { role } = action3;
    if (role !== void 0 && (typeof role !== "string" || role === "")) {
      throw new Error(`${named5}, whose role ${JSON.stringify(role)} is no role's id, as "append_block_role".`);
    }
    return Object.freeze({ ...action3, package: plugin.package });
  });
}
function boardActionsApi(actions, parts) {
  const { store, lock, refused: refused2, raiseAgain, signal: signal5 } = parts;
  let shown2;
  signal5?.addEventListener(
    "abort",
    () => {
      shown2?.drop();
    },
    { once: true }
  );
  function applies(action3, board, target2) {
    if (!action3.on.includes(kindOf(target2))) return false;
    if (action3.offers === void 0) return true;
    try {
      return action3.offers(board, target2, lock);
    } catch (error) {
      log.error(new Error(`The offers of the board action "${idText(action3)}" failed: ${errorMessage(error)}`, { cause: error }));
      return false;
    }
  }
  function on(target2) {
    if (!store.hasBoard()) return [];
    const board = store.board();
    return actions.offered().filter((action3) => applies(action3, board, target2));
  }
  function registered(id2) {
    if (typeof id2 === "string") {
      if (actions.role(id2) === void 0) throw new Error(`No role "${id2}" is registered.`);
      return actions.player(id2);
    }
    if (!isIdRecord(id2)) {
      throw new TypeError(
        `A board action is named by its id, as core.id("blockr.core", "rename_action") gives it, and a role by its id, as "rename_role", not by ${JSON.stringify(id2)}.`
      );
    }
    const action3 = actions.registered().find((each) => each.package === id2.package && each.id === id2.id);
    if (action3 === void 0) {
      throw new Error(`No board action "${idText(id2)}" is registered.`);
    }
    return action3.role === void 0 || actions.player(action3.role) === action3 ? action3 : void 0;
  }
  async function batchOf(action3, target2, notifier) {
    let batch2;
    try {
      batch2 = await action3.run?.(store.board(), target2, parts.core());
    } catch (error) {
      throw failed3(action3, new Error(`The board action "${idText(action3)}" failed: ${errorMessage(error)}`, { cause: error }), notifier);
    }
    if (batch2 !== void 0 && !isBatch2(batch2)) {
      throw failed3(
        action3,
        new TypeError(
          `The run of the board action "${idText(action3)}" returned no batch of commands, as [{ id: core.id("blockr.core", "remove_block"), args: { id: "a" } }].`
        ),
        notifier
      );
    }
    return batch2;
  }
  function failed3(action3, failure, notifier) {
    log.error(failure);
    const plugin = actions.classOf(action3);
    raiseAgain(
      coreNotification(
        "board_action_failed",
        "error",
        failure.message,
        plugin === void 0 ? {} : { module: sourceModule({ plugin }, plugin.package) }
      ),
      notifier
    );
    return failure;
  }
  function notifierOf(given, action3) {
    const { notifier } = given;
    return notifier === void 0 ? void 0 : (notifications) => {
      notifier(notifications, action3);
    };
  }
  async function runBatch(batch2, batching2) {
    if (batch2.length === 0) return;
    const core = parts.core();
    const { extend, notifier } = batching2;
    let added = [];
    if (extend !== void 0) {
      let deltas;
      try {
        deltas = await core.commands.plan(batch2);
      } catch (error) {
        refused2(error, void 0, notifier);
        throw error;
      }
      const extra = extend(deltas);
      if (!isBatch2(extra)) {
        throw new TypeError(
          `The \`extend\` of ${batching2.call ?? "the call"} returned no batch of commands, as [{ id: core.id("blockr.core", "remove_block"), args: { id: "a" } }].`
        );
      }
      added = extra;
    }
    await core.commands.run([...batch2, ...added], "user", notifier === void 0 ? void 0 : { notifier });
  }
  function batching(given, action3) {
    return { call: given.call, extend: given.extend, notifier: notifierOf(given, action3) };
  }
  async function runOf(action3, target2, given) {
    const batch2 = await batchOf(action3, target2, notifierOf(given, action3));
    if (batch2 !== void 0) await runBatch(batch2, batching(given, action3));
  }
  const advanced = createAdvanced({
    store,
    core: parts.core,
    applies: (action3, target2) => store.hasBoard() && applies(action3, store.board(), target2),
    run: runBatch,
    frontend: () => parts.frontend?.(),
    dialog: parts.dialog,
    raise: (notification) => {
      raiseAgain(notification);
    },
    classOf: (action3) => actions.classOf(action3),
    ...signal5 === void 0 ? {} : { signal: signal5 }
  });
  function openingOf(given, action3, opened = {}) {
    return { ...batching(given, action3), el: given.el, place: given.advanced, ...opened };
  }
  function open(start3, target2, given, closed) {
    void shown2?.close().catch(() => void 0);
    if (shown2 !== void 0) {
      closed?.(void 0);
      return;
    }
    let hide;
    const menu = openMenu(start3, {
      board: () => store.board(),
      target: target2,
      core: parts.core,
      applies: (action3) => store.hasBoard() && applies(action3, store.board(), target2),
      run: (batch2, action3) => runBatch(batch2, batching(given, action3)),
      trigger: (action3) => runOf(action3, target2, given),
      advanced: (action3, opened) => advanced.open(action3, target2, openingOf(given, action3, opened)),
      failed(action3, failure) {
        failed3(action3, failure, notifierOf(given, action3));
      },
      closed(ran) {
        if (shown2?.closed() === true) shown2 = void 0;
        hide?.();
        hide = void 0;
        closed?.(ran);
      }
    });
    if (menu.closed()) return;
    shown2 = menu;
    try {
      hide = parts.show(menu, { el: given.el, anchor: given.anchor ?? given.el.getBoundingClientRect() });
    } catch (error) {
      log.error(asError(error));
      raiseAgain(coreNotification("module_failed", "error", errorMessage(error)));
      menu.drop();
    }
  }
  return {
    on: (target2) => on(targetGiven(target2)),
    menu(target2, opts) {
      const checked4 = targetGiven(target2);
      const given = optionsGiven(opts, "menu()");
      const offered = signal5?.aborted === true ? [] : on(checked4);
      if (offered.length > 0) open({ actions: offered }, checked4, given, given.closed);
      else given.closed?.();
    },
    async trigger(id2, target2, opts) {
      const checked4 = targetGiven(target2);
      const given = optionsGiven(opts, "trigger()");
      const action3 = registered(id2);
      if (action3 === void 0 || signal5?.aborted === true || !store.hasBoard() || !applies(action3, store.board(), checked4)) return;
      if (action3.run !== void 0) {
        await runOf(action3, checked4, given);
        return;
      }
      if (action3.quick === void 0) {
        await advanced.open(action3, checked4, openingOf(given, action3));
        return;
      }
      await new Promise((resolve, reject) => {
        open({ action: action3 }, checked4, given, (ran) => {
          if (ran === void 0) resolve();
          else ran.then(resolve, reject);
        });
      });
    },
    mountAdvanced(el, id2, target2, picked) {
      if (signal5?.aborted === true) throw new Error(REPLACED);
      const given = el;
      if (!isElement(given)) {
        throw new TypeError("The `el` of mountAdvanced() is the element in which core renders the advanced action.");
      }
      const checked4 = targetGiven(target2);
      const action3 = registered(id2);
      if (action3 === void 0) return () => void 0;
      if (action3.advanced === void 0) {
        const playing = typeof id2 === "string" ? `, which plays the role "${id2}",` : "";
        throw new Error(`The board action "${idText(action3)}"${playing} has no advanced action to mount.`);
      }
      return advanced.mount(given, action3, checked4, picked);
    }
  };
}
function optionsGiven(opts, call2) {
  const given = isObject(opts) ? opts : {};
  const { el, anchor, extend, notifier, advanced } = given;
  const closed = call2 === "menu()" ? given.closed : void 0;
  if (!isElement(el)) {
    throw new TypeError(`The \`el\` of ${call2} is the element that the user triggered from, to which the keyboard's focus returns.`);
  }
  if (anchor === void 0 ? call2 === "menu()" : !isRect(anchor)) {
    throw new TypeError(`The \`anchor\` of ${call2} is the box at which the menu opens, a DOMRect.`);
  }
  if (extend !== void 0 && typeof extend !== "function") {
    throw new TypeError(`The \`extend\` of ${call2} is a function.`);
  }
  if (notifier !== void 0 && typeof notifier !== "function") {
    throw new TypeError(`The \`notifier\` of ${call2} is a function.`);
  }
  if (advanced !== void 0 && typeof advanced !== "function") {
    throw new TypeError(`The \`advanced\` of ${call2} is a function, which shows an advanced action in a place of the caller's.`);
  }
  if (closed !== void 0 && typeof closed !== "function") {
    throw new TypeError(`The \`closed\` of ${call2} is a function, which core calls when the menu closes.`);
  }
  return {
    call: call2,
    el,
    anchor,
    // Each is called as a method of the options, as a caller may write it.
    extend: extend === void 0 ? void 0 : (deltas) => extend.call(given, deltas),
    notifier: notifier === void 0 ? void 0 : (notifications, action3) => {
      notifier.call(given, notifications, action3);
    },
    advanced: advanced === void 0 ? void 0 : { show: (args) => advanced.call(given, args), key: advanced },
    // A closed() that throws is a fault of the caller's package, which core
    // logs. Core then goes on with what closed the menu, so that another
    // call of menu(), for example, still opens its menu.
    closed: closed === void 0 ? void 0 : () => {
      try {
        closed.call(given);
      } catch (error) {
        log.error(new Error(`The \`closed\` of ${call2} failed: ${errorMessage(error)}`, { cause: error }));
      }
    }
  };
}
function isRect(value2) {
  return isObject(value2) && ["x", "y", "width", "height"].every((key) => typeof value2[key] === "number");
}
function kindOf(target2) {
  if ("board" in target2) return "board";
  if ("selection" in target2) return "selection";
  if ("input" in target2) return "input";
  if ("block" in target2) return "block";
  if ("link" in target2) return "link";
  if ("stack" in target2) return "stack";
  if ("option" in target2) return "option";
  return "plugin";
}

// srcts/actions/module.ts
init_log2();
init_internal();
var MENU_OPTION = "board_action_menu";
var CORE_MENU = interned("blockr.core", "board_action_menu");
var NO_MENUS = (menu) => {
  menu.drop();
  return () => void 0;
};
async function menuModule(loader, value2) {
  const named5 = value2 === void 0 ? CORE_MENU : menuOf(value2);
  if (named5 === void 0) {
    throw new Error(
      `Core opens no board, since the blockr option ${MENU_OPTION} names no module by its package and id, as ${JSON.stringify(CORE_MENU)}, but holds ${JSON.stringify(value2)}.`
    );
  }
  const id2 = interned(named5.package, named5.id);
  let module;
  try {
    module = mountableModule(await loader.module(id2), id2.id, id2.package);
  } catch (error) {
    throw new Error(
      `Core opens no board, since it cannot draw the menus of board actions with the module "${idText(id2)}" that the blockr option ${MENU_OPTION} names. ${errorMessage(error)}`,
      { cause: error }
    );
  }
  return drawWith(module, idText(id2));
}
function menuOf(value2) {
  let given = value2;
  if (typeof value2 === "string") {
    try {
      given = JSON.parse(value2);
    } catch {
      return void 0;
    }
  }
  return isObject(given) && isIdRecord(given) ? { package: given.package, id: given.id } : void 0;
}
function drawWith(module, id2) {
  const named5 = id2 === void 0 ? "The module" : `The module "${id2}"`;
  return (menu, at) => {
    const doc = at.el.ownerDocument;
    let cleanup;
    try {
      cleanup = module.render({ menu: forModule(menu), el: at.el, anchor: at.anchor });
    } catch (error) {
      throw new Error(`${named5} failed to draw a menu of board actions: ${errorMessage(error)}`, { cause: error });
    }
    return () => {
      try {
        if (typeof cleanup === "function") cleanup();
      } catch (error) {
        log.error(new Error(`${named5} failed as a menu of board actions closed: ${errorMessage(error)}`, { cause: error }));
      }
      const active = doc.activeElement;
      const lost = active === null || active === doc.body || !active.isConnected;
      if (lost && at.el.isConnected) at.el.focus({ preventScroll: true });
    };
  };
}
function forModule(menu) {
  const settled2 = (ran) => {
    ran.catch(() => void 0);
  };
  return Object.freeze({
    get: () => menu.get(),
    subscribe: (fn) => {
      if (typeof fn !== "function") throw new TypeError("The subscribe() of an open menu takes a function, which it calls as the menu changes.");
      return menu.subscribe(fn);
    },
    pick: (row) => {
      settled2(menu.pick(row === void 0 ? void 0 : rowGiven(row, "pick()")));
    },
    openAdvanced: (row) => {
      settled2(menu.openAdvanced(row === void 0 ? void 0 : rowGiven(row, "openAdvanced()")));
    },
    tick: (row, choice) => {
      const index = rowGiven(row, "tick()");
      if (typeof choice !== "string") throw new TypeError(`The tick() of an open menu takes the id of a choice, not ${JSON.stringify(choice)}.`);
      menu.tick(index, choice);
    },
    type: (value2, row) => {
      if (typeof value2 !== "string") throw new TypeError(`The type() of an open menu takes the text that the user typed, not ${JSON.stringify(value2)}.`);
      menu.type(value2, row === void 0 ? void 0 : rowGiven(row, "type()"));
    },
    escape: () => {
      menu.escape();
    },
    close: () => {
      settled2(menu.close());
    }
  });
}
function rowGiven(row, member) {
  if (typeof row !== "number" || !Number.isInteger(row) || row < 0) {
    throw new TypeError(`The ${member} of an open menu takes the index of a row in the rows of the level, not ${JSON.stringify(row)}.`);
  }
  return row;
}

// srcts/core/core.ts
init_commands2();
init_store2();
init_log2();
init_internal();

// srcts/core/plugins.ts
init_store2();
init_log2();
init_internal();
var NONE = /* @__PURE__ */ new Map();
var NOTHING_FAILED = Promise.resolve([]);
function runPlugins(deps) {
  const { store, keepOptions } = deps;
  const replaced2 = deps.signal ?? new AbortController().signal;
  const registeredClass = (id2) => store.plugins.registered().get(id2);
  const added = /* @__PURE__ */ new Map();
  const stops = [];
  function keep(ids2, by) {
    if (ids2.length === 0) return NOTHING_FAILED;
    const kept = keepOptions(ids2, by);
    stops.push(kept.stop);
    return kept.added;
  }
  const optionsOf = (id2) => (deps.plugins.get(id2)?.options ?? []).map(internedRecord);
  function opened() {
    for (const id2 of appPlugins2().keys()) {
      added.set(id2, keep(optionsOf(id2), `the plugin class "${idText(id2)}"`));
    }
  }
  const offStore = store.subscribe((change) => {
    if ("opened" in change) opened();
  });
  onAbort(replaced2, () => {
    offStore();
    for (const stop of stops.splice(0)) stop();
  });
  const running3 = new Map(
    [...deps.plugins].map(([id2, { name: name2 }]) => [id2, Object.freeze({ name: name2 })])
  );
  function appPlugins2() {
    return store.hasBoard() ? running3 : NONE;
  }
  function pluginClass(given) {
    const plugin = givenPluginClassId(given, "pluginClass()");
    const def = appPlugins2().has(plugin) ? registeredClass(plugin) : void 0;
    if (def === void 0) throw new Error(`The app runs no plugin "${idText(plugin)}" on the open board.`);
    return def;
  }
  let storagePlugin;
  function storage() {
    const [id2] = inRole(appPlugins2().keys(), registeredClass, "storage");
    const given = id2 === void 0 ? void 0 : pluginClass(id2).storage;
    if (id2 === void 0 || given === void 0) return void 0;
    if (storagePlugin?.plugin !== id2 || storagePlugin.storage !== given) storagePlugin = Object.freeze({ plugin: id2, storage: given });
    return storagePlugin;
  }
  function frontend() {
    const [id2] = inRole(appPlugins2().keys(), registeredClass, "frontend");
    const drawn3 = id2 === void 0 ? void 0 : pluginClass(id2).frontend;
    if (id2 === void 0 || drawn3 === void 0) return void 0;
    return { frontend: drawn3, plugin: id2, added: added.get(id2) ?? NOTHING_FAILED };
  }
  let started = false;
  async function start3() {
    if (started) return;
    started = true;
    const starting = [...appPlugins2().keys()].flatMap((id2) => {
      const def = registeredClass(id2);
      return def?.start === void 0 ? [] : [{ id: id2, def }];
    });
    const failures = await Promise.all(starting.map(({ id: id2 }) => added.get(id2) ?? NOTHING_FAILED));
    starting.forEach(({ id: id2, def }, i) => {
      if (replaced2.aborted) return;
      if ((failures[i] ?? []).length > 0) {
        log.error(`The plugin "${idText(id2)}" does not start, since board options that its class requires did not go onto the board.`);
        return;
      }
      launch(id2, def);
    });
  }
  function launch(id2, def) {
    const controller = new AbortController();
    let cleanup;
    onAbort(replaced2, () => {
      controller.abort();
      if (cleanup !== void 0) attempt(cleanup);
    });
    let returned;
    try {
      returned = def.start?.({ core: deps.core(), plugin: id2, signal: controller.signal });
    } catch (error) {
      const why = new Error(`The start of the plugin class "${idText(id2)}" failed: ${errorMessage(error)}`, { cause: error });
      log.error(why);
      const module = sourceModule({ plugin: id2 }, id2.package);
      deps.raise(coreNotification("plugin_start_failed", "error", why.message, { module }));
      return;
    }
    if (typeof returned !== "function") return;
    const given = returned;
    if (controller.signal.aborted) attempt(given);
    else cleanup = given;
  }
  function mountPlugin(el, given) {
    if (replaced2.aborted) throw new Error(REPLACED);
    const plugin = givenPluginClassId(given, "mountPlugin()");
    const def = pluginClass(plugin);
    const { ui } = def;
    if (ui === void 0) {
      throw new Error(`The class of the plugin "${idText(plugin)}" has no ui to mount.`);
    }
    const controller = new AbortController();
    const { signal: signal5 } = controller;
    const ended = () => signal5.aborted;
    let cleanup;
    let stopKeeping;
    const end = () => {
      if (ended()) return;
      offEnd();
      if (deps.uis.get(el) === plugin) deps.uis.delete(el);
      stopKeeping?.();
      controller.abort();
      if (cleanup !== void 0) attempt(cleanup);
      el.replaceChildren();
    };
    const offEnd = onAbort(replaced2, end);
    deps.uis.set(el, plugin);
    function fail(error) {
      if (ended()) return;
      log.error(asError(error));
      cannotDraw(errorMessage(error));
    }
    function cannotDraw(message) {
      deps.raise(coreNotification("module_failed", "error", message, { module: sourceModule({ plugin }, plugin.package) }));
    }
    function lacking(ids2) {
      const missing = ids2.filter((id2) => nestedValue(store.board().options, id2) === void 0);
      cannotDraw(withoutOptions(`the ui of the plugin class "${idText(plugin)}"`, missing));
    }
    void (async () => {
      const named5 = optionsOf(plugin);
      const kept = keepOptions(named5, `the plugin class "${idText(plugin)}"`, () => {
        if (ended()) return;
        end();
        lacking(named5);
      });
      stopKeeping = kept.stop;
      const failures = await kept.added;
      if (ended()) return;
      if (failures.length > 0) {
        kept.stop();
        lacking(named5);
        return;
      }
      try {
        const rendered = await ui.render({ el, core: deps.core(), plugin, signal: signal5 });
        if (typeof rendered !== "function") return;
        if (ended()) attempt(rendered);
        else cleanup = rendered;
      } catch (error) {
        fail(new Error(`The ui of the plugin class "${idText(plugin)}" failed in render(): ${errorMessage(error)}`, { cause: error }));
      }
    })();
    return end;
  }
  return { appPlugins: appPlugins2, pluginClass, storage, mountPlugin, frontend, start: start3 };
}
var RUN_AS = [
  { member: "frontend", extended: "frontend_plugin", as: "the app's frontend" },
  { member: "storage", extended: "storage_plugin", as: "the app's storage plugin" }
];
function disagreements(cls, entry) {
  const named5 = `The plugin class "${idText(cls.id)}"`;
  return RUN_AS.flatMap(({ member, extended, as }) => {
    const has = cls[member] !== void 0;
    if (has === (entry[member] === true)) return [];
    return [
      has ? `${named5} has a ${member}, but its entry in R's reply does not say that R runs its plugin as ${as}. R says so only where the class extends ${extended} in R.` : `${named5} has no ${member}, but its entry in R's reply says that R runs its plugin as ${as}. R says so where the class extends ${extended} in R.`
    ];
  });
}

// srcts/core/requests.ts
init_trace2();
init_internal();
var ATTEMPTS3 = 3;
async function pluginRequest(deps, named5, name2, args, opts) {
  const plugin = givenPluginClassId(named5, "A plugin's request");
  if (!deps.plugins.has(plugin)) {
    throw new Error(`The app runs no plugin "${idText(plugin)}", so its request did not go to R.`);
  }
  if (typeof name2 !== "string" || name2 === "") {
    throw new TypeError(`A request of the plugin "${idText(plugin)}" is named by a non-empty string.`);
  }
  if (!isObject(args)) {
    throw new TypeError(`The args of the request "${name2}" of the plugin "${idText(plugin)}" are an object.`);
  }
  const reads = opts.reads ?? [];
  if (!Array.isArray(reads) || !reads.every((block) => typeof block === "string")) {
    throw new TypeError(`The blocks that the request "${name2}" of the plugin "${idText(plugin)}" reads are an array of their ids.`);
  }
  const notifier = givenNotifier(opts, `the request "${name2}" of the plugin "${idText(plugin)}"`);
  const what = `The request "${name2}" of the plugin "${idText(plugin)}"`;
  if (reads.length > 0 && !deps.store.hasBoard()) {
    const blocks = [...new Set(reads)];
    throw new Error(`${what} reads ${blocks.length === 1 ? "the block" : "the blocks"} ${quoted(blocks)} before a board is open, so it did not go to R.`);
  }
  const module = sourceModule({ plugin }, plugin.package);
  const inCaller = keepContext();
  const handOn = (conditions) => {
    deps.replied(module, { type: "plugin", name: name2 }, conditions, notifier);
  };
  for (let attempt3 = 1; ; attempt3++) {
    const revisions = await evaluateReads2(deps, what, reads, opts.signal);
    const { reply, body } = await inCaller(
      () => deps.scheduler.request(
        { kind: "request", type: "plugin", plugin, name: name2, args: { ...args }, reads: revisions },
        {
          ...opts.file === void 0 ? {} : { body: opts.file },
          ...opts.signal === void 0 ? {} : { signal: opts.signal },
          ...opts.progress === void 0 ? {} : { progress: opts.progress.bind(opts) }
        }
      )
    );
    const conditions = "conditions" in reply ? reply.conditions : [];
    switch (reply.status) {
      case "ok":
        handOn(conditions);
        if (body !== null) return body;
        return "value" in reply && reply.value !== void 0 ? reply.value : null;
      case "missing":
        if (attempt3 < ATTEMPTS3) continue;
        throw new RequestError(`${what} gave up, since R kept lacking the results it reads.`, { status: "missing" });
      case "cancelled":
        throw new RequestError(`R cancelled the request "${name2}" of the plugin "${idText(plugin)}".`, { status: "cancelled" });
      default:
        handOn(conditions);
        throw new RequestError(`R replied ${reply.status} to the request "${name2}" of the plugin "${idText(plugin)}".`, {
          status: reply.status,
          conditions
        });
    }
  }
}
async function evaluateReads2(deps, what, blocks, signal5) {
  if (blocks.length === 0) return [];
  const absent = blocks.filter((block) => deps.scheduler.status(block) === void 0);
  if (absent.length > 0) {
    throw new Error(`${what} reads ${absent.length === 1 ? "the block" : "the blocks"} ${quoted(absent)}, which the board lacks.`);
  }
  const unique = [...new Set(blocks)];
  const statuses = await deps.scheduler.evaluate(unique, void 0, signal5 === void 0 ? {} : { signal: signal5 });
  const notReady = unique.flatMap((block) => {
    const status = own(statuses, block);
    return status === void 0 || status.status === "ready" ? [] : [{ block, status }];
  });
  if (notReady.length > 0) {
    const listed2 = notReady.map(({ block, status }) => `"${block}" reads ${status.status}`);
    throw new RequestError(`${what} did not go to R, since a block it reads is not ready: ${listed2.join(", ")}.`, {
      notReady
    });
  }
  const left2 = unique.filter((block) => own(statuses, block) === void 0);
  if (left2.length > 0) {
    throw new Error(`${what} did not go to R, since ${left2.length === 1 ? "the block" : "the blocks"} ${quoted(left2)} left the board.`);
  }
  return unique.map((block) => ({ block, revision: own(statuses, block)?.revision ?? 0 }));
}

// srcts/core/core.ts
function createCore(parts) {
  const { store, commands, scheduler, loader, blockrOptions, notifications } = parts;
  const randId = asRandId(parts.randId);
  const { raise } = notifications;
  notifications.follow(scheduler);
  const listeners = /* @__PURE__ */ new Set();
  parts.signal?.addEventListener(
    "abort",
    () => {
      listeners.clear();
    },
    { once: true }
  );
  const outputEvents = {
    subscribe(fn) {
      const wrapped = (event) => {
        fn(event);
      };
      listeners.add(wrapped);
      return () => {
        listeners.delete(wrapped);
      };
    }
  };
  const refused2 = (error, about, notifier) => {
    const why = errorMessage(error);
    if (!isLogged(error)) log.debug(why);
    notifications.raiseAgain(coreNotification("board_edit_failed", "error", why, about === void 0 ? {} : { about }), notifier);
  };
  const onScreen = createOnScreen(parts.signal);
  const uis = /* @__PURE__ */ new WeakMap();
  const outputOnScreen = {
    holds: (el, block) => holdsOutput(onScreen.get(), uis, parts.page, el, block),
    subscribe: (fn) => onScreen.subscribe(fn)
  };
  const mounts = createMounts({
    store,
    commands,
    scheduler,
    loader,
    core: () => api,
    raise,
    replied: notifications.replied,
    notify: notifications.notify,
    refused: refused2,
    listedOptions: parts.options,
    onScreen: outputOnScreen,
    ...parts.userPicks === void 0 ? {} : { userPicks: parts.userPicks },
    ...parts.measure === void 0 ? {} : { measure: parts.measure },
    ...parts.signal === void 0 ? {} : { signal: parts.signal },
    emit(event) {
      for (const fn of [...listeners]) {
        try {
          fn(event);
        } catch (error) {
          log.error(asError(error));
        }
      }
    }
  });
  const plugins2 = runPlugins({
    store,
    keepOptions: (ids2, by, failed3) => mounts.keepOptions(ids2, by, failed3),
    core: () => api,
    plugins: parts.plugins,
    raise,
    uis,
    ...parts.signal === void 0 ? {} : { signal: parts.signal }
  });
  const focus = createFocus(store, parts.signal);
  const selection = createSelection(store, plugins2, parts.signal);
  const edits = refusing(store, commands, refused2);
  const api = {
    store: edits.store,
    commands: edits.commands,
    boardActions: boardActionsApi(parts.boardActions, {
      store,
      lock: parts.lock,
      core: () => api,
      refused: refused2,
      raiseAgain: notifications.raiseAgain,
      show: parts.showMenu,
      dialog: parts.showDialog,
      ...parts.advanced === void 0 ? {} : { frontend: parts.advanced },
      ...parts.signal === void 0 ? {} : { signal: parts.signal }
    }),
    scheduler: {
      demand: (owner, blocks, options) => scheduler.demand(owner, blocks, options),
      evaluate: (blocks, params, options) => scheduler.evaluate(blocks, params, options),
      invalidate: (id2) => {
        scheduler.invalidate(id2);
      },
      status: (id2) => scheduler.status(id2),
      subscribe: (fn) => scheduler.subscribe(fn)
    },
    blockRegistry: () => store.blockRegistry(),
    options: {
      register: (def) => store.options.register(def),
      registered: () => store.options.registered(),
      value: (id2) => {
        const option = givenOptionId(id2, "core.options.value()");
        return store.hasBoard() ? nestedValue(store.board().options, option) : void 0;
      }
    },
    plugins: {
      appPlugins: () => plugins2.appPlugins(),
      pluginClass: (plugin) => plugins2.pluginClass(plugin),
      storage: () => plugins2.storage()
    },
    lock: parts.lock,
    outputEvents,
    notifications: notifications.api,
    log(pkg) {
      const given = pkg;
      if (!isPackageName(given)) {
        throw new TypeError(`A log names the package whose lines it writes, as core.log("blockr.dock"), not ${JSON.stringify(given)}.`);
      }
      return createLog(given);
    },
    focus,
    selection,
    onScreen,
    show(object2) {
      if (parts.signal?.aborted === true) return Promise.resolve();
      const shown2 = shownObject(object2);
      if ("block" in shown2) {
        if (!store.hasBoard() || !Object.hasOwn(store.board().blocks, shown2.block)) {
          throw new Error(`The board holds no block ${JSON.stringify(shown2.block)} to show.`);
        }
        focus.set(shown2.block);
      } else if (plugins2.pluginClass(shown2.plugin).ui === void 0) {
        throw new Error(`The class of the plugin "${idText(shown2.plugin)}" has no ui to show.`);
      }
      return parts.show(shown2);
    },
    request: (plugin, name2, args = {}, opts = {}) => pluginRequest({ plugins: parts.plugins, store, scheduler, replied: notifications.replied }, plugin, name2, args, opts),
    id: interned,
    module: (id2) => loader.module(givenModuleId(id2)),
    blockrOption: (name2) => blockrOptions.read(name2),
    mintId: (taken) => mintId(taken, randId),
    mountBlock: (el, block) => mounts.mountBlock(el, block),
    mountOutput: (el, block) => mounts.mountOutput(el, block),
    mountOption: (el, option) => mounts.mountOption(el, option),
    mountPlugin: (el, plugin) => plugins2.mountPlugin(el, plugin)
  };
  let heard = {};
  store.subscribe((change, board) => {
    const opened = "opened" in change;
    if (board.options !== heard || opened) {
      const before = opened ? {} : heard;
      heard = board.options;
      for (const [id2, value2] of nestedEntries(board.options)) {
        if (!jsonEqual(nestedValue(before, id2), value2)) changed(id2, value2);
      }
    }
    if (opened || (change.delta.options?.unset?.length ?? 0) > 0) {
      const lacking = [...store.options.registered().values()].filter((def) => def.onChange !== void 0 && nestedValue(board.options, def.id) === void 0).map((def) => def.id);
      if (lacking.length > 0) void mounts.addOptions(lacking, "its onChange");
    }
  });
  const failing = /* @__PURE__ */ new Map();
  const raisedBy = /* @__PURE__ */ new Map();
  function changed(id2, value2) {
    const def = store.options.registered().get(id2);
    if (def?.onChange === void 0) return;
    const raisedNow = [];
    const module = sourceModule({ option: id2 }, id2.package);
    const notify = (notification) => {
      const withdraw = notifications.notify(module, notification);
      raisedNow.push(withdraw);
      return withdraw;
    };
    let failure;
    try {
      def.onChange(value2, api, notify);
    } catch (error) {
      log.error(asError(error));
      failure = raise(
        coreNotification("on_change_failed", "error", `The onChange of the board option "${idText(id2)}" failed: ${errorMessage(error)}`, {
          module
        })
      );
    }
    failing.get(id2)?.();
    if (failure === void 0) failing.delete(id2);
    else failing.set(id2, failure);
    for (const withdraw of raisedBy.get(id2) ?? []) withdraw();
    raisedBy.set(id2, raisedNow);
  }
  return { api, plugins: plugins2 };
}
function refusing(store, commands, refused2) {
  function edit(opts, call2, fn) {
    const notifier = givenNotifier(opts, call2);
    try {
      return fn();
    } catch (error) {
      refused2(error, void 0, notifier);
      throw error;
    }
  }
  function ran(opts, run) {
    let notifier;
    try {
      notifier = givenNotifier(opts, "run()");
    } catch (error) {
      return Promise.reject(asError(error));
    }
    return run().catch((error) => {
      refused2(error, void 0, notifier);
      throw error;
    });
  }
  return {
    store: {
      ...store,
      apply(delta, origin, opts) {
        return edit(opts, "apply()", () => store.apply(delta, origin, opts?.undo === false ? { undo: false } : void 0));
      },
      undo(origin, opts) {
        edit(opts, "undo()", () => {
          store.undo(origin);
        });
      },
      redo(opts) {
        edit(opts, "redo()", () => {
          store.redo();
        });
      }
    },
    commands: {
      ...commands,
      // A batch comes with its origin second, in place of the args, and its
      // options third, as the command registry takes it.
      run(target2, second, third, fourth) {
        if (!Array.isArray(target2)) {
          const origin = isOrigin(third) ? third : void 0;
          return ran(fourth, () => commands.run(target2, second, origin));
        }
        const batchOrigin = isOrigin(second) ? second : void 0;
        return ran(isOrigin(third) ? void 0 : third, () => commands.run(target2, batchOrigin));
      }
    }
  };
}
function shownObject(given) {
  if (typeof given === "object" && given !== null && !Array.isArray(given)) {
    const entries2 = Object.entries(given);
    const [entry] = entries2;
    if (entries2.length === 1 && entry !== void 0) {
      if (entry[0] === "block" && typeof entry[1] === "string") return Object.freeze({ block: entry[1] });
      if (entry[0] === "plugin" && isIdRecord(entry[1])) return Object.freeze({ plugin: internedRecord(entry[1]) });
    }
  }
  throw new TypeError(
    `Core shows a block or a plugin, as { block: "a" } or { plugin: core.id("blockr.md", "md_plugin") }, not ${JSON.stringify(given)}.`
  );
}
function createOnScreen(signal5) {
  let seen = null;
  const listeners = /* @__PURE__ */ new Set();
  signal5?.addEventListener(
    "abort",
    () => {
      listeners.clear();
    },
    { once: true }
  );
  return {
    get: () => seen,
    set(shown2) {
      const next = seenGiven(shown2);
      if (seen !== null && sameIds(seen.blocks, next.blocks) && sameIds(seen.plugins, next.plugins)) return;
      seen = next;
      announceTo(listeners, seen);
    },
    subscribe(fn) {
      const wrapped = (shown2) => {
        fn(shown2);
      };
      listeners.add(wrapped);
      return () => {
        listeners.delete(wrapped);
      };
    }
  };
}
function seenGiven(given) {
  if (typeof given === "object" && given !== null) {
    const { blocks, plugins: plugins2 } = given;
    if (isIds(blocks) && Array.isArray(plugins2) && plugins2.every((plugin) => isIdRecord(plugin))) {
      return Object.freeze({
        blocks: Object.freeze([...blocks]),
        plugins: Object.freeze(plugins2.map((plugin) => internedRecord(plugin)))
      });
    }
  }
  throw new TypeError(
    `A frontend says what is on screen as { blocks: ["a"], plugins: [core.id("blockr.md", "md_plugin")] }, not ${JSON.stringify(given)}.`
  );
}
function isIds(given) {
  return Array.isArray(given) && given.every((id2) => typeof id2 === "string");
}
function sameIds(a, b) {
  const inB = new Set(b);
  return new Set(a).size === inB.size && a.every((id2) => inB.has(id2));
}
function holdsOutput(shown2, uis, page, el, block) {
  if (shown2 === null) return true;
  for (let at = el; at !== null; at = enclosing(at)) {
    const plugin = uis.get(at);
    if (plugin !== void 0) return shown2.plugins.includes(plugin);
    if (at === page) return shown2.blocks.includes(block);
  }
  return true;
}
function enclosing(el) {
  if (el.parentElement !== null) return el.parentElement;
  const root = el.parentNode;
  return root !== null && "host" in root ? root.host : null;
}
function createFocus(store, signal5) {
  let focused = null;
  const listeners = /* @__PURE__ */ new Set();
  const offStore = store.subscribe((_change, board) => {
    if (focused === null || Object.hasOwn(board.blocks, focused)) return;
    focused = null;
    announceTo(listeners, focused);
  });
  signal5?.addEventListener(
    "abort",
    () => {
      offStore();
      listeners.clear();
    },
    { once: true }
  );
  return {
    get: () => focused,
    set(block) {
      const given = block;
      if (given !== null && (typeof given !== "string" || !store.hasBoard() || !Object.hasOwn(store.board().blocks, given))) {
        throw new Error(`The board holds no block ${JSON.stringify(given)} to give focus to.`);
      }
      if (given === focused) return;
      focused = given;
      announceTo(listeners, focused);
    },
    subscribe(fn) {
      const wrapped = (block) => {
        fn(block);
      };
      listeners.add(wrapped);
      return () => {
        listeners.delete(wrapped);
      };
    }
  };
}
var NOTHING_SELECTED = Object.freeze([]);
function createSelection(store, plugins2, signal5) {
  let selected = NOTHING_SELECTED;
  const listeners = /* @__PURE__ */ new Set();
  const holds2 = (object2, board) => holdsObject(board, object2, plugins2.appPlugins());
  const offStore = store.subscribe((_change, board) => {
    const kept = selected.filter((object2) => holds2(object2, board));
    if (kept.length === selected.length) return;
    selected = Object.freeze(kept);
    announceTo(listeners, selected);
  });
  signal5?.addEventListener(
    "abort",
    () => {
      offStore();
      listeners.clear();
    },
    { once: true }
  );
  return {
    get: () => selected,
    set(objects) {
      const given = selectionGiven(objects);
      const lacking = given.find((object2) => !store.hasBoard() || !holds2(object2, store.board()));
      if (lacking !== void 0) throw new Error(unheld(lacking));
      if (sameObjects(selected, given)) return;
      selected = given;
      announceTo(listeners, selected);
    },
    subscribe(fn) {
      const wrapped = (objects) => {
        fn(objects);
      };
      listeners.add(wrapped);
      return () => {
        listeners.delete(wrapped);
      };
    }
  };
}
function selectionGiven(given) {
  if (!Array.isArray(given) || !given.every(isBoardObject)) {
    throw new TypeError(`A selection is an array of board objects, as [{ block: "a" }, { link: "ab" }], not ${JSON.stringify(given)}.`);
  }
  const seen = objectIds();
  const copies = [];
  for (const object2 of given) {
    const copy = Object.freeze(internedObject({ ...object2 }));
    if (hasObject(seen, copy)) continue;
    addObject(seen, copy);
    copies.push(copy);
  }
  return Object.freeze(copies);
}
function sameObjects(a, b) {
  const inA = objectIds(a);
  return a.length === b.length && b.every((object2) => hasObject(inA, object2));
}
function unheld(object2) {
  if ("block" in object2) return `The board holds no block ${JSON.stringify(object2.block)} to select.`;
  if ("link" in object2) return `The board holds no link ${JSON.stringify(object2.link)} to select.`;
  if ("stack" in object2) return `The board holds no stack ${JSON.stringify(object2.stack)} to select.`;
  if ("option" in object2) return `The board holds no board option "${idText(object2.option)}" to select.`;
  return `The app runs no plugin "${idText(object2.plugin)}" to select.`;
}

// srcts/core/frontends.ts
init_log2();
init_internal();
function loadingNote() {
  const box = document.createElement("div");
  box.setAttribute("role", "status");
  box.className = "bc:loading-note";
  const spinner = document.createElement("progress");
  spinner.className = "bc:spinner";
  spinner.setAttribute("aria-label", "Loading the board");
  const line = document.createElement("span");
  line.setAttribute("aria-hidden", "true");
  line.textContent = "Loading the board\u2026";
  box.append(spinner, line);
  return box;
}
function pageFrontEnds(el) {
  let drawn3;
  let next;
  function end() {
    const current2 = drawn3;
    if (current2 === void 0) return;
    drawn3 = void 0;
    current2.off();
    current2.controller.abort();
    if (current2.cleanup !== void 0) attempt(current2.cleanup);
    el.replaceChildren(loadingNote());
  }
  return {
    el,
    prepare(front, signal5) {
      if (signal5.aborted) return;
      end();
      next = front;
    },
    async render(core, signal5, failures) {
      if (signal5.aborted) return;
      const prepared = next;
      next = void 0;
      if (prepared === void 0) return;
      if ("none" in prepared) {
        showError(el, prepared.none);
        log.error(prepared.none);
        return;
      }
      if (failures.length > 0) {
        showError(el, failures.join("\n"));
        return;
      }
      const controller = new AbortController();
      const ending = () => {
        if (drawn3 === current2) end();
      };
      signal5.addEventListener("abort", ending, { once: true });
      const current2 = {
        frontend: prepared.frontend,
        plugin: prepared.plugin,
        core,
        board: signal5,
        controller,
        off: () => {
          signal5.removeEventListener("abort", ending);
        },
        cleanup: void 0
      };
      drawn3 = current2;
      const note = [...el.childNodes];
      try {
        const rendered = await prepared.frontend.render({
          el,
          core,
          plugin: prepared.plugin,
          signal: controller.signal,
          args: prepared.args
        });
        for (const node of note) if (node.parentNode === el) node.remove();
        if (typeof rendered !== "function") return;
        if (controller.signal.aborted) attempt(rendered);
        else current2.cleanup = rendered;
      } catch (error) {
        if (controller.signal.aborted) return;
        const why = new Error(`The frontend of the plugin class "${idText(prepared.plugin)}" failed in render(): ${errorMessage(error)}`, {
          cause: error
        });
        showError(el, why.message);
        log.error(why);
      }
    },
    advanced(signal5) {
      const current2 = drawn3;
      if (current2?.board !== signal5 || current2.frontend.advanced === void 0) return void 0;
      const { frontend } = current2;
      return (args) => frontend.advanced?.(args) ?? (() => void 0);
    },
    async show(object2, signal5) {
      const current2 = drawn3;
      if (current2?.board !== signal5 || current2.frontend.show === void 0) return;
      try {
        await current2.frontend.show({ object: object2, el, core: current2.core });
      } catch (error) {
        if (current2.controller.signal.aborted) return;
        throw new Error(`The frontend of the plugin class "${idText(current2.plugin)}" failed in show(): ${errorMessage(error)}`, { cause: error });
      }
    }
  };
}

// srcts/core/start.ts
init_commands2();
init_protocol();
init_store2();
init_log2();
init_trace2();
init_internal();

// srcts/core/migrations.ts
init_log2();
init_internal();
function createMigrations(loader) {
  const known = /* @__PURE__ */ new Map();
  async function load(registryId2, module) {
    const pkg = registryId2.package;
    let migration;
    try {
      migration = migrationFromExports(await loader.load({ module }, pkg), module, pkg);
    } catch (error) {
      log.error(asError(error));
    }
    known.set(registryId2, { module, migration });
  }
  return {
    get: (registryId2) => known.get(registryId2)?.migration,
    async prepare(board, registry) {
      const needed = /* @__PURE__ */ new Map();
      for (const block of olderBlocks(board, registry)) {
        const entry = registry.get(block);
        if (entry === void 0 || known.get(block)?.module === entry.module) continue;
        needed.set(block, entry.module);
      }
      await Promise.all([...needed].map(([registryId2, module]) => load(registryId2, module)));
    }
  };
}
function olderBlocks(given, registry) {
  let json = given;
  if (typeof given === "string") {
    try {
      json = JSON.parse(given);
    } catch {
      return /* @__PURE__ */ new Set();
    }
  }
  const blocks = isObject(json) && isObject(json.board) ? json.board.blocks : void 0;
  const older = /* @__PURE__ */ new Set();
  if (!isObject(blocks)) return older;
  for (const block of Object.values(blocks)) {
    if (!isObject(block) || !isIdRecord(block.registry_id, true) || typeof block.version !== "number") continue;
    const registryId2 = internedRecord(block.registry_id);
    const version = registry.get(registryId2)?.version;
    if (version !== void 0 && block.version < version) older.add(registryId2);
  }
  return older;
}
function migrationFromExports(exports, module, pkg) {
  const { migrate: migrate2 } = moduleExports(exports, module, pkg);
  if (migrate2 === void 0) return void 0;
  if (typeof migrate2 !== "function") {
    throw new ModuleError(module, pkg, "exports a migrate that is no function.");
  }
  return migrate2;
}

// srcts/core/notifications.ts
init_log2();
init_internal();
var EVALUATE_PHASES = {
  expr: true,
  inputs: true,
  block_eval: true,
  result_summary: true
};
var NONE2 = Object.freeze([]);
var nothing = () => void 0;
function createNotifications(store, options = {}) {
  const { signal: signal5 } = options;
  const plugins2 = options.plugins ?? /* @__PURE__ */ new Map();
  const held4 = /* @__PURE__ */ new Map();
  const raised = /* @__PURE__ */ new Map();
  const again = /* @__PURE__ */ new Map();
  const statuses = /* @__PURE__ */ new Map();
  const requests = /* @__PURE__ */ new Map();
  const left2 = objectIds();
  const listeners = /* @__PURE__ */ new Set();
  let all = NONE2;
  let count3 = 0;
  let ended = false;
  const stops = [];
  function publish() {
    all = Object.freeze([...held4.values()]);
    announceTo(listeners, all);
  }
  function present(object2) {
    if (!("block" in object2 || "link" in object2 || "stack" in object2)) return true;
    if (!store.hasBoard()) return false;
    const board = store.board();
    if ("block" in object2) return Object.hasOwn(board.blocks, object2.block);
    if ("link" in object2) return Object.hasOwn(board.links, object2.link);
    return Object.hasOwn(board.stacks, object2.stack);
  }
  function known(object2) {
    if ("option" in object2) {
      const option = internedRecord(object2.option);
      return store.options.registered().has(option) || store.hasBoard() && nestedValue(store.board().options, option) !== void 0;
    }
    if ("plugin" in object2) return plugins2.has(internedRecord(object2.plugin));
    return present(object2);
  }
  const offStore = store.subscribe((change) => {
    if ("opened" in change) return;
    const { delta } = change;
    const removed = [
      ...(delta.blocks?.rm ?? []).map((block) => ({ block })),
      ...(delta.links?.rm ?? []).map((link) => ({ link })),
      ...(delta.stacks?.rm ?? []).map((stack) => ({ stack }))
    ];
    if (removed.length === 0) return;
    const gone = objectIds(removed);
    for (const object2 of removed) addObject(left2, object2);
    const goes = (object2) => object2 !== void 0 && hasObject(gone, object2);
    let moved = false;
    for (const [id2, notification] of held4) {
      if (!goes(notification.about) && !goes(notification.source.module?.object)) continue;
      held4.delete(id2);
      raised.delete(id2);
      moved = true;
    }
    for (const block of gone.blocks) statuses.delete(block);
    for (const [what, holding] of requests) {
      if (goes(holding.object)) requests.delete(what);
    }
    if (moved) publish();
  });
  stops.push(offStore);
  function end() {
    if (ended) return;
    ended = true;
    for (const stop of stops) stop();
    const had = held4.size > 0;
    held4.clear();
    raised.clear();
    again.clear();
    statuses.clear();
    requests.clear();
    left2.blocks.clear();
    left2.links.clear();
    left2.stacks.clear();
    if (had) publish();
    listeners.clear();
  }
  if (signal5?.aborted === true) end();
  else if (signal5 !== void 0) onAbort(signal5, end);
  function replace(before, next) {
    let moved = false;
    for (const id2 of before) {
      if (!next.has(id2) && held4.delete(id2)) moved = true;
    }
    for (const [id2, notification] of next) {
      const had = held4.get(id2);
      if (had !== void 0 && jsonEqual(had, notification)) continue;
      held4.set(id2, notification);
      moved = true;
    }
    return moved;
  }
  function fromStatus(block, status) {
    const about = { block };
    const next = /* @__PURE__ */ new Map();
    const add = (given) => {
      const id2 = JSON.stringify(["status", block, given.severity, given.source, given.message]);
      if (!next.has(id2)) next.set(id2, frozen(id2, { ...given, about }));
    };
    if (status !== void 0 && present(about)) {
      for (const condition of status.conditions) {
        add({ severity: condition.severity, message: condition.message, source: statusSource(condition) });
      }
      if (status.unsent !== null) {
        add({ severity: "error", message: status.unsent, source: { kind: "core", code: "evaluation_unsent" } });
      }
    }
    const moved = replace(statuses.get(block) ?? [], next);
    if (next.size === 0) statuses.delete(block);
    else statuses.set(block, [...next.keys()]);
    return moved;
  }
  const replied2 = (module, request, conditions, notifier) => {
    const about = module.object;
    const by = moduleCopy(module);
    const next = /* @__PURE__ */ new Map();
    for (const condition of conditions) {
      const source = { kind: "r", class: condition.class, request, module: by };
      const id2 = JSON.stringify(["request", condition.severity, source, condition.message]);
      if (!next.has(id2)) next.set(id2, frozen(id2, { severity: condition.severity, message: condition.message, source, about }));
    }
    if (notifier !== void 0) {
      handTo(notifier, [...next.values()]);
      return;
    }
    if (ended) return;
    if (!present(about)) {
      if (next.size > 0) {
        log.debug(`Core drops the notifications of R's reply to ${requested(request, module)} about ${named3(about)}, which the board does not hold.`);
      }
      next.clear();
    }
    const key = JSON.stringify([by, request]);
    const moved = replace(requests.get(key)?.ids ?? [], next);
    if (next.size === 0) requests.delete(key);
    else requests.set(key, { object: about, ids: [...next.keys()] });
    if (moved) publish();
  };
  const raise = (given) => {
    if (ended) return nothing;
    if (given.about !== void 0 && !present(given.about)) {
      log.debug(`Core drops a notification that core raised about ${named3(given.about)}, which the board does not hold.`);
      return nothing;
    }
    const id2 = raisedId(given);
    const token = {};
    const tokens = raised.get(id2) ?? /* @__PURE__ */ new Set();
    tokens.add(token);
    raised.set(id2, tokens);
    if (!held4.has(id2)) {
      held4.set(id2, frozen(id2, given));
      publish();
    }
    return () => {
      const holding = raised.get(id2);
      if (holding?.delete(token) !== true || holding.size > 0) return;
      raised.delete(id2);
      if (held4.delete(id2)) publish();
    };
  };
  const raiseAgain = (given, notifier) => {
    const id2 = raisedId(given);
    if (notifier !== void 0) {
      handTo(notifier, [frozen(id2, given)]);
      return;
    }
    again.get(id2)?.();
    const withdraw = raise(given);
    if (!ended) again.set(id2, withdraw);
  };
  const notify = (module, notification) => {
    const given = checkRaised(notification);
    if (ended) return nothing;
    const about = given.about === void 0 ? module.object : given.about ?? void 0;
    if (about !== void 0 && !known(about)) {
      if (hasObject(left2, about)) {
        log.debug(`Core drops a notification that ${raiser(module.object)} raised about ${named3(about)}, which has left the board.`);
      } else {
        log.error(`Core drops a notification that ${raiser(module.object)} raised about ${named3(about)}, ${unknown(about)}.`);
      }
      return nothing;
    }
    const id2 = `module-${String(++count3)}`;
    held4.set(
      id2,
      frozen(id2, {
        severity: given.severity,
        message: given.message,
        source: { kind: "module", module, code: given.code },
        ...about === void 0 ? {} : { about }
      })
    );
    publish();
    let withdrawn = false;
    return () => {
      if (withdrawn) return;
      withdrawn = true;
      if (held4.delete(id2)) publish();
    };
  };
  return {
    api: {
      notify(named5, notification) {
        const plugin = givenPluginClassId(named5, "A plugin's notification");
        const given = checkRaised(notification);
        if (ended) return nothing;
        if (!plugins2.has(plugin)) {
          log.error(`Core drops a notification that the plugin "${idText(plugin)}" raised, which the app does not run.`);
          return nothing;
        }
        return notify(sourceModule({ plugin }, plugin.package), given);
      },
      get: () => all,
      subscribe(fn) {
        const wrapped = (notifications) => {
          fn(notifications);
        };
        listeners.add(wrapped);
        return () => {
          listeners.delete(wrapped);
        };
      }
    },
    raise,
    raiseAgain,
    replied: replied2,
    notify,
    follow(scheduler) {
      if (ended) return;
      const heard = (blocks) => {
        let moved = false;
        for (const block of blocks) {
          if (fromStatus(block, scheduler.status(block))) moved = true;
        }
        if (moved) publish();
      };
      stops.push(scheduler.subscribe(heard));
      if (store.hasBoard()) heard(Object.keys(store.board().blocks));
    }
  };
}
function handTo(notifier, notifications) {
  try {
    notifier(Object.freeze(notifications));
  } catch (error) {
    log.error(asError(error));
  }
}
function raisedId(given) {
  return JSON.stringify([
    "raised",
    given.severity,
    given.message,
    sourceCopy(given.source),
    given.about === void 0 ? null : objectCopy(given.about)
  ]);
}
function statusSource(condition) {
  const { phase } = condition;
  return {
    kind: "r",
    class: condition.class,
    request: { type: "evaluate", ...isEvaluatePhase(phase) ? { phase } : {} }
  };
}
function isEvaluatePhase(phase) {
  return phase !== void 0 && Object.hasOwn(EVALUATE_PHASES, phase);
}
function named3(object2) {
  if ("block" in object2) return `the block "${object2.block}"`;
  if ("link" in object2) return `the link "${object2.link}"`;
  if ("stack" in object2) return `the stack "${object2.stack}"`;
  if ("option" in object2) return `the board option "${idText(object2.option)}"`;
  return `the plugin "${idText(object2.plugin)}"`;
}
function requested(request, module) {
  if (request.type === "evaluate") return "an evaluation";
  if (request.type === "output") return "an output";
  const renderer = request.type === "renderer" ? module.renderer : void 0;
  return renderer === void 0 ? `the request "${request.name}"` : `the request "${request.name}" of the renderer "${idText(renderer)}"`;
}
function raiser(object2) {
  return "plugin" in object2 ? named3(object2) : `a module of ${named3(object2)}`;
}
function unknown(object2) {
  if ("option" in object2) return "which no loaded package defines";
  if ("plugin" in object2) return "which the app does not run";
  return "which the board has never held";
}
function frozen(id2, given) {
  return deepFrozen({
    id: id2,
    severity: given.severity,
    message: given.message,
    source: sourceCopy(given.source),
    ...given.about === void 0 ? {} : { about: objectCopy(given.about) }
  });
}
function sourceCopy(source) {
  switch (source.kind) {
    case "r":
      return {
        kind: "r",
        class: [...source.class],
        request: { ...source.request },
        ...source.module === void 0 ? {} : { module: moduleCopy(source.module) }
      };
    case "core":
      return { kind: "core", code: source.code, ...source.module === void 0 ? {} : { module: moduleCopy(source.module) } };
    case "module":
      return { kind: "module", module: moduleCopy(source.module), code: source.code };
  }
}
function moduleCopy(module) {
  return sourceModule(moduleObjectCopy(module.object), module.package, module.renderer);
}
function objectCopy(object2) {
  if ("link" in object2) return { link: object2.link };
  if ("stack" in object2) return { stack: object2.stack };
  return moduleObjectCopy(object2);
}
function moduleObjectCopy(object2) {
  if ("block" in object2) return { block: object2.block };
  if ("option" in object2) return { option: internedRecord(object2.option) };
  return { plugin: internedRecord(object2.plugin) };
}
function deepFrozen(value2) {
  if (typeof value2 === "object" && value2 !== null) {
    for (const member of Object.values(value2)) deepFrozen(member);
    Object.freeze(value2);
  }
  return value2;
}

// srcts/core/start.ts
var CAPABILITIES = ["cancel", "interrupt", "progress"];
function start2(options) {
  const page = new AbortController();
  const alone = options.alone === true;
  const userPicks = createUserPicks(options.localStorage ?? pageLocalStorage());
  const starting = steps("start");
  let helloSent;
  let helloAnswered;
  let tracing = Promise.resolve();
  const fail = (error) => {
    fallBack();
    if (options.fail === void 0) log.error(error);
    else options.fail(error);
  };
  let logging2 = false;
  let first;
  let latest;
  const loaded = /* @__PURE__ */ new Map();
  let changed = [];
  let reloading;
  let running3;
  const holdsBoard = () => running3?.store.hasBoard() === true;
  let restarting;
  const nextRevision = counter();
  let settle2;
  const ready = new Promise((resolve, reject) => {
    settle2 = { resolve, reject };
  });
  ready.catch(() => void 0);
  const client = createClient(options.transport, {
    hello: () => {
      helloSent = performance.now();
      return { protocol: PROTOCOL_VERSION, capabilities: CAPABILITIES };
    },
    session(reply) {
      heard(reply);
    }
  });
  const blockrOptions = createBlockrOptions(client);
  const loader = createLoader({
    ...options.loader,
    modules: () => latest?.modules ?? {},
    changed: (pkg) => changed.find((c) => c.package === pkg)
  });
  const migrations = createMigrations(loader);
  function heard(reply) {
    helloAnswered = performance.now();
    if (page.signal.aborted) return;
    const error = helloError(reply);
    if (error !== void 0) {
      if (first === void 0) {
        settle2?.reject(error);
        fail(error);
      } else if (restarting !== void 0) {
        const waiting2 = restarting;
        restarting = void 0;
        waiting2.reject(error);
      } else {
        log.error(error);
      }
      return;
    }
    const hello = reply;
    if (!sameMajor(hello.protocol, PROTOCOL_VERSION)) {
      halt(
        new Error(
          `R speaks version ${hello.protocol} of the wire protocol, where this page speaks ${PROTOCOL_VERSION}. Reload the page, which then loads the client that R serves.`
        )
      );
      return;
    }
    if (first === void 0) {
      first = hello;
      adopt(hello);
      noteHello(starting);
      boot(hello, void 0, starting).then(
        ({ core }) => {
          starting.record(tracing);
          settle2?.resolve(core);
        },
        (failure) => {
          starting.record(tracing, failure);
          settle2?.reject(failure);
          if (!page.signal.aborted) fail(asError(failure));
        }
      );
      return;
    }
    changed = changedPackages(loaded, hello);
    askReload(running3?.notifications.raise);
    if (changed.length === 0) adopt(hello);
    if (restarting !== void 0) {
      const waiting2 = restarting;
      restarting = void 0;
      waiting2.resolve(latest ?? first);
      return;
    }
    running3?.scheduler.session();
  }
  function noteHello(opening2) {
    const end2 = helloAnswered ?? performance.now();
    opening2.noted("hello", helloSent ?? end2, end2);
  }
  function adopt(reply) {
    latest = reply;
    for (const [pkg, version] of Object.entries(reply.packages)) {
      loaded.set(pkg, version);
    }
  }
  function end(why) {
    page.abort();
    const waiting2 = restarting;
    restarting = void 0;
    waiting2?.reject(why);
  }
  function askReload(raise) {
    const before = reloading;
    reloading = changed.length > 0 && raise !== void 0 ? raise(reloadNotification(changed)) : void 0;
    before?.();
  }
  function halt(error) {
    end(error);
    settle2?.reject(error);
    fail(error);
  }
  async function boot(reply, later, opening2) {
    const controller = new AbortController();
    const { signal: signal5 } = controller;
    const ending = () => {
      controller.abort();
    };
    if (page.signal.aborted) ending();
    page.signal.addEventListener("abort", ending, { once: true });
    signal5.addEventListener(
      "abort",
      () => {
        page.signal.removeEventListener("abort", ending);
      },
      { once: true }
    );
    const [
      evaluationQueue,
      backgroundEvaluationDelay,
      gateVisibility,
      randId,
      logLevel2,
      logger,
      otelClientEndpoint,
      otelClientServiceName,
      picks,
      boardActionMenu
    ] = await Promise.all([
      blockrOptions.read("evaluation_queue"),
      blockrOptions.read("background_evaluation_delay"),
      blockrOptions.read("gate_visibility"),
      blockrOptions.read("rand_id"),
      blockrOptions.read("log_level"),
      blockrOptions.read("logger"),
      blockrOptions.read("otel_client_endpoint"),
      blockrOptions.read("otel_client_service_name"),
      blockrOptions.read("board_actions"),
      blockrOptions.read(MENU_OPTION)
    ]);
    if (!logging2) {
      const base = typeof document === "undefined" ? void 0 : document.baseURI;
      const settings = logSettings({ logLevel: logLevel2, logger, otelClientEndpoint }, base);
      const service = serviceName(otelClientServiceName);
      const sessionId = () => options.transport.sessionId?.();
      logging2 = true;
      setUpLogging(settings, service, sessionId, options.otel ?? noOtel);
      tracing = setUpTracing(tracesUrl(otelClientEndpoint, base), service, sessionId, options.otel ?? noOtel);
    }
    const drawing = options.showMenu !== void 0 || alone ? Promise.resolve(options.showMenu ?? NO_MENUS) : menuModule(loader, boardActionMenu);
    drawing.catch(() => void 0);
    const store = createStore({ hello: reply, signal: signal5, migration: (id2) => migrations.get(id2) });
    const notifications = createNotifications(store, { signal: signal5, plugins: appPlugins(reply) });
    const { raise } = notifications;
    askReload(raise);
    const commands = createCommands(store, {
      signal: signal5,
      lock: reply.lock,
      randId,
      blockrOption: (name2) => blockrOptions.read(name2)
    });
    const boardActions = createBoardActions({
      raise,
      preflight: (id2, args) => commands.preflight(id2, args),
      blockRegistry: () => store.blockRegistry()
    });
    const showMenu = await opening2.step("modules", async () => {
      await register(reply, store, commands, boardActions, signal5);
      return drawing;
    });
    boardActions.choosePlayers(alone ? void 0 : picks);
    const bound = later?.text === void 0 ? reply.bound : void 0;
    const scheduler = createScheduler({
      store,
      client,
      evaluationQueue,
      backgroundEvaluationDelay,
      gateVisibility,
      nextRevision,
      signal: signal5,
      ...bound === void 0 ? {} : { bound }
    });
    const { api: core, plugins: plugins2 } = createCore({
      store: {
        ...store,
        open: (text, opts) => reopen(text, controller, opts),
        check: (text) => afterMigrations(text ?? reply.board, store, () => store.check(text)),
        read: (text, opts) => readBoard(text, store, notifications, opts)
      },
      commands,
      boardActions,
      showMenu,
      showDialog: options.showDialog ?? showDialog,
      advanced: () => options.frontEnds?.advanced?.(signal5),
      scheduler,
      loader,
      blockrOptions,
      randId,
      lock: (first ?? reply).lock,
      plugins: appPlugins(reply),
      options: reply.options,
      notifications,
      signal: signal5,
      show: (object2) => options.frontEnds?.show(object2, signal5) ?? Promise.resolve(),
      userPicks,
      ...options.measure === void 0 ? {} : { measure: options.measure },
      ...options.frontEnds?.el === void 0 ? {} : { page: options.frontEnds.el }
    });
    running3 = { store, scheduler, core, notifications, controller };
    let dropped = [];
    let failure;
    if (later === void 0) {
      const asked = alone ? void 0 : await askStorage(reply, store, core, signal5, raise, opening2);
      const text = asked?.text;
      await migrations.prepare(text ?? reply.board, blockRegistry(reply));
      let opened = false;
      if (asked === void 0 || text === void 0) {
        dropped = await opening2.step("store.open", () => store.open());
      } else {
        try {
          dropped = await opening2.step("store.open", () => store.open(text));
          opened = true;
        } catch (error) {
          log.error(asError(error));
          raise(
            coreNotification(
              "board_open_failed",
              "error",
              `The board that the storage plugin "${idText(asked.plugin)}" named did not open, so core opens the board that R sent: ${errorMessage(error)}`,
              { module: sourceModule({ plugin: asked.plugin }, asked.plugin.package) }
            )
          );
          await migrations.prepare(reply.board, blockRegistry(reply));
          dropped = await opening2.step("store.open", () => store.open());
        }
      }
      if (asked !== void 0) tellOpened(asked, opened, raise);
    } else {
      try {
        await migrations.prepare(later.text ?? reply.board, blockRegistry(reply));
        dropped = await opening2.step("store.open", () => store.open(later.text));
      } catch (error) {
        failure = asError(error);
        try {
          await opening2.step("store.open", () => store.open(later.before));
        } catch (again) {
          log.error(asError(again));
          throw failure;
        }
        const why = `The board did not open, so core opened the board before it again: ${failure.message}`;
        log.debug(why);
        raise(coreNotification("board_open_failed", "error", why));
      }
    }
    if (dropped.length > 0) raise(droppedNotification(dropped, "opened"));
    if (alone) {
      try {
        await options.frontEnds?.card?.(core, signal5);
      } finally {
        scheduler.start();
      }
    } else {
      const front = plugins2.frontend();
      options.frontEnds?.prepare(
        front === void 0 ? { none: NO_FRONTEND } : { frontend: front.frontend, plugin: front.plugin, args: reply.frontend },
        signal5
      );
      const failures = await (front?.added ?? []);
      try {
        await opening2.step("render", async () => options.frontEnds?.render(core, signal5, failures));
      } finally {
        scheduler.start();
      }
    }
    await plugins2.start();
    if (failure !== void 0) throw failure;
    return { core, dropped };
  }
  async function register(reply, store, commands, boardActions, signal5) {
    const [classes2, options2] = await Promise.all([
      Promise.all([...appPlugins(reply)].map(([id2, entry]) => listed2(id2, entry, id2.package))),
      Promise.all(nestedEntries(reply.options).map(([id2, entry]) => listed2(id2, entry, id2.package)))
    ]);
    if (signal5.aborted) return;
    const failures = [];
    const refuse2 = ({ source, pkg }, what, why) => {
      failures.push(new ModuleError(source.module, pkg, `defines ${what} that core refuses: ${why}`));
    };
    for (const module of options2) {
      if ("failure" in module) {
        failures.push(module.failure);
        continue;
      }
      try {
        store.options.register({ ...module.def, id: module.id });
      } catch (error) {
        refuse2(module, "a board option", errorMessage(error));
      }
    }
    for (const module of classes2) {
      if ("failure" in module) {
        failures.push(module.failure);
        continue;
      }
      const { id: id2 } = module;
      let cls;
      try {
        cls = { ...module.def, id: id2 };
        store.plugins.register(cls);
        boardActions.register(id2, cls.boardActions, cls.roles);
      } catch (error) {
        refuse2(module, "a plugin class", errorMessage(error));
        continue;
      }
      const refused2 = [
        ...disagreements(cls, module.source),
        ...(cls.commands ?? []).flatMap((command2) => {
          try {
            commands.register(id2.package, command2);
            return [];
          } catch (error) {
            return [errorMessage(error)];
          }
        })
      ];
      if (refused2.length > 0) refuse2(module, "a plugin class", refused2.join(" "));
    }
    if (failures.length > 0) throw new Error([...failures.map(({ message }) => message), noBoard(failures.length)].join("\n"));
  }
  async function listed2(id2, source, pkg) {
    try {
      const at = source.css === void 0 ? { module: source.module } : { module: source.module, css: source.css };
      return { id: id2, source, pkg, def: listedDefault(await loader.load(at, pkg), source.module, pkg) };
    } catch (error) {
      return { id: id2, source, pkg, failure: asError(error) };
    }
  }
  async function askStorage(reply, store, core, signal5, raise, opening2) {
    if (reply.lock.load) return void 0;
    const classes2 = store.plugins.registered();
    const [plugin] = inRole(appPlugins(reply).keys(), (id2) => classes2.get(id2), "storage");
    const storage = plugin === void 0 ? void 0 : classes2.get(plugin)?.storage;
    if (plugin === void 0 || storage?.load === void 0) return void 0;
    const refuse2 = (error) => {
      log.error(error);
      raise(coreNotification("board_open_failed", "error", error.message, { module: sourceModule({ plugin }, plugin.package) }));
    };
    let given;
    try {
      given = await opening2.step("storage.load", async () => storage.load?.({ core, plugin, signal: signal5 }));
    } catch (error) {
      refuse2(
        new Error(`The load() of the storage plugin "${idText(plugin)}" failed, so core opens the board that R sent: ${errorMessage(error)}`, {
          cause: error
        })
      );
      return void 0;
    }
    if (given === void 0) return void 0;
    const kept = isObject(given) && typeof given.loaded === "function" ? { plugin, text: void 0, loaded: given.loaded } : void 0;
    if (!isObject(given) || typeof given.text !== "string") {
      refuse2(
        new Error(
          `The load() of the storage plugin "${idText(plugin)}" resolved with something other than an object that holds the text of a JSON board, so core opens the board that R sent.`
        )
      );
      return kept;
    }
    if (given.loaded !== void 0 && kept === void 0) {
      refuse2(
        new Error(
          `The load() of the storage plugin "${idText(plugin)}" resolved with something other than a function in loaded, so core opens the board that R sent.`
        )
      );
      return void 0;
    }
    const { text } = given;
    try {
      JSON.parse(text);
    } catch (error) {
      refuse2(
        new Error(`The storage plugin "${idText(plugin)}" named a board that holds no JSON, so core opens the board that R sent: ${errorMessage(error)}`)
      );
      return kept;
    }
    return { plugin, text, loaded: kept?.loaded };
  }
  function tellOpened(asked, opened, raise) {
    const { plugin } = asked;
    try {
      asked.loaded?.(opened);
    } catch (error) {
      const why = new Error(`The storage plugin "${idText(plugin)}" failed as core told it through loaded() whether its board opened: ${errorMessage(error)}`, {
        cause: error
      });
      log.error(why);
      raise(coreNotification("loaded_failed", "error", why.message, { module: sourceModule({ plugin }, plugin.package) }));
    }
  }
  async function afterMigrations(board, store, run) {
    await migrations.prepare(board, store.blockRegistry());
    return run();
  }
  async function readBoard(text, store, notifications, opts) {
    const notifier = givenNotifier(opts, "read()");
    const read = await afterMigrations(text, store, () => store.read(text));
    if (read.dropped.length > 0) notifications.raiseAgain(droppedNotification(read.dropped, "read"), notifier);
    return read;
  }
  let queue = Promise.resolve();
  function reopen(text, of, opts) {
    let notifier;
    try {
      notifier = givenNotifier(opts, "open()");
    } catch (error) {
      return Promise.reject(asError(error));
    }
    const opening2 = steps("open");
    const run = queue.then(() => reopening(text, of, opening2, notifier));
    queue = run.catch(() => void 0);
    return run;
  }
  async function reopening(text, of, opening2, notifier) {
    const refused2 = "The store refused to open the board";
    const current2 = running3;
    if (current2?.controller !== of || of.signal.aborted) {
      const error = new StoreError(refused2, ["Another board opened since, so this store opens no board."]);
      opening2.record(tracing, error);
      throw error;
    }
    if (!current2.store.hasBoard()) {
      const error = new StoreError(refused2, ["The store holds no board yet, so it opens none in place of it."]);
      opening2.record(tracing, error);
      throw error;
    }
    let before;
    try {
      try {
        await current2.core.store.check(text);
      } catch (error) {
        const why = errorMessage(error);
        log.debug(why);
        current2.notifications.raiseAgain(coreNotification("board_open_failed", "error", why), notifier);
        throw error;
      }
      before = current2.store.save();
    } catch (error) {
      opening2.record(tracing, error);
      throw error;
    }
    of.abort();
    running3 = void 0;
    try {
      const reply = await afresh();
      noteHello(opening2);
      const { dropped } = await boot(reply, { text, before }, opening2);
      opening2.record(tracing);
      return dropped;
    } catch (error) {
      opening2.record(tracing, error);
      if (!page.signal.aborted && !holdsBoard()) fail(asError(error));
      throw error;
    }
  }
  function afresh() {
    return new Promise((resolve, reject) => {
      if (page.signal.aborted) {
        reject(new Error("Core has stopped."));
        return;
      }
      restarting = { resolve, reject };
      client.hello();
    });
  }
  return {
    ready,
    core: () => running3?.core,
    stop() {
      end(new Error("Core has stopped."));
    }
  };
}
function helloError(reply) {
  if (reply.status !== "ok" || !("block_registry" in reply)) {
    const said = "conditions" in reply ? reply.conditions.map((c) => c.message).join(" ") : "";
    return new Error(`R replied ${reply.status} to the client's hello. ${said}`.trim());
  }
  return void 0;
}
var NO_FRONTEND = "The app runs no frontend that draws the board, since none of the app's plugins is a frontend.";
function noBoard(failed3) {
  return failed3 === 1 ? "Core opens no board without this module, since saving the board would lose what it holds for the module's plugin or board option." : "Core opens no board without these modules, since saving the board would lose what it holds for their plugins and board options.";
}
function changedPackages(loaded, reply) {
  return Object.entries(reply.packages).flatMap(([pkg, now]) => {
    const before = loaded.get(pkg);
    return before === void 0 || before === now ? [] : [{ package: pkg, loaded: before, now }];
  });
}
function reloadNotification(changed) {
  const versions = changed.map((c) => `${c.package} ${c.loaded} to ${c.now}`).join(", ");
  return coreNotification(
    "page_reload_needed",
    "warning",
    `R now runs other versions of packages than this page loaded (${versions}). Save the board, then reload the page.`
  );
}
function droppedNotification(dropped, how) {
  const packages = dropped.flatMap(({ about }) => "package" in about ? [about] : []);
  const blocks = dropped.flatMap(({ about, package: pkg }) => "block" in about ? [{ ...about, package: pkg }] : []);
  const plugins2 = dropped.flatMap(({ about }) => "plugin" in about ? [idText(about.plugin)] : []);
  const options = dropped.flatMap(({ about, package: pkg }) => "option" in about ? [{ ...about, package: pkg }] : []);
  const versions = (items) => items.map((item2) => `${item2.package} ${item2.version}`);
  const forBlocks = packages.filter((item2) => blocks.some((block) => block.package === item2.package));
  const forOptions = packages.filter((item2) => options.some((option) => option.package === item2.package));
  const others = packages.filter((item2) => !forBlocks.includes(item2) && !forOptions.includes(item2));
  const classes2 = blocks.filter((block) => !forBlocks.some((item2) => item2.package === block.package)).map((block) => idText(block.registry_id));
  const lacked = listing([...withNoun(versions(forBlocks), "package", "packages"), ...withNoun([...new Set(classes2)], "class", "classes")]);
  const userOptions = options.filter((option) => option.scope === "user");
  const lackedOptions = options.filter(
    (option) => !userOptions.includes(option) && forOptions.some((item2) => item2.package === option.package)
  );
  const otherOptions = options.filter((option) => !userOptions.includes(option) && !lackedOptions.includes(option));
  const went = (names, one2, several, why) => {
    if (names.length === 0) return [];
    const many = names.length > 1;
    const what = `${many ? several : one2} ${quoted(names)}`;
    return [how === "opened" ? `The board opened without the ${what}, since ${why(many)}.` : `The ${what} ${many ? "were" : "was"} left out, since ${why(many)}.`];
  };
  const lines = [
    ...went(blocks.map((block) => block.name), "block", "blocks", () => `this app lacks ${lacked}`),
    ...went(plugins2, "state of the plugin", "states of the plugins", (many) => `this app does not run ${many ? "them" : "it"}`),
    ...went(
      lackedOptions.map((option) => idText(option.option)),
      "value of the board option",
      "values of the board options",
      () => `this app lacks ${listing(withNoun(versions(forOptions), "package", "packages"))}`
    ),
    ...went(
      otherOptions.map((option) => idText(option.option)),
      "value of the board option",
      "values of the board options",
      (many) => `no package of this app defines ${many ? "them" : "it"}`
    ),
    ...went(
      userOptions.map((option) => idText(option.option)),
      "value of the board option",
      "values of the board options",
      (many) => `${many ? "they keep their" : "it keeps its"} value with the user, in the browser`
    ),
    ...withNoun(versions(others), "package", "packages").map((what) => `This app lacks ${what}.`)
  ];
  return coreNotification("board_objects_dropped", "warning", lines.join("\n"));
}
function withNoun(names, one2, several) {
  return names.length === 0 ? [] : [`the ${names.length > 1 ? several : one2} ${listing(names)}`];
}
function listedDefault(exports, module, pkg) {
  const def = moduleExports(exports, module, pkg).default;
  if (!isObject(def)) {
    throw new ModuleError(module, pkg, "has no default export, an object.");
  }
  return def;
}
function noOtel() {
  return Promise.reject(new Error("Core was given no OpenTelemetry module to send log records or spans with."));
}

// srcts/stubs/core.ts
init_log2();

// srcts/modules/basic/index.tsx
import { flushSync as flushSync7 } from "react-dom";
import { createRoot as createRoot4 } from "react-dom/client";

// srcts/components/notifications.tsx
import { jsx as jsx12 } from "react/jsx-runtime";

// srcts/components/block-icon.tsx
import { Focusable, Tooltip, TooltipTrigger } from "@blockr/ui";
import { Fragment, jsx as jsx13, jsxs as jsxs10 } from "react/jsx-runtime";
function BlockIcon({ core, registryId: registryId2, size, tooltip = false, className = "" }) {
  const entry = core.blockRegistry().get(registryId2);
  const category = entry === void 0 || entry.category === "" ? UNCATEGORIZED2 : entry.category;
  const style = { color: `var(${categoryVariable(category)}, var(${categoryVariable(UNCATEGORIZED2)}))` };
  const props = {
    "data-category": category,
    "data-size": size,
    style,
    dangerouslySetInnerHTML: { __html: entry?.icon ?? "" }
  };
  if (!tooltip) return /* @__PURE__ */ jsx13("span", { ...props, "aria-hidden": "true", className: `${SQUARE} ${SIZES[size]} ${className}` });
  const name2 = entry?.name ?? registryId2.id;
  const pkg = registryId2.package;
  return /* @__PURE__ */ jsxs10(TooltipTrigger, { children: [
    /* @__PURE__ */ jsx13(Focusable, { children: /* @__PURE__ */ jsx13(
      "span",
      {
        ...props,
        role: "img",
        "aria-label": pkg === null ? name2 : `${name2}, ${pkg}`,
        className: `${SQUARE} ${FOCUS} ${SIZES[size]} ${className}`
      }
    ) }),
    /* @__PURE__ */ jsxs10(Tooltip, { children: [
      name2,
      pkg === null ? null : /* @__PURE__ */ jsxs10(Fragment, { children: [
        " ",
        /* @__PURE__ */ jsx13("span", { className: BADGE2, children: pkg })
      ] })
    ] })
  ] });
}
var UNCATEGORIZED2 = "uncategorized";
function categoryVariable(category) {
  let name2 = "";
  for (const char of category) {
    name2 += /^[A-Za-z0-9_-]$/.test(char) ? char : `\\${(char.codePointAt(0) ?? 0).toString(16)} `;
  }
  return `--bc-color-category-${name2}`;
}
var SQUARE = "bc:inline-flex bc:shrink-0 bc:items-center bc:justify-center bc:bg-current/18 bc:*:size-[1em]";
var FOCUS = "bc:outline-none bc:focus-visible:outline-2 bc:focus-visible:outline-offset-2 bc:focus-visible:outline-ring";
var SIZES = {
  16: "bc:size-[16px] bc:rounded-[4px] bc:text-[10px]",
  20: "bc:size-[20px] bc:rounded-[5px] bc:text-[12px]",
  24: "bc:size-[24px] bc:rounded-[6px] bc:text-[14px]",
  32: "bc:size-[32px] bc:rounded-[8px] bc:text-[18px]"
};
var BADGE2 = "bc:ml-1 bc:rounded-sm bc:bg-muted bc:px-1 bc:text-muted-foreground";

// srcts/components/status-dot.tsx
init_react();
import { Focusable as Focusable2, Tooltip as Tooltip2, TooltipTrigger as TooltipTrigger2 } from "@blockr/ui";
import { jsx as jsx14, jsxs as jsxs11 } from "react/jsx-runtime";
function StatusDot({ core, block, className = "" }) {
  const status = useStatus(core, block);
  const notified = useNotified(core, { block });
  const dot = statusDot(status, notified);
  if (dot === null) return null;
  return /* @__PURE__ */ jsxs11(TooltipTrigger2, { children: [
    /* @__PURE__ */ jsx14(Focusable2, { children: /* @__PURE__ */ jsx14(
      "span",
      {
        role: "img",
        "aria-label": dot.tooltip,
        "data-status": dot.status,
        "data-ring": dot.ring ? "" : void 0,
        className: `${DOT} ${dot.ring ? RING : FILLED} ${dot.tone} ${className}`
      }
    ) }),
    /* @__PURE__ */ jsx14(Tooltip2, { children: dot.tooltip })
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
import { useRef as useRef5, useState as useState12 } from "react";
import { TextField as TextField5 } from "@blockr/ui";
import { jsx as jsx15 } from "react/jsx-runtime";
function NameField({ label, name: name2, className, onSubmit, onDone }) {
  const [text, setText] = useState12(name2);
  const [refused2, setRefused] = useState12(false);
  const done = useRef5(false);
  function finish(submit, keyboard) {
    if (done.current) return;
    done.current = true;
    const trimmed = text.trim();
    if (submit && trimmed !== "" && trimmed !== name2) onSubmit(trimmed);
    onDone(keyboard);
  }
  return /* @__PURE__ */ jsx15(
    TextField5,
    {
      "aria-label": label,
      value: text,
      autoFocus: true,
      spellCheck: "false",
      className: className ?? "bc:min-w-40",
      isInvalid: refused2,
      errorMessage: "A name cannot be empty.",
      onChange: (value2) => {
        setText(value2);
        if (value2.trim() !== "") setRefused(false);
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
init_internal();
import { ToastQueue } from "@blockr/ui";
var SHOWN_FOR = 5e3;
function createToasts(notifications, toasted2) {
  const queue = new ToastQueue();
  const keys = /* @__PURE__ */ new Map();
  const gone = /* @__PURE__ */ new Set();
  function update() {
    const heard = notifications.get();
    const shown2 = new Set(heard.filter(toasted2).map((notification) => notification.id));
    for (const [id2, key] of keys) {
      if (shown2.has(id2)) continue;
      keys.delete(id2);
      queue.close(key);
    }
    const holding = new Set(heard.map((notification) => notification.id));
    for (const id2 of gone) {
      if (!holding.has(id2)) gone.delete(id2);
    }
    for (const notification of heard) {
      const { id: id2 } = notification;
      if (!shown2.has(id2) || gone.has(id2) || keys.has(id2)) continue;
      const key = queue.add(notification, {
        timeout: notification.severity === "message" ? SHOWN_FOR : void 0,
        // A toast that faded or that the user closed, rather than one that the
        // store closed, which no longer has its key.
        onClose: () => {
          if (keys.get(id2) !== key) return;
          keys.delete(id2);
          gone.add(id2);
        }
      });
      keys.set(id2, key);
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
  const block = (id2) => `"${own(board.blocks, id2)?.name ?? id2}"`;
  if ("block" in about) return `Block ${block(about.block)}`;
  const link = own(board.links, about.link);
  return link === void 0 ? `Link "${about.link}"` : `Link from ${block(link.from)} to ${block(link.to)}`;
}
function isReload(notification) {
  return notification.source.kind === "core" && notification.source.code === "page_reload_needed";
}

// srcts/modules/basic/index.tsx
init_react();

// srcts/modules/basic/board.tsx
init_card();
import { useCallback as useCallback6, useMemo as useMemo5, useState as useState14 } from "react";
import { Button as Button9, Icon as Icon5, Text as Text4, Toast, ToastContent, ToastRegion } from "@blockr/ui";
init_icons();
init_react();
init_ui2();

// srcts/modules/basic/card.tsx
init_card();
import { memo, useCallback as useCallback3, useLayoutEffect as useLayoutEffect3, useRef as useRef6, useSyncExternalStore as useSyncExternalStore3 } from "react";
import { Disclosure, DisclosureHeader, DisclosurePanel } from "@blockr/ui";
init_react();
init_ui2();
init_internal();

// srcts/modules/basic/context.ts
import { createContext, useContext } from "react";
var FrontEndContext = createContext(null);
function useFrontEnd() {
  const given = useContext(FrontEndContext);
  if (given === null) throw new Error("A component of the basic frontend is drawn outside of it.");
  return given;
}

// srcts/modules/basic/card.tsx
import { jsx as jsx16, jsxs as jsxs12 } from "react/jsx-runtime";
var BlockCard = memo(function BlockCard2({ id: id2, block }) {
  const front = useFrontEnd();
  const { core, inView: inView2 } = front;
  const status = useStatus(core, id2);
  const notified = useNotified(core, { block: id2 });
  const footer = useFooter(status, notified);
  const sized = useSized(status);
  const ref = useRef6(null);
  useLayoutEffect3(() => {
    const el = ref.current;
    return el === null ? void 0 : inView2.watch({ block: id2 }, el);
  }, [inView2, id2]);
  const mountUi = useCallback3((el) => core.mountBlock(el, id2), [core, id2]);
  const mountOutput2 = useCallback3((el) => core.mountOutput(el, id2), [core, id2]);
  const focus = useCallback3(() => {
    if (core.focus.get() !== id2) core.focus.set(id2);
  }, [core, id2]);
  const inputs = !core.store.locked(id2);
  const entry = core.blockRegistry().get(block.registry_id);
  const ready = status?.status === "ready";
  const offered = core.boardActions.on({ block: id2 }).length > 0;
  return /* @__PURE__ */ jsxs12(
    "article",
    {
      ref,
      "aria-label": block.name,
      className: `${classes.card} bc:grid bc:min-w-0 bc:gap-3 bc:rounded-lg bc:border bc:border-border bc:p-3`,
      onPointerDown: focus,
      onFocus: focus,
      children: [
        /* @__PURE__ */ jsxs12("header", { className: "bc:flex bc:flex-wrap bc:items-center bc:gap-2", children: [
          /* @__PURE__ */ jsxs12("span", { className: "bc:relative bc:inline-flex bc:shrink-0", children: [
            /* @__PURE__ */ jsx16(BlockIcon, { core, registryId: block.registry_id, size: 32 }),
            /* @__PURE__ */ jsx16(StatusDot, { core, block: id2, className: "bc:absolute bc:-bottom-[2px] bc:-right-[2px]" })
          ] }),
          /* @__PURE__ */ jsx16("h3", { className: classes.heading, children: block.name }),
          /* @__PURE__ */ jsx16("span", { className: "bc:text-xs bc:text-muted-foreground", children: entry?.name ?? idText(block.registry_id) }),
          offered ? /* @__PURE__ */ jsx16("div", { className: "bc:ml-auto bc:flex bc:items-center bc:gap-1", children: /* @__PURE__ */ jsx16(
            ActionsButton,
            {
              label: `Actions of ${block.name}`,
              open: (el, closed) => {
                core.boardActions.menu({ block: id2 }, { el, anchor: el.getBoundingClientRect(), closed });
              }
            }
          ) }) : null
        ] }),
        inputs ? /* @__PURE__ */ jsx16(Mounted, { mount: mountUi, label: "Inputs", className: "bc:min-w-0" }) : null,
        /* @__PURE__ */ jsxs12(
          "div",
          {
            className: `bc:min-w-0 ${sized ? "bc:flex bc:h-104 bc:min-h-24 bc:resize-y bc:flex-col bc:gap-2 bc:overflow-hidden" : ""}`,
            children: [
              /* @__PURE__ */ jsx16(
                Mounted,
                {
                  mount: mountOutput2,
                  label: "Output",
                  data: { "data-ready": String(ready) },
                  className: `bc:min-w-0 bc:transition-opacity ${ready ? "" : "bc:opacity-50 bc:grayscale"} ${sized ? "bc:min-h-0 bc:flex-1 bc:overflow-auto" : "bc:h-0 bc:overflow-hidden"}`
                }
              ),
              sized ? /* @__PURE__ */ jsx16(Footer, { ...footer }) : null
            ]
          }
        ),
        /* @__PURE__ */ jsx16(Pills, { ...footer }),
        /* @__PURE__ */ jsx16(Banners, { ...footer })
      ]
    }
  );
});
function StackGroup({ id: id2, stack, children }) {
  const { groups } = useFrontEnd();
  const collapsed = useSyncExternalStore3(groups.subscribe, () => groups.collapsed(id2));
  const color2 = stack.color ?? void 0;
  return /* @__PURE__ */ jsx16(
    "section",
    {
      "aria-label": stack.name,
      className: "bc:rounded-xl bc:border-2 bc:border-border bc:p-3",
      style: color2 === void 0 ? void 0 : { borderColor: color2 },
      children: /* @__PURE__ */ jsxs12(
        Disclosure,
        {
          isExpanded: !collapsed,
          onExpandedChange: (expanded) => {
            groups.collapse(id2, !expanded);
          },
          children: [
            /* @__PURE__ */ jsx16(DisclosureHeader, { children: stack.name }),
            /* @__PURE__ */ jsx16(DisclosurePanel, { children: /* @__PURE__ */ jsx16("div", { hidden: collapsed, children: /* @__PURE__ */ jsx16("div", { className: "bc:grid bc:gap-3 bc:pt-3", children }) }) })
          ]
        }
      )
    }
  );
}

// srcts/modules/basic/layout.ts
function layoutItems(board) {
  const stackByBlock = /* @__PURE__ */ new Map();
  for (const [id2, stack] of Object.entries(board.stacks)) {
    for (const block of stack.blocks) stackByBlock.set(block, id2);
  }
  const items = [];
  const placed2 = /* @__PURE__ */ new Set();
  for (const block of Object.keys(board.blocks)) {
    const stack = stackByBlock.get(block);
    if (stack === void 0) {
      items.push({ block });
    } else if (!placed2.has(stack)) {
      placed2.add(stack);
      items.push({ stack, blocks: stackBlocks(board, stack) });
    }
  }
  for (const stack of Object.keys(board.stacks)) {
    if (!placed2.has(stack)) items.push({ stack, blocks: [] });
  }
  return items;
}
function stackBlocks(board, stack) {
  return (board.stacks[stack]?.blocks ?? []).filter((block) => Object.hasOwn(board.blocks, block));
}

// srcts/modules/basic/options.tsx
init_card();
init_react();
init_ui2();
init_internal();
import { useCallback as useCallback4 } from "react";

// srcts/modules/basic/ui.tsx
init_ui2();
import { Button as Button8, Dialog as SdkDialog, Heading as Heading2, Modal as Modal2 } from "@blockr/ui";
import { jsx as jsx17, jsxs as jsxs13 } from "react/jsx-runtime";
function Dialog2({
  title,
  onClose,
  children
}) {
  return /* @__PURE__ */ jsx17(
    Modal2,
    {
      isOpen: true,
      onOpenChange: (open) => {
        if (!open) onClose();
      },
      children: /* @__PURE__ */ jsx17(SdkDialog, { children: /* @__PURE__ */ jsxs13("div", { className: "bc:grid bc:gap-3", children: [
        /* @__PURE__ */ jsxs13("div", { className: "bc:flex bc:items-center bc:justify-between bc:gap-2", children: [
          /* @__PURE__ */ jsx17(Heading2, { slot: "title", className: classes.heading, children: title }),
          /* @__PURE__ */ jsx17(Button8, { variant: "secondary", onPress: onClose, children: "Close" })
        ] }),
        children
      ] }) })
    }
  );
}

// srcts/modules/basic/options.tsx
import { jsx as jsx18, jsxs as jsxs14 } from "react/jsx-runtime";
function OptionsDialog({ onClose }) {
  const { core } = useFrontEnd();
  const board = useBoard(core);
  const held4 = [...core.options.registered()].filter(([id2]) => nestedValue(board.options, id2) !== void 0);
  held4.sort(
    ([a, x], [b, y]) => x.category.localeCompare(y.category) || x.label.localeCompare(y.label) || a.package.localeCompare(b.package) || a.id.localeCompare(b.id)
  );
  const categories = /* @__PURE__ */ new Map();
  for (const [id2, def] of held4) {
    categories.set(def.category, [...categories.get(def.category) ?? [], id2]);
  }
  return /* @__PURE__ */ jsx18(Dialog2, { title: "Board options", onClose, children: categories.size === 0 ? /* @__PURE__ */ jsx18("p", { className: classes.hint, children: "The board holds no board options." }) : /* @__PURE__ */ jsx18("div", { className: "bc:grid bc:divide-y bc:divide-border", children: [...categories].map(([category, ids2]) => /* @__PURE__ */ jsxs14("section", { "aria-label": category, className: "bc:grid bc:gap-2 bc:py-4 bc:first:pt-0 bc:last:pb-0", children: [
    /* @__PURE__ */ jsx18("h3", { className: "bc:m-0 bc:text-xs bc:font-semibold bc:uppercase bc:tracking-wide bc:text-muted-foreground", children: category }),
    ids2.map((id2) => /* @__PURE__ */ jsx18(OptionUi, { id: id2 }, idNumber(id2)))
  ] }, category)) }) });
}
function OptionUi({ id: id2 }) {
  const { core } = useFrontEnd();
  const mount2 = useCallback4((el) => core.mountOption(el, id2), [core, id2]);
  return /* @__PURE__ */ jsx18(Mounted, { mount: mount2 });
}

// srcts/modules/basic/plugins.tsx
init_card();
init_react();
init_ui2();
init_internal();
import { useCallback as useCallback5, useLayoutEffect as useLayoutEffect4, useRef as useRef7, useSyncExternalStore as useSyncExternalStore4 } from "react";
import { Disclosure as Disclosure2, DisclosureHeader as DisclosureHeader2, DisclosurePanel as DisclosurePanel2 } from "@blockr/ui";
import { jsx as jsx19, jsxs as jsxs15 } from "react/jsx-runtime";
function createSections() {
  const collapsed = /* @__PURE__ */ new Set();
  const listeners = /* @__PURE__ */ new Set();
  return {
    collapsed: (id2) => collapsed.has(id2),
    collapse(id2, collapse) {
      if (collapsed.has(id2) === collapse) return;
      if (collapse) collapsed.add(id2);
      else collapsed.delete(id2);
      for (const fn of [...listeners]) fn();
    },
    subscribe(fn) {
      const wrapped = () => {
        fn();
      };
      listeners.add(wrapped);
      return () => {
        listeners.delete(wrapped);
      };
    }
  };
}
function hasSection(core, plugin) {
  return core.plugins.appPlugins().has(plugin) && core.plugins.pluginClass(plugin).ui !== void 0;
}
function placed(core) {
  return [...core.plugins.appPlugins()].filter(([id2]) => hasSection(core, id2));
}
function Plugins() {
  const { core } = useFrontEnd();
  const shown2 = placed(core);
  if (shown2.length === 0) return null;
  return /* @__PURE__ */ jsx19(
    "aside",
    {
      "aria-label": "Plugins",
      className: "bc:grid bc:min-w-0 bc:content-start bc:gap-4 bc:md:sticky bc:md:top-4 bc:md:max-h-[calc(100dvh-2rem)] bc:md:w-1/3 bc:md:min-w-md bc:md:shrink-0 bc:md:overflow-auto",
      children: shown2.map(([id2, plugin]) => /* @__PURE__ */ jsx19(PluginSection, { id: id2, plugin }, idNumber(id2)))
    }
  );
}
function PluginSection({ id: id2, plugin }) {
  const { core, inView: inView2, sections } = useFrontEnd();
  const notified = useNotified(core, { plugin: id2 });
  const pills = usePills(notified);
  const collapsed = useSyncExternalStore4(sections.subscribe, () => sections.collapsed(id2));
  const ref = useRef7(null);
  useLayoutEffect4(() => {
    const el = ref.current;
    return el === null ? void 0 : inView2.watch({ plugin: id2 }, el);
  }, [inView2, id2]);
  const mount2 = useCallback5((el) => core.mountPlugin(el, id2), [core, id2]);
  return /* @__PURE__ */ jsx19(
    "section",
    {
      "aria-label": plugin.name,
      className: `${classes.card} bc:min-w-0 bc:rounded-lg bc:border bc:border-border bc:p-3`,
      children: /* @__PURE__ */ jsxs15(
        Disclosure2,
        {
          isExpanded: !collapsed,
          onExpandedChange: (expanded) => {
            sections.collapse(id2, !expanded);
          },
          children: [
            /* @__PURE__ */ jsxs15("div", { className: "bc:grid bc:min-w-0 bc:gap-3", children: [
              /* @__PURE__ */ jsxs15("div", { className: "bc:flex bc:flex-wrap bc:items-center bc:gap-2", children: [
                /* @__PURE__ */ jsx19(DisclosureHeader2, { children: plugin.name }),
                /* @__PURE__ */ jsx19(Pills, { ...pills, className: "" })
              ] }),
              /* @__PURE__ */ jsx19(Banners, { ...pills })
            ] }),
            /* @__PURE__ */ jsx19(DisclosurePanel2, { className: "bc:min-w-0", children: /* @__PURE__ */ jsx19("div", { ref, hidden: collapsed, className: "bc:min-w-0 bc:pt-3", children: /* @__PURE__ */ jsx19(Mounted, { mount: mount2, className: "bc:min-w-0" }) }) })
          ]
        }
      )
    }
  );
}

// srcts/modules/basic/toolbar.tsx
import { useEffect as useEffect2, useId as useId2, useRef as useRef8, useState as useState13 } from "react";
import {
  Button as SdkButton,
  Focusable as Focusable3,
  Icon as Icon4,
  Keyboard,
  Menu,
  MenuItem,
  MenuTrigger,
  Separator,
  SubmenuTrigger,
  Text as Text3,
  Toolbar as SdkToolbar,
  Tooltip as Tooltip3,
  TooltipTrigger as TooltipTrigger3
} from "@blockr/ui";
init_icons();
init_react();
init_internal();
import { Fragment as Fragment2, jsx as jsx20, jsxs as jsxs16 } from "react/jsx-runtime";
function Toolbar({ board, showOptions }) {
  const { core } = useFrontEnd();
  const { canUndo, canRedo } = useHistory(core);
  const [renaming, setRenaming] = useState13(false);
  const renameButton = useRef8(null);
  const refocus = useRef8(false);
  const locked2 = core.lock.board;
  useEffect2(() => {
    if (renaming || !refocus.current) return;
    refocus.current = false;
    renameButton.current?.focus({ preventScroll: true });
  }, [renaming]);
  function step2(back) {
    try {
      if (back) core.store.undo();
      else core.store.redo();
    } catch {
    }
  }
  return /* @__PURE__ */ jsxs16("header", { className: "bc:flex bc:flex-wrap bc:items-center bc:gap-2 bc:border-b bc:border-border bc:pb-3", children: [
    renaming ? /* @__PURE__ */ jsx20(
      NameField,
      {
        label: "Board name",
        name: board.name,
        onSubmit: (name2) => {
          void runCommand(core, core.id("blockr.core", "change_board"), { name: name2 });
        },
        onDone: (keyboard) => {
          refocus.current = keyboard;
          setRenaming(false);
        }
      }
    ) : /* @__PURE__ */ jsx20("h1", { className: "bc:m-0 bc:font-sans bc:text-lg bc:font-semibold", children: board.name }),
    locked2 || renaming ? null : /* @__PURE__ */ jsx20(
      SdkButton,
      {
        ref: renameButton,
        variant: "quiet",
        "aria-label": "Rename board",
        onPress: () => {
          setRenaming(true);
        },
        children: "Rename"
      }
    ),
    /* @__PURE__ */ jsxs16(SdkToolbar, { "aria-label": "Board", className: "bc:ml-auto", children: [
      /* @__PURE__ */ jsx20(StorageControls, {}),
      /* @__PURE__ */ jsx20(
        SdkButton,
        {
          variant: "secondary",
          isDisabled: !canUndo,
          "aria-keyshortcuts": ariaShortcuts(UNDO_SHORTCUTS),
          onPress: () => {
            step2(true);
          },
          children: "Undo"
        }
      ),
      /* @__PURE__ */ jsx20(
        SdkButton,
        {
          variant: "secondary",
          isDisabled: !canRedo,
          "aria-keyshortcuts": ariaShortcuts(REDO_SHORTCUTS),
          onPress: () => {
            step2(false);
          },
          children: "Redo"
        }
      ),
      /* @__PURE__ */ jsx20(Separator, { orientation: "vertical" }),
      /* @__PURE__ */ jsx20(
        SdkButton,
        {
          variant: "secondary",
          onPress: () => {
            showOptions();
          },
          children: "Options"
        }
      )
    ] })
  ] });
}
function StorageControls() {
  const { core } = useFrontEnd();
  const drawn3 = useStorageControls(core);
  const failure = drawn3?.failure;
  if (drawn3 === void 0 || failure === void 0 && drawn3.controls.length === 0) return null;
  return /* @__PURE__ */ jsxs16(Fragment2, { children: [
    failure !== void 0 ? /* @__PURE__ */ jsx20("span", { role: "alert", className: "bc:font-sans bc:text-sm bc:text-destructive-text", children: /* @__PURE__ */ jsx20(Tipped, { tooltip: failure.message, children: "Storage failed" }) }) : drawn3.controls.map((control) => /* @__PURE__ */ jsx20(Control, { control }, control.id)),
    /* @__PURE__ */ jsx20(Separator, { orientation: "vertical" })
  ] });
}
function Control({ control }) {
  switch (control.kind) {
    case "button":
      return /* @__PURE__ */ jsx20(StorageButton, { button: control });
    case "menu":
      return /* @__PURE__ */ jsx20(StorageMenu, { label: control.label, items: control.items });
    case "status":
      return /* @__PURE__ */ jsx20("span", { role: "status", className: "bc:font-sans bc:text-sm bc:text-muted-foreground", children: /* @__PURE__ */ jsx20(Tipped, { tooltip: control.tooltip, children: control.text }) });
  }
}
function StorageButton({ button }) {
  const { core } = useFrontEnd();
  const reason = useId2();
  const off = button.disabled === true;
  const drawn3 = /* @__PURE__ */ jsx20(
    SdkButton,
    {
      variant: "secondary",
      isDisabled: off,
      "aria-keyshortcuts": ariaShortcuts(button.shortcut),
      "aria-describedby": off && button.tooltip !== void 0 ? reason : void 0,
      onPress: () => {
        void runButton(core, button);
      },
      children: button.label
    }
  );
  if (button.tooltip === void 0) return drawn3;
  if (off) {
    return /* @__PURE__ */ jsxs16(Fragment2, { children: [
      drawn3,
      /* @__PURE__ */ jsx20("span", { id: reason, className: "bc:font-sans bc:text-sm bc:text-muted-foreground", children: button.tooltip })
    ] });
  }
  return /* @__PURE__ */ jsxs16(TooltipTrigger3, { children: [
    drawn3,
    /* @__PURE__ */ jsx20(Tooltip3, { children: button.tooltip })
  ] });
}
function Tipped({ tooltip, children }) {
  if (tooltip === void 0) return /* @__PURE__ */ jsx20(Fragment2, { children });
  return /* @__PURE__ */ jsxs16(TooltipTrigger3, { children: [
    /* @__PURE__ */ jsx20(Focusable3, { children: /* @__PURE__ */ jsx20("span", { role: "button", tabIndex: 0, className: "bc:cursor-default bc:rounded-sm bc:outline-none bc:focus-visible:outline-2 bc:focus-visible:outline-ring", children }) }),
    /* @__PURE__ */ jsx20(Tooltip3, { children: tooltip })
  ] });
}
function StorageMenu({ label, items }) {
  const { core } = useFrontEnd();
  const mac = onMac(window);
  return /* @__PURE__ */ jsxs16(MenuTrigger, { placement: "bottom end", children: [
    /* @__PURE__ */ jsxs16(SdkButton, { variant: "secondary", children: [
      label,
      /* @__PURE__ */ jsx20(Icon4, { icon: ChevronDown, size: 12 })
    ] }),
    /* @__PURE__ */ jsx20(Menu, { "aria-label": label, children: entries(items, core, mac) })
  ] });
}
function entries(items, core, mac) {
  return items.map((item2) => {
    if (item2.kind === "menu") {
      return /* @__PURE__ */ jsxs16(SubmenuTrigger, { children: [
        /* @__PURE__ */ jsx20(MenuItem, { id: item2.id, textValue: item2.label, children: item2.label }),
        /* @__PURE__ */ jsx20(Menu, { "aria-label": item2.label, children: entries(item2.items, core, mac) })
      ] }, item2.id);
    }
    const label = item2.kind === "button" ? item2.label : item2.text;
    const shortcut = item2.kind === "button" ? shortcutLabel(item2.shortcut, mac) : void 0;
    return /* @__PURE__ */ jsxs16(
      MenuItem,
      {
        id: item2.id,
        textValue: label,
        isDisabled: item2.kind === "status" || item2.disabled,
        onAction: item2.kind === "button" ? () => {
          void runButton(core, item2);
        } : void 0,
        children: [
          /* @__PURE__ */ jsx20(Text3, { slot: "label", children: label }),
          item2.tooltip === void 0 ? null : /* @__PURE__ */ jsx20(Text3, { slot: "description", children: item2.tooltip }),
          shortcut === void 0 ? null : /* @__PURE__ */ jsx20(Keyboard, { children: shortcut })
        ]
      },
      item2.id
    );
  });
}

// srcts/modules/basic/board.tsx
import { jsx as jsx21, jsxs as jsxs17 } from "react/jsx-runtime";
function BasicBoard({ front }) {
  return /* @__PURE__ */ jsx21(FrontEndContext, { value: front, children: /* @__PURE__ */ jsx21(Page, {}) });
}
function Page() {
  const { core } = useFrontEnd();
  const board = useBoard(core);
  const items = useMemo5(() => layoutItems(board), [board]);
  const [options, setOptions] = useState14(false);
  const close = useCallback6(() => {
    setOptions(false);
  }, []);
  const card = (id2) => {
    const block = board.blocks[id2];
    if (block === void 0) return null;
    return /* @__PURE__ */ jsx21(BlockCard, { id: id2, block }, `block-${id2}`);
  };
  return /* @__PURE__ */ jsxs17("div", { className: `${classes.page} bc:flex bc:min-h-full bc:flex-col bc:gap-4 bc:p-4 bc:font-sans`, children: [
    /* @__PURE__ */ jsx21(
      Toolbar,
      {
        board,
        showOptions: () => {
          setOptions(true);
        }
      }
    ),
    /* @__PURE__ */ jsxs17("div", { className: "bc:flex bc:flex-col bc:gap-4 bc:md:flex-row-reverse bc:md:items-start", children: [
      /* @__PURE__ */ jsx21(Plugins, {}),
      /* @__PURE__ */ jsxs17("div", { className: "bc:grid bc:min-w-0 bc:flex-1 bc:gap-4", children: [
        items.length === 0 ? /* @__PURE__ */ jsx21("p", { className: classes.hint, children: "The board holds no blocks yet." }) : null,
        items.map((item2) => {
          if ("block" in item2) return card(item2.block);
          const stack = board.stacks[item2.stack];
          if (stack === void 0) return null;
          return /* @__PURE__ */ jsx21(StackGroup, { id: item2.stack, stack, children: item2.blocks.length === 0 ? /* @__PURE__ */ jsx21("p", { className: classes.hint, children: "The stack holds no blocks." }) : item2.blocks.map(card) }, `stack-${item2.stack}`);
        })
      ] })
    ] }),
    options ? /* @__PURE__ */ jsx21(OptionsDialog, { onClose: close }) : null,
    /* @__PURE__ */ jsx21(Toasts, {})
  ] });
}
function Toasts() {
  const { core, toasts } = useFrontEnd();
  const board = useBoard(core);
  return /* @__PURE__ */ jsx21(ToastRegion, { queue: toasts.queue, children: ({ toast }) => /* @__PURE__ */ jsx21(ToastItem, { toast, title: concerned(toast.content.about, core, board) }) });
}
function ToastItem({ toast, title }) {
  const notification = toast.content;
  const { severity } = notification;
  const mark = MARKS[severity];
  const pkg = notification.source.module?.package;
  return /* @__PURE__ */ jsxs17(Toast, { toast, "data-severity": severity, className: `bc:border-l-4 ${LEFT[severity]}`, children: [
    /* @__PURE__ */ jsx21("span", { className: `bc:mt-0.5 ${mark.text}`, children: /* @__PURE__ */ jsx21(SeverityIcon, { severity }) }),
    /* @__PURE__ */ jsxs17(ToastContent, { role: severity === "message" ? "status" : void 0, className: "bc:grid bc:min-w-0 bc:flex-1 bc:gap-1", children: [
      /* @__PURE__ */ jsxs17(Text4, { slot: "title", elementType: "p", className: "bc:m-0 bc:text-xs bc:font-semibold", children: [
        title,
        pkg === void 0 ? null : /* @__PURE__ */ jsxs17("span", { className: "bc:font-normal bc:text-muted-foreground", children: [
          " \xB7 ",
          pkg
        ] })
      ] }),
      /* @__PURE__ */ jsx21(Text4, { slot: "description", elementType: "p", className: "bc:m-0 bc:text-sm bc:break-words bc:whitespace-pre-wrap", children: notification.message }),
      isReload(notification) ? /* @__PURE__ */ jsx21("div", { children: /* @__PURE__ */ jsx21(
        Button9,
        {
          variant: "secondary",
          onPress: () => {
            location.reload();
          },
          children: "Reload"
        }
      ) }) : null
    ] }),
    /* @__PURE__ */ jsx21(Button9, { slot: "close", variant: "quiet", children: /* @__PURE__ */ jsx21(Icon5, { icon: X }) })
  ] });
}
var LEFT = {
  error: "bc:border-l-destructive",
  warning: "bc:border-l-warning",
  message: "bc:border-l-primary"
};

// srcts/modules/basic/demand.ts
var OWNER = "blockr.core";
var SHOWN = 1;
var IN_VIEW = 2;
function demandShown(core, view = window) {
  const every = core.scheduler.demand(OWNER, (board) => Object.keys(board.blocks), { priority: SHOWN });
  const near = core.scheduler.demand(OWNER, [], { priority: IN_VIEW });
  const watched = /* @__PURE__ */ new Map();
  const seen = /* @__PURE__ */ new Set();
  let released = false;
  function update() {
    if (released) return;
    const blocks = /* @__PURE__ */ new Set();
    const plugins2 = /* @__PURE__ */ new Set();
    for (const el of seen) {
      const object2 = watched.get(el);
      if (object2 === void 0) continue;
      if ("block" in object2) blocks.add(object2.block);
      else plugins2.add(object2.plugin);
    }
    near.set([...blocks]);
    core.onScreen.set({ blocks: [...blocks], plugins: [...plugins2] });
  }
  const Observer = view.IntersectionObserver;
  const observer = Observer === void 0 ? void 0 : new Observer((entries2) => {
    for (const entry of entries2) {
      if (!watched.has(entry.target)) continue;
      if (entry.isIntersecting) seen.add(entry.target);
      else seen.delete(entry.target);
    }
    update();
  });
  return {
    watch(object2, el) {
      watched.set(el, object2);
      observer?.observe(el);
      return () => {
        observer?.unobserve(el);
        watched.delete(el);
        if (seen.delete(el)) update();
      };
    },
    element(object2) {
      for (const [el, at] of watched) {
        if ("block" in object2 ? "block" in at && at.block === object2.block : "plugin" in at && at.plugin === object2.plugin) return el;
      }
      return void 0;
    },
    measure() {
      seen.clear();
      for (const el of watched.keys()) if (inView(el, view)) seen.add(el);
      update();
    },
    release() {
      released = true;
      observer?.disconnect();
      every.release();
      near.release();
    }
  };
}
function inView(el, view) {
  const rect = el.getBoundingClientRect();
  return rect.width > 0 && rect.height > 0 && rect.bottom > 0 && rect.right > 0 && rect.top < view.innerHeight && rect.left < view.innerWidth;
}

// srcts/modules/basic/index.tsx
import { jsx as jsx22 } from "react/jsx-runtime";
var basic_default = {
  /** The frontend, which draws the page. */
  frontend: {
    /**
     * Draws the board that the store holds, and returns the cleanup that undoes
     * what it set up.
     */
    render,
    /**
     * Opens the group of a block's stack, or a plugin's section, where the
     * user collapsed it, and scrolls the card or the section into view.
     */
    show
  }
};
var drawn2 = /* @__PURE__ */ new WeakMap();
function render({ el, core }) {
  const doc = el.ownerDocument;
  const shown2 = demandShown(core, doc.defaultView ?? window);
  const toasts = createToasts(core.notifications, (notification) => toasted(notification, core));
  const front = { core, toasts, inView: shown2, sections: createSections(), groups: createSections() };
  const root = createRoot4(el);
  flushSync7(() => {
    root.render(/* @__PURE__ */ jsx22(BasicBoard, { front }));
  });
  shown2.measure();
  const unbind = bindShortcuts(doc, core, () => buttonsFromControls(storageControls(core)?.controls ?? []));
  drawn2.set(el, front);
  return () => {
    if (drawn2.get(el) === front) drawn2.delete(el);
    unbind();
    toasts.stop();
    shown2.release();
    root.unmount();
  };
}
function toasted({ about }, core) {
  if (about === void 0) return true;
  return !("block" in about) && !("plugin" in about && hasSection(core, about.plugin));
}
function show({ object: object2, el }) {
  const front = drawn2.get(el);
  const target2 = front?.inView.element(object2);
  if (front === void 0 || target2 === void 0) return;
  flushSync7(() => {
    if ("plugin" in object2) {
      front.sections.collapse(object2.plugin, false);
      return;
    }
    const stack = Object.entries(front.core.store.board().stacks).find(([, held4]) => held4.blocks.includes(object2.block));
    if (stack !== void 0) front.groups.collapse(stack[0], false);
  });
  const into = "plugin" in object2 ? target2.closest("section") ?? target2 : target2;
  into.scrollIntoView({ block: "nearest", inline: "nearest" });
}

// srcts/modules/edit-board/index.tsx
init_react();

// srcts/modules/edit-board/board.tsx
init_react();
init_ui2();
import { useLayoutEffect as useLayoutEffect6, useMemo as useMemo7, useRef as useRef10 } from "react";
import { Button as Button11, Cell, Column, Disclosure as Disclosure3, DisclosureHeader as DisclosureHeader3, DisclosurePanel as DisclosurePanel3, Row, Table, TableBody, TableHeader } from "@blockr/ui";

// srcts/modules/edit-board/blocks.tsx
init_react();
init_ui2();
init_internal();

// srcts/modules/edit-board/menus.tsx
init_card();
init_ui2();
init_internal();
import { useCallback as useCallback7, useContext as useContext2, useEffect as useEffect3, useLayoutEffect as useLayoutEffect5, useMemo as useMemo6, useRef as useRef9, useState as useState15 } from "react";
import { Button as Button10 } from "@blockr/ui";
import { TableStateContext } from "react-aria-components";
import { jsx as jsx23, jsxs as jsxs18 } from "react/jsx-runtime";
function useMenus(core) {
  const [refusal2, setRefusal] = useState15(null);
  const [shown2, setShown] = useState15(() => /* @__PURE__ */ new Map());
  const [back, setBack] = useState15(null);
  const places = useRef9(/* @__PURE__ */ new Map());
  const latest = useRef9(shown2);
  useEffect3(() => {
    latest.current = shown2;
  }, [shown2]);
  useEffect3(
    () => () => {
      for (const args of latest.current.values()) args.close();
    },
    []
  );
  useEffect3(() => {
    if (back === null) return void 0;
    const timer = setTimeout(() => {
      setBack(null);
    });
    return () => {
      clearTimeout(timer);
    };
  }, [back]);
  const ended = useCallback7((key, args) => {
    setShown((before) => before.get(key) === args ? without4(before, key) : before);
    setBack(key);
  }, []);
  const placeOf = useCallback7(
    (key) => {
      const known = places.current.get(key);
      if (known !== void 0) return known;
      const place = (args) => {
        setShown((before) => new Map(before).set(key, args));
        return () => {
          ended(key, args);
        };
      };
      places.current.set(key, place);
      return place;
    },
    [ended]
  );
  const open = useCallback7(
    (target2, key, button, closed) => {
      setRefusal(null);
      core.boardActions.menu(target2, {
        el: button,
        anchor: button.getBoundingClientRect(),
        notifier: (notifications, action3) => {
          setRefusal({ title: editTitle(core.store.board(), action3, target2), reasons: notifiedReasons(notifications) });
        },
        advanced: placeOf(key),
        closed
      });
    },
    [core, placeOf]
  );
  const close = useCallback7(
    (key, args) => {
      args.close();
      ended(key, args);
    },
    [ended]
  );
  return useMemo6(() => ({ refusal: refusal2, shown: shown2, open, close, back }), [refusal2, shown2, open, close, back]);
}
function MenuButton({ menus, target: target2, place, label }) {
  const ref = useRef9(null);
  const back = menus.back === place;
  useLayoutEffect5(() => {
    if (back) ref.current?.focus();
  }, [back]);
  return /* @__PURE__ */ jsx23(
    ActionsButton,
    {
      ref,
      label,
      open: (el, closed) => {
        menus.open(target2, place, el, closed);
      }
    }
  );
}
function PlaceForm({ args, onClose }) {
  const box = useRef9(null);
  const mount2 = useCallback7((el) => args.mount(el), [args]);
  useEffect3(() => {
    const el = box.current;
    if (el === null) return void 0;
    let listOpen = false;
    const down = (event) => {
      listOpen = event.target instanceof Element && event.target.getAttribute("aria-expanded") === "true";
    };
    const heard = (event) => {
      if (event.key === "Escape" && !event.defaultPrevented && !listOpen) onClose();
    };
    el.addEventListener("keydown", down, { capture: true });
    el.addEventListener("keydown", heard);
    return () => {
      el.removeEventListener("keydown", down, { capture: true });
      el.removeEventListener("keydown", heard);
    };
  }, [onClose]);
  return /* @__PURE__ */ jsxs18("div", { ref: box, role: "group", "aria-label": args.title, className: "bc:grid bc:gap-2 bc:py-1 bc:whitespace-normal", ...KEPT, children: [
    /* @__PURE__ */ jsx23(TakesKeys, {}),
    /* @__PURE__ */ jsx23(Mounted, { mount: mount2, className: "bc:min-w-0" }),
    /* @__PURE__ */ jsx23("div", { className: "bc:flex bc:gap-2", children: /* @__PURE__ */ jsx23(Button10, { variant: "secondary", onPress: onClose, children: "Close" }) })
  ] });
}
var KEPT = Object.fromEntries(
  ["onPointerDown", "onMouseDown", "onTouchStart", "onClick", "onDoubleClick", "onKeyDown", "onKeyUp"].map((handler) => [
    handler,
    (event) => {
      event.stopPropagation();
    }
  ])
);
var taking = /* @__PURE__ */ new WeakMap();
function TakesKeys() {
  const disable = useContext2(TableStateContext)?.setKeyboardNavigationDisabled;
  useEffect3(() => {
    if (disable === void 0) return void 0;
    taking.set(disable, (taking.get(disable) ?? 0) + 1);
    disable(true);
    return () => {
      const left2 = (taking.get(disable) ?? 1) - 1;
      taking.set(disable, left2);
      if (left2 === 0) disable(false);
    };
  }, [disable]);
  return null;
}
function editTitle(board, action3, target2) {
  const object2 = named4(board, target2);
  const edit = action3.package === "blockr.core" ? own(CORE_EDITS, action3.id) : void 0;
  return edit === void 0 ? `${action3.label} failed for ${object2}.` : `Could not ${edit(object2)}.`;
}
var CORE_EDITS = {
  append_block_action: (object2) => `append a block to ${object2}`,
  prepend_block_action: (object2) => `prepend a block to ${object2}`,
  insert_block_action: (object2) => `insert a block into ${object2}`,
  add_link_action: (object2) => `add a link for ${object2}`,
  add_stack_action: (object2) => `put ${object2} in a new stack`,
  rename_action: (object2) => `rename ${object2}`,
  edit_link_action: (object2) => `change ${object2}`,
  edit_stack_action: (object2) => `change ${object2}`,
  add_to_stack_action: (object2) => `add ${object2} to a stack`,
  move_to_stack_action: (object2) => `move ${object2} to a stack`,
  remove_from_stack_action: (object2) => `remove ${object2} from its stack`,
  remove_block_action: (object2) => `remove ${object2}`,
  remove_link_action: (object2) => `remove ${object2}`,
  remove_stack_action: (object2) => `remove ${object2}`,
  remove_selected_action: (object2) => `remove ${object2}`
};
function named4(board, target2) {
  if ("selection" in target2) return "the selection";
  if ("board" in target2) return "the board";
  if ("block" in target2) return `the block "${blockName(board, target2.block)}"`;
  if ("link" in target2) {
    const link = own(board.links, target2.link);
    return link === void 0 ? `the link "${target2.link}"` : `the link from "${blockName(board, link.from)}" to "${blockName(board, link.to)}"`;
  }
  if ("stack" in target2) return `the stack "${own(board.stacks, target2.stack)?.name ?? target2.stack}"`;
  if ("option" in target2) return `the board option "${idText(target2.option)}"`;
  return `the plugin "${idText(target2.plugin)}"`;
}
function without4(map, key) {
  const next = new Map(map);
  next.delete(key);
  return next;
}

// srcts/modules/edit-board/blocks.tsx
import { Fragment as Fragment3, jsx as jsx24, jsxs as jsxs19 } from "react/jsx-runtime";
var ROLE = "add_block_role";
var COLUMNS = [
  { id: "name", name: "Name", rowHeader: true },
  { id: "id", name: "ID" },
  { id: "class", name: "Class" }
];
function BlocksSection({ core }) {
  const blocks = useBoard(core, (board) => blockRows(board, core.blockRegistry()));
  const adds = useBoard(core, () => offers(core, ROLE, BOARD));
  const view = useTableView(blocks, (block) => [block.name, block.id, block.cls]);
  const count3 = blocks.length;
  const menus = useMenus(core);
  return /* @__PURE__ */ jsxs19(Section, { title: "Blocks", count: count3, children: [
    adds ? /* @__PURE__ */ jsx24(Part, { title: "Add a block", children: /* @__PURE__ */ jsx24(Advanced, { core, role: ROLE, target: BOARD }) }) : null,
    /* @__PURE__ */ jsx24(Part, { title: "Blocks on the board", children: count3 === 0 ? /* @__PURE__ */ jsx24("p", { className: classes.hint, children: "The board holds no blocks yet." }) : /* @__PURE__ */ jsxs19(Fragment3, { children: [
      /* @__PURE__ */ jsx24(TableSearch, { label: "Search blocks", view }),
      view.found === 0 ? /* @__PURE__ */ jsx24("p", { className: classes.hint, children: "No block matches the search." }) : /* @__PURE__ */ jsx24(
        ObjectsTable,
        {
          core,
          menus,
          kind: "block",
          label: "The board's blocks",
          columns: COLUMNS,
          rows: view.rows.map((block) => ({
            id: block.id,
            text: block.name,
            menuLabel: `Actions of the block ${block.name}`,
            cells: [
              { content: /* @__PURE__ */ jsx24("span", { className: "bc:font-medium", children: block.name }), className: WRAP },
              { content: block.id, className: "bc:font-mono bc:text-xs bc:whitespace-normal! bc:break-all" },
              { content: block.cls, className: `${WRAP} bc:text-muted-foreground` }
            ]
          }))
        }
      ),
      /* @__PURE__ */ jsx24(Refusal, { refusal: menus.refusal }),
      view.found > 0 && /* @__PURE__ */ jsx24(Pager, { label: "Pages of blocks", page: view.page, onPage: view.setPage })
    ] }) })
  ] });
}
function blockRows(board, registry) {
  return Object.entries(board.blocks).map(([id2, block]) => ({
    id: id2,
    name: block.name,
    cls: registry.get(block.registry_id)?.name ?? idText(block.registry_id)
  }));
}

// srcts/modules/edit-board/links.tsx
init_graph2();
init_react();
init_ui2();
init_internal();
import { Fragment as Fragment4, jsx as jsx25, jsxs as jsxs20 } from "react/jsx-runtime";
var ROLE2 = "add_link_role";
var COLUMNS2 = [
  { id: "from", name: "From", rowHeader: true },
  { id: "to", name: "To" },
  { id: "input", name: "Input" }
];
function LinksSection({ core, locked: locked2 }) {
  const links = useBoard(core, (board) => linkRows(board, core.blockRegistry()));
  const adds = useBoard(core, () => offers(core, ROLE2, BOARD));
  const two = useBoard(core, (board) => Object.keys(board.blocks).length >= 2);
  const view = useTableView(links, (link) => [link.fromName, link.from, link.toName, link.to, link.input]);
  const menus = useMenus(core);
  return /* @__PURE__ */ jsxs20(Section, { title: "Links", count: links.length, children: [
    locked2 ? null : /* @__PURE__ */ jsx25(Part, { title: "Add a link", children: adds ? /* @__PURE__ */ jsx25(Advanced, { core, role: ROLE2, target: BOARD }) : /* @__PURE__ */ jsx25("p", { className: classes.hint, children: two ? "No new link can join two blocks of the board." : "A link joins two blocks, so the board needs two blocks first." }) }),
    /* @__PURE__ */ jsx25(Part, { title: "Links on the board", children: links.length === 0 ? /* @__PURE__ */ jsx25("p", { className: classes.hint, children: "No link joins two blocks yet." }) : /* @__PURE__ */ jsxs20(Fragment4, { children: [
      /* @__PURE__ */ jsx25(TableSearch, { label: "Search links", view }),
      view.found === 0 ? /* @__PURE__ */ jsx25("p", { className: classes.hint, children: "No link matches the search." }) : /* @__PURE__ */ jsx25(
        ObjectsTable,
        {
          core,
          menus,
          kind: "link",
          label: "The board's links",
          columns: COLUMNS2,
          rows: view.rows.map((link) => ({
            id: link.id,
            text: `${link.fromName} \u2192 ${link.toName}`,
            menuLabel: `Actions of the link from ${link.fromName} to ${link.toName}`,
            cells: [
              { content: /* @__PURE__ */ jsx25(BlockLabel, { id: link.from, name: link.fromName }), className: WRAP },
              { content: /* @__PURE__ */ jsx25(BlockLabel, { id: link.to, name: link.toName }), className: WRAP },
              {
                content: link.place === null ? /* @__PURE__ */ jsx25("span", { className: "bc:font-mono bc:text-xs", children: link.input }) : /* @__PURE__ */ jsx25(VariadicInput2, { input: link.input, place: link.place }),
                className: WRAP
              }
            ]
          }))
        }
      ),
      /* @__PURE__ */ jsx25(Refusal, { refusal: menus.refusal }),
      view.found > 0 && /* @__PURE__ */ jsx25(Pager, { label: "Pages of links", page: view.page, onPage: view.setPage })
    ] }) })
  ] });
}
function linkRows(board, registry) {
  const graph = createGraph(board);
  return Object.entries(board.links).map(([id2, link]) => ({
    id: id2,
    from: link.from,
    fromName: blockName(board, link.from),
    to: link.to,
    toName: blockName(board, link.to),
    input: link.input,
    place: isVariadicBlock(board, registry, link.to) ? graph.linksInto(link.to).indexOf(id2) + 1 : null
  }));
}
function BlockLabel({ id: id2, name: name2 }) {
  return /* @__PURE__ */ jsxs20("span", { className: "bc:grid", children: [
    /* @__PURE__ */ jsx25("span", { children: name2 }),
    /* @__PURE__ */ jsx25("span", { className: "bc:font-mono bc:text-xs bc:text-muted-foreground bc:break-all", children: id2 })
  ] });
}
function VariadicInput2({ input: input2, place }) {
  return /* @__PURE__ */ jsxs20("span", { className: "bc:grid", children: [
    input2 === "" ? /* @__PURE__ */ jsx25("span", { className: "bc:text-muted-foreground", children: "No name" }) : /* @__PURE__ */ jsx25("span", { className: "bc:font-mono bc:text-xs", children: input2 }),
    /* @__PURE__ */ jsxs20("span", { className: "bc:text-xs bc:text-muted-foreground", children: [
      "Position ",
      place
    ] })
  ] });
}

// srcts/modules/edit-board/selection.ts
import { useCallback as useCallback8, useSyncExternalStore as useSyncExternalStore5 } from "react";
function useSelected(core) {
  const subscribe = useCallback8(
    (notify) => core.selection.subscribe(() => {
      notify();
    }),
    [core]
  );
  return useSyncExternalStore5(subscribe, () => core.selection.get());
}
function selectedIds(selected, kind) {
  return new Set(selected.flatMap((object2) => idOf2(object2, kind) ?? []));
}
function tickRows(core, kind, shown2, keys) {
  const ticked2 = (id2) => keys === "all" || keys.has(id2);
  const rows = new Set(shown2);
  const current2 = core.selection.get();
  const kept = current2.filter((object2) => {
    const id2 = idOf2(object2, kind);
    return id2 === void 0 || !rows.has(id2) || ticked2(id2);
  });
  const held4 = selectedIds(current2, kind);
  const added = shown2.filter((id2) => ticked2(id2) && !held4.has(id2)).map((id2) => objectOf(kind, id2));
  core.selection.set([...kept, ...added]);
}
function objectOf(kind, id2) {
  if (kind === "block") return { block: id2 };
  if (kind === "link") return { link: id2 };
  return { stack: id2 };
}
function idOf2(object2, kind) {
  if (kind === "block") return "block" in object2 ? object2.block : void 0;
  if (kind === "link") return "link" in object2 ? object2.link : void 0;
  return "stack" in object2 ? object2.stack : void 0;
}

// srcts/modules/edit-board/stacks.tsx
init_react();
init_ui2();
init_internal();
import { ColorSwatch } from "@blockr/ui";
import { Fragment as Fragment5, jsx as jsx26, jsxs as jsxs21 } from "react/jsx-runtime";
var ROLE3 = "add_stack_role";
var COLUMNS3 = [
  { id: "name", name: "Name", rowHeader: true },
  { id: "blocks", name: "Blocks" }
];
function StacksSection({ core, locked: locked2 }) {
  const stacks = useBoard(core, stackRows);
  const adds = useBoard(core, () => offers(core, ROLE3, BOARD));
  const view = useTableView(stacks, (stack) => [stack.name, stack.id, ...stack.blocks.map((block) => block.name)]);
  const menus = useMenus(core);
  return /* @__PURE__ */ jsxs21(Section, { title: "Stacks", count: stacks.length, children: [
    locked2 || !adds ? null : /* @__PURE__ */ jsx26(Part, { title: "Add a stack", children: /* @__PURE__ */ jsx26(Advanced, { core, role: ROLE3, target: BOARD }) }),
    /* @__PURE__ */ jsx26(Part, { title: "Stacks on the board", children: stacks.length === 0 ? /* @__PURE__ */ jsx26("p", { className: classes.hint, children: "The board has no stacks yet." }) : /* @__PURE__ */ jsxs21(Fragment5, { children: [
      /* @__PURE__ */ jsx26(TableSearch, { label: "Search stacks", view }),
      view.found === 0 ? /* @__PURE__ */ jsx26("p", { className: classes.hint, children: "No stack matches the search." }) : /* @__PURE__ */ jsx26(
        ObjectsTable,
        {
          core,
          menus,
          kind: "stack",
          label: "The board's stacks",
          columns: COLUMNS3,
          rows: view.rows.map((stack) => ({
            id: stack.id,
            text: stack.name,
            menuLabel: `Actions of the stack ${stack.name}`,
            cells: [
              {
                content: /* @__PURE__ */ jsxs21("span", { className: "bc:flex bc:items-center bc:gap-1.5", children: [
                  /* @__PURE__ */ jsx26(Swatch, { color: stack.color }),
                  /* @__PURE__ */ jsx26("span", { className: "bc:font-medium", children: stack.name })
                ] }),
                className: WRAP
              },
              { content: /* @__PURE__ */ jsx26(StackBlocks, { blocks: stack.blocks }), className: WRAP }
            ]
          }))
        }
      ),
      /* @__PURE__ */ jsx26(Refusal, { refusal: menus.refusal }),
      view.found > 0 && /* @__PURE__ */ jsx26(Pager, { label: "Pages of stacks", page: view.page, onPage: view.setPage })
    ] }) })
  ] });
}
function stackRows(board) {
  return Object.entries(board.stacks).map(([id2, stack]) => ({
    id: id2,
    name: stack.name,
    color: stack.color,
    blocks: stack.blocks.map((block) => ({ id: block, name: blockName(board, block) }))
  }));
}
var SHOWN_BLOCKS = 6;
function StackBlocks({ blocks }) {
  if (blocks.length === 0) return /* @__PURE__ */ jsx26("span", { className: "bc:text-muted-foreground", children: "No blocks" });
  const rest = blocks.length - SHOWN_BLOCKS;
  return /* @__PURE__ */ jsxs21("ul", { "aria-label": "Blocks", className: "bc:m-0 bc:flex bc:list-none bc:flex-wrap bc:gap-1 bc:p-0", children: [
    blocks.slice(0, SHOWN_BLOCKS).map((block) => /* @__PURE__ */ jsxs21("li", { className: "bc:rounded-sm bc:border bc:border-border bc:px-1 bc:text-xs", children: [
      block.name,
      " ",
      /* @__PURE__ */ jsx26("span", { className: "bc:font-mono bc:text-muted-foreground", children: block.id })
    ] }, block.id)),
    rest > 0 ? /* @__PURE__ */ jsxs21("li", { className: "bc:px-1 bc:text-xs bc:text-muted-foreground", children: [
      "and ",
      rest,
      " more"
    ] }) : null
  ] });
}
function Swatch({ color: color2 }) {
  return color2 === null ? /* @__PURE__ */ jsx26("span", { "aria-hidden": "true", className: RING2 }) : /* @__PURE__ */ jsx26(ColorSwatch, { color: color2, className: DOT2 });
}
var RING2 = "bc:inline-block bc:size-3 bc:shrink-0 bc:rounded-full bc:border bc:border-border";
var DOT2 = "bc:size-3! bc:rounded-full!";

// srcts/modules/edit-board/board.tsx
import { jsx as jsx27, jsxs as jsxs22 } from "react/jsx-runtime";
function EditBoard({ core }) {
  const locked2 = core.lock.board;
  return /* @__PURE__ */ jsxs22("div", { className: "bc:grid bc:gap-3 bc:font-sans", children: [
    /* @__PURE__ */ jsx27(SelectionBar, { core }),
    locked2 ? null : /* @__PURE__ */ jsx27(BlocksSection, { core }),
    /* @__PURE__ */ jsx27(LinksSection, { core, locked: locked2 }),
    /* @__PURE__ */ jsx27(StacksSection, { core, locked: locked2 })
  ] });
}
var SELECTION = "selection";
function SelectionBar({ core }) {
  const selected = useSelected(core);
  const menus = useMenus(core);
  const target2 = { selection: selected };
  const offered = useBoard(core, () => selected.length > 0 && core.boardActions.on(target2).length > 0);
  const form = menus.shown.get(SELECTION);
  if (selected.length === 0 && form === void 0) return null;
  return /* @__PURE__ */ jsxs22("div", { role: "region", "aria-label": "Selection", className: "bc:grid bc:gap-2", children: [
    selected.length === 0 ? null : /* @__PURE__ */ jsxs22("div", { className: "bc:flex bc:items-center bc:gap-2 bc:rounded-md bc:border bc:border-border bc:px-3 bc:py-1.5 bc:text-sm", children: [
      /* @__PURE__ */ jsxs22("span", { "aria-live": "polite", children: [
        selected.length,
        " selected"
      ] }),
      /* @__PURE__ */ jsxs22("span", { className: "bc:ml-auto bc:flex bc:items-center bc:gap-1", children: [
        offered ? /* @__PURE__ */ jsx27(MenuButton, { menus, target: target2, place: SELECTION, label: "Actions of the selection" }) : null,
        /* @__PURE__ */ jsx27(
          Button11,
          {
            variant: "quiet",
            onPress: () => {
              core.selection.set([]);
            },
            children: "Clear selection"
          }
        )
      ] })
    ] }),
    form === void 0 ? null : /* @__PURE__ */ jsx27(
      PlaceForm,
      {
        args: form,
        onClose: () => {
          menus.close(SELECTION, form);
        }
      }
    ),
    /* @__PURE__ */ jsx27(Refusal, { refusal: menus.refusal })
  ] });
}
function Section({ title, count: count3, children }) {
  return /* @__PURE__ */ jsx27("section", { "aria-label": title, className: "bc:rounded-md bc:border bc:border-border", children: /* @__PURE__ */ jsxs22(Disclosure3, { defaultExpanded: true, children: [
    /* @__PURE__ */ jsxs22(DisclosureHeader3, { className: "bc:text-sm bc:font-semibold bc:[&>button]:gap-2 bc:[&>button]:px-3 bc:[&>button]:py-2", children: [
      title,
      /* @__PURE__ */ jsx27("span", { className: "bc:rounded-full bc:border bc:border-border bc:px-1.5 bc:text-xs bc:font-normal bc:text-muted-foreground", children: count3 })
    ] }),
    /* @__PURE__ */ jsx27(DisclosurePanel3, { children: /* @__PURE__ */ jsx27("div", { className: "bc:grid bc:gap-4 bc:border-t bc:border-border bc:p-3", children }) })
  ] }) });
}
function Part({ title, children }) {
  return /* @__PURE__ */ jsxs22("div", { role: "group", "aria-label": title, className: "bc:grid bc:gap-2", children: [
    /* @__PURE__ */ jsx27("h4", { className: "bc:m-0 bc:text-xs bc:font-semibold bc:uppercase bc:tracking-wide bc:text-muted-foreground", children: title }),
    children
  ] });
}
var WRAP = "bc:whitespace-normal! bc:break-words";
function ObjectsTable({
  core,
  menus,
  kind,
  label,
  columns,
  rows
}) {
  const selected = useSelected(core);
  const keys = useMemo7(() => selectedIds(selected, kind), [selected, kind]);
  const offered = useBoard(core, () => rows.flatMap(({ id: id2 }) => core.boardActions.on(objectOf(kind, id2)).length > 0 ? [id2] : []));
  const actions = offered.length > 0;
  const span = columns.length + (actions ? 1 : 0);
  return /* @__PURE__ */ jsxs22(
    Table,
    {
      "aria-label": label,
      selectionMode: "multiple",
      selectedKeys: keys,
      onSelectionChange: (picked) => {
        tickRows(
          core,
          kind,
          rows.map(({ id: id2 }) => id2),
          picked
        );
      },
      children: [
        /* @__PURE__ */ jsxs22(TableHeader, { className: "bc:bg-transparent", children: [
          columns.map((column) => /* @__PURE__ */ jsx27(Column, { id: column.id, isRowHeader: column.rowHeader === true, children: column.name }, column.id)),
          actions ? /* @__PURE__ */ jsx27(Column, { id: "actions", textValue: "Actions", className: "bc:w-px", children: /* @__PURE__ */ jsx27("span", { className: "bc:sr-only", children: "Actions" }) }) : null
        ] }),
        /* @__PURE__ */ jsx27(TableBody, { children: rows.map((row) => {
          const form = menus.shown.get(row.id);
          return /* @__PURE__ */ jsx27(Row, { id: row.id, textValue: row.text, children: form === void 0 ? [
            ...row.cells.map(({ content, className }, i) => /* @__PURE__ */ jsx27(Cell, { className, children: content }, i)),
            ...actions ? [
              /* @__PURE__ */ jsx27(Cell, { className: "bc:text-right", children: offered.includes(row.id) ? /* @__PURE__ */ jsx27(MenuButton, { menus, target: objectOf(kind, row.id), place: row.id, label: row.menuLabel }) : null }, "actions")
            ] : []
          ] : /* @__PURE__ */ jsx27(Cell, { colSpan: span, className: WRAP, children: /* @__PURE__ */ jsx27(
            PlaceForm,
            {
              args: form,
              onClose: () => {
                menus.close(row.id, form);
              }
            }
          ) }) }, row.id);
        }) })
      ]
    }
  );
}
var BOARD = { board: true };
function offers(core, role, target2) {
  return core.boardActions.on(target2).some((action3) => action3.role === role);
}
function Advanced({ core, role, target: target2 }) {
  const ref = useRef10(null);
  useLayoutEffect6(() => {
    const el = ref.current;
    if (el === null) return void 0;
    return core.boardActions.mountAdvanced(el, role, target2);
  }, [core, role, target2]);
  return /* @__PURE__ */ jsx27("div", { ref, className: "bc:min-w-0" });
}

// srcts/modules/edit-board/index.tsx
var edit_board_default = {
  /**
   * The plugin's UI, which every frontend places as it places any plugin whose
   * class has a `ui`.
   */
  ui: reactModule(EditBoard)
};

// srcts/storage/storage.ts
init_internal();
var nothing2 = () => void 0;
function coreStorage(doc) {
  let withdraw = nothing2;
  return {
    controls({ core, plugin }) {
      const save = {
        kind: "button",
        id: "save",
        label: "Save",
        run: () => {
          withdraw();
          withdraw = saveBoard(core, plugin, doc ?? document);
          return Promise.resolve();
        }
      };
      const open = {
        kind: "button",
        id: "open",
        label: "Open",
        run: () => openBoard(core, plugin, doc ?? document)
      };
      return core.lock.load ? [save] : [save, open];
    }
  };
}
function saveBoard(core, plugin, doc) {
  try {
    download(core.store.save(), fileName(core.store.board()), doc);
    return nothing2;
  } catch (error) {
    const failure = asError(error);
    core.log("blockr.core").error(failure);
    return core.notifications.notify(plugin, { severity: "error", code: "board_save_failed", message: failure.message });
  }
}
async function openBoard(core, plugin, doc) {
  let text;
  try {
    text = await pickFile(doc);
  } catch (error) {
    const failure = asError(error);
    core.log("blockr.core").error(failure);
    core.notifications.notify(plugin, { severity: "error", code: "board_open_failed", message: failure.message });
    return;
  }
  if (text !== null) await core.store.open(text);
}
function fileName(board) {
  const now = /* @__PURE__ */ new Date();
  const two = (n) => String(n).padStart(2, "0");
  const date = `${String(now.getFullYear())}-${two(now.getMonth() + 1)}-${two(now.getDate())}`;
  const time = `${two(now.getHours())}-${two(now.getMinutes())}-${two(now.getSeconds())}`;
  return `${board.id}_${date}_${time}.json`;
}

// srcts/modules/file-storage/index.ts
var file_storage_default = {
  /** Its storage controls, Save and Open. */
  storage: coreStorage()
};

// srcts/options/options.ts
init_internal();

// srcts/options/schemas.ts
var optionSchemas = {
  n_rows: {
    type: "integer",
    // A page of a table holds a row at least, as the coercion of table
    // outputs takes it.
    minimum: 1,
    description: "How many rows of a table a block's output shows"
  },
  dark_mode: {
    enum: ["light", "dark"],
    description: "Whether the board shows in its light or its dark theme"
  }
};

// srcts/options/options.ts
var nRows = {
  label: "Preview rows",
  category: "Table options",
  schema: optionSchemas.n_rows,
  // A string reads as the number that it holds.
  default: async (core) => {
    const value2 = await core.blockrOption("n_rows");
    if (value2 === void 0) return 10;
    return checked3("n_rows", takesRows, value2, typeof value2 === "string" ? asNumber(value2) : value2);
  },
  ui: loadedModule(async () => (await Promise.resolve().then(() => (init_ui3(), ui_exports))).numberUi("Preview rows", optionSchemas.n_rows.minimum))
};
var darkMode = {
  label: "Light/dark mode",
  category: "Theme options",
  schema: optionSchemas.dark_mode,
  scope: "user",
  default: async (core) => {
    const value2 = await core.blockrOption("dark_mode");
    if (value2 === void 0) return preferredTheme();
    const logical = typeof value2 === "string" ? asLogical(value2) : value2;
    if (typeof logical === "boolean") return logical ? "dark" : "light";
    return checked3("dark_mode", takesTheme, value2);
  },
  ui: loadedModule(
    async () => (await Promise.resolve().then(() => (init_ui3(), ui_exports))).toggleButtonGroupUi("Light/dark mode", [
      { id: "light", name: "Light" },
      { id: "dark", name: "Dark" }
    ])
  ),
  onChange(value2) {
    setTheme(value2);
  }
};
var coreOptions = {
  n_rows: nRows,
  dark_mode: darkMode
};
function setTheme(theme) {
  document.documentElement.setAttribute("data-bk-mode", theme === "dark" ? "dark" : "light");
}
function preferredTheme() {
  return matchMedia("(prefers-color-scheme: dark)").matches ? "dark" : "light";
}
function checked3(name2, takes, sent2, value2 = sent2) {
  if (takes(value2)) return value2;
  throw new TypeError(
    `The blockr option ${name2} is ${JSON.stringify(sent2)}, which the board option ${name2} of blockr.core does not take.`
  );
}
function takesRows(value2) {
  return typeof value2 === "number" && Number.isInteger(value2) && value2 >= optionSchemas.n_rows.minimum;
}
function takesTheme(value2) {
  const allowed = optionSchemas.dark_mode.enum;
  return allowed.includes(value2);
}

// srcts/stubs/core.ts
init_protocol();
init_internal();

// srcts/stubs/advanced.ts
function stubDialogs() {
  let open;
  return {
    show(args, at) {
      const doc = at.el.ownerDocument;
      const el = doc.createElement("div");
      doc.body.append(el);
      let closed = false;
      const unmounts = [];
      const hide = () => {
        if (closed) return;
        closed = true;
        offAbort();
        for (const unmount of unmounts.splice(0)) unmount();
        el.remove();
        if (open === shown2) open = void 0;
        args.close();
      };
      const offAbort = at.signal === void 0 ? () => void 0 : onAbort(at.signal, hide);
      const shown2 = { title: args.title, target: args.target, el, closed: () => closed, close: hide };
      open = shown2;
      unmounts.push(args.mount(el));
      return () => {
        hide();
      };
    },
    open: () => open
  };
}

// srcts/stubs/menu.ts
init_internal();
function stubMenus() {
  let open;
  const driven = /* @__PURE__ */ new WeakMap();
  return {
    show(menu) {
      open = menu;
      return () => {
        if (open === menu) open = void 0;
      };
    },
    open() {
      if (open === void 0) return void 0;
      const existing = driven.get(open);
      if (existing !== void 0) return existing;
      const made2 = drive(open);
      driven.set(open, made2);
      return made2;
    }
  };
}
function drive(menu) {
  function find(label, kinds) {
    const { rows } = menu.get();
    const index = rows.findIndex((row) => row.label === label && kinds.includes(row.kind));
    if (index < 0) {
      throw new Error(`The menu shows no ${kinds.join(" or ")} row "${label}". It shows ${rows.length === 0 ? "none" : quoted(rows.map((row) => row.label))}.`);
    }
    return index;
  }
  return {
    level() {
      return menu.closed() ? void 0 : withoutNumber(menu.get());
    },
    closed: () => menu.closed(),
    pick(label) {
      if (menu.closed()) return Promise.resolve();
      return label === void 0 ? menu.pick() : menu.pick(find(label, ["item", "text"]));
    },
    openAdvanced(label) {
      if (menu.closed()) return Promise.resolve();
      if (label === void 0) {
        if (!menu.get().advanced) throw new Error("The level shows no open icon.");
        return menu.openAdvanced();
      }
      const index = find(label, ["item"]);
      const row = menu.get().rows[index];
      if (row?.kind !== "item" || row.advanced !== true) throw new Error(`The item "${label}" shows no open icon.`);
      return menu.openAdvanced(index);
    },
    tick(row, choice) {
      if (menu.closed()) return;
      const index = find(row, ["multi"]);
      const shown2 = menu.get().rows[index];
      const found = shown2?.kind === "multi" ? shown2.choices.find((each) => each.label === choice) : void 0;
      if (found === void 0) throw new Error(`The multi "${row}" shows no choice "${choice}".`);
      menu.tick(index, found.id);
    },
    type(value2, row) {
      if (menu.closed()) return;
      menu.type(value2, row === void 0 ? void 0 : find(row, ["text"]));
    },
    escape() {
      menu.escape();
    },
    close: () => menu.close()
  };
}
function withoutNumber(level) {
  return Object.fromEntries(Object.entries(level).filter(([key]) => key !== "id"));
}

// inst/protocol/fixtures/hello.json
var hello_default = {
  description: "The handshake of a core app. The client names every capability, and R, which runs requests in the session's process, names cancel and progress but not interrupt. Its reply carries everything the client needs before it draws the board: the block registry, an array that holds the entry of every class registered, each with the package and the id of its class, the upload block's included, each with the board options that its UI module reads, each by its package and its id, none for core's classes, and those of its outputs, and the renderers of its outputs, each with the package of its module and its name as its id, where the modules that core offers other packages' UIs are served, by package and then by name, the app's plugins, an array in the order of the rows that serve() takes, core's basic frontend, its storage plugin and its Edit board plugin, each with the package and the id of its class, its class's name and version, the board options that it reads, dark_mode of blockr.core for core's basic frontend, whether R runs it as the app's frontend, true in frontend for core's basic frontend, or as its storage plugin, true in storage for core's storage plugin, and where the module of its class is served, since the script passes serve() no plugins and no other package lists a plugin class, nothing in frontend, since core's basic frontend takes no argument of serve(), core's board options, by package and then by id, each with where its module is served and the version of its shape, since every app uses core, no lock, and the opening board that the app script built, as a JSON board, which holds the value of n_rows under blockr.core and then under its id. R drew the ids that the script left out, that of the link from a to f and the board's, which the script gave a name but no id, so the JSON board holds every id, as one that the client saves does.",
  client: [
    {
      id: "1",
      kind: "hello",
      protocol: "1.0",
      capabilities: ["cancel", "interrupt", "progress"]
    }
  ],
  r: [
    [
      {
        id: "1",
        status: "ok",
        protocol: "1.0",
        capabilities: ["cancel", "progress"],
        packages: { "blockr.core": "0.2.0" },
        block_registry: [
          {
            package: "blockr.core",
            id: "dataset_block",
            name: "dataset block",
            description: "Choose a dataset from a package",
            keywords: ["dataset", "data", "import", "package", "source"],
            category: "input",
            icon: '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 16 16" class="bi bi-database" aria-hidden="true" role="img"><path d="M2 2h12v12H2z"></path></svg>',
            inputs: [],
            module: "blockr.core/dataset-block.js?v=5e0c8b1d",
            version: 1,
            schema: {
              type: "object",
              properties: {
                dataset: {
                  type: "string",
                  description: "Selects the dataset to use."
                },
                package: {
                  type: "string",
                  description: "R package to source the dataset from."
                }
              },
              required: ["package"],
              additionalProperties: false
            },
            block_name: "Dataset",
            state: { package: "datasets" },
            options: [],
            requests: {
              datasets: {
                inputs: [],
                state_args: ["package"],
                options: []
              }
            },
            output_options: [{ package: "blockr.core", id: "n_rows" }],
            renderers: [
              {
                package: "blockr.core",
                id: "table_output",
                module: "blockr.core/basic-table.js?v=b7e2a915"
              }
            ]
          },
          {
            package: "blockr.core",
            id: "head_block",
            name: "head/tail block",
            description: "Data head/tail",
            url: "https://bristolmyerssquibb.github.io/blockr.core/reference/new_head_block.html",
            guidance: 'Keeps the first or last `n` rows of the input with `utils::head()` / `utils::tail()`. `direction` chooses the end: "head" for the first rows, "tail" for the last.',
            keywords: ["head", "tail", "first", "last", "rows", "limit"],
            category: "transform",
            icon: '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 16 16" class="bi bi-eye" aria-hidden="true" role="img"><path d="M2 2h12v12H2z"></path></svg>',
            inputs: ["data"],
            module: "blockr.core/head-block.js?v=9a41f2c7",
            css: "blockr.core/head-block.css?v=c03e7b58",
            version: 1,
            schema: {
              type: "object",
              properties: {
                n: {
                  type: "integer",
                  minimum: 0,
                  description: "Number of rows to keep."
                },
                direction: {
                  enum: ["head", "tail"],
                  description: "Row end to keep, either head (first) or tail (last)."
                }
              },
              required: ["n", "direction"],
              additionalProperties: false
            },
            block_name: "Head",
            state: { n: 6, direction: "head" },
            options: [],
            requests: {
              n_max: { inputs: ["data"], state_args: [], options: [] }
            },
            output_options: [{ package: "blockr.core", id: "n_rows" }],
            renderers: [
              {
                package: "blockr.core",
                id: "table_output",
                module: "blockr.core/basic-table.js?v=b7e2a915"
              }
            ]
          },
          {
            package: "blockr.core",
            id: "merge_block",
            name: "merge block",
            description: "Joining or merging datasets",
            keywords: [
              "merge",
              "join",
              "inner join",
              "outer join",
              "left join",
              "right join"
            ],
            category: "transform",
            icon: '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 16 16" class="bi bi-union" aria-hidden="true" role="img"><path d="M2 2h12v12H2z"></path></svg>',
            inputs: ["x", "y"],
            module: "blockr.core/merge-block.js?v=77d0a9e3",
            version: 1,
            schema: {
              type: "object",
              properties: {
                by: {
                  type: "array",
                  items: { type: "string" },
                  description: "Shared key column(s) to join on."
                },
                all_x: {
                  type: "boolean",
                  description: "Keep unmatched rows from the first input."
                },
                all_y: {
                  type: "boolean",
                  description: "Keep unmatched rows from the second input."
                }
              },
              required: ["all_x", "all_y"],
              additionalProperties: false
            },
            block_name: "Merge",
            state: { all_x: false, all_y: false },
            options: [],
            requests: {
              shared: {
                inputs: ["x", "y"],
                state_args: [],
                options: []
              }
            },
            output_options: [{ package: "blockr.core", id: "n_rows" }],
            renderers: [
              {
                package: "blockr.core",
                id: "table_output",
                module: "blockr.core/basic-table.js?v=b7e2a915"
              }
            ]
          },
          {
            package: "blockr.core",
            id: "rbind_block",
            name: "rbind block",
            description: "Row-binding of datasets",
            keywords: [
              "rbind",
              "bind",
              "concatenate",
              "rows",
              "append",
              "union"
            ],
            category: "transform",
            icon: '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 16 16" class="bi bi-chevron-bar-expand" aria-hidden="true" role="img"><path d="M2 2h12v12H2z"></path></svg>',
            inputs: ["..."],
            module: "blockr.core/rbind-block.js?v=e8c1d6a2",
            version: 1,
            schema: {
              type: "object",
              properties: {},
              additionalProperties: false
            },
            block_name: "Rbind",
            state: {},
            options: [],
            requests: {},
            output_options: [{ package: "blockr.core", id: "n_rows" }],
            renderers: [
              {
                package: "blockr.core",
                id: "table_output",
                module: "blockr.core/basic-table.js?v=b7e2a915"
              }
            ]
          },
          {
            package: "blockr.core",
            id: "scatter_block",
            name: "scatter plot block",
            description: "Scatter plotting",
            keywords: [
              "scatter",
              "scatter plot",
              "chart",
              "visualization",
              "points"
            ],
            category: "plot",
            icon: '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 16 16" class="bi bi-dice-5" aria-hidden="true" role="img"><path d="M2 2h12v12H2z"></path></svg>',
            inputs: ["data"],
            module: "blockr.core/scatter-block.js?v=41a7e0bf",
            version: 1,
            schema: {
              type: "object",
              properties: {
                x: {
                  type: "string",
                  description: "Column for the horizontal axis."
                },
                y: {
                  type: "string",
                  description: "Column for the vertical axis."
                }
              },
              additionalProperties: false
            },
            block_name: "Scatter",
            state: {},
            options: [],
            requests: {
              columns: {
                inputs: ["data"],
                state_args: [],
                options: []
              }
            },
            output_options: [],
            renderers: [
              {
                package: "blockr.core",
                id: "plot_output",
                module: "blockr.core/basic-plot.js?v=f19d4a73"
              }
            ]
          },
          {
            package: "blockr.core",
            id: "subset_block",
            name: "subset block",
            description: "Row and column subsetting",
            keywords: [
              "filter",
              "subset",
              "select",
              "rows",
              "columns",
              "where"
            ],
            category: "transform",
            icon: '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 16 16" class="bi bi-funnel" aria-hidden="true" role="img"><path d="M2 2h12v12H2z"></path></svg>',
            inputs: ["data"],
            module: "blockr.core/subset-block.js?v=2b6f04d9",
            version: 1,
            schema: {
              type: "object",
              properties: {
                subset: {
                  type: "string",
                  description: "Logical row-filter expression, as a string."
                },
                select: {
                  type: "string",
                  description: "Column-selection expression, as a string."
                }
              },
              required: ["subset", "select"],
              additionalProperties: false
            },
            block_name: "Subset",
            state: { subset: "", select: "" },
            options: [],
            requests: {},
            output_options: [{ package: "blockr.core", id: "n_rows" }],
            renderers: [
              {
                package: "blockr.core",
                id: "table_output",
                module: "blockr.core/basic-table.js?v=b7e2a915"
              }
            ]
          },
          {
            package: "blockr.core",
            id: "upload_block",
            name: "data upload block",
            description: "Upload data",
            keywords: ["upload", "file", "import", "data", "session"],
            category: "input",
            icon: '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 16 16" class="bi bi-upload" aria-hidden="true" role="img"><path d="M2 2h12v12H2z"></path></svg>',
            inputs: [],
            module: "blockr.core/upload-block.js?v=d5932c60",
            version: 1,
            schema: {
              type: "object",
              properties: { file_path: { type: "string" } },
              additionalProperties: false
            },
            block_name: "Data upload",
            state: {},
            options: [],
            requests: {
              upload: {
                inputs: [],
                state_args: [],
                options: [],
                action: true,
                file: true
              }
            },
            output_options: [],
            renderers: [
              {
                package: "blockr.core",
                id: "text_output",
                module: "blockr.core/basic-text.js?v=3c8f61d0"
              }
            ]
          }
        ],
        modules: {
          "blockr.core": {
            controls: {
              module: "blockr.core/blockr-core-controls.js?v=4d2a6c91"
            },
            board_action_menu: {
              module: "blockr.core/board-action-menu.js?v=e3a7c05b"
            }
          }
        },
        plugins: [
          {
            package: "blockr.core",
            id: "basic_frontend_plugin",
            name: "Basic frontend",
            version: 1,
            options: [{ package: "blockr.core", id: "dark_mode" }],
            frontend: true,
            module: "blockr.core/basic.js?v=0f3d8e21",
            css: "blockr.core/basic.css?v=6a9b2c4e"
          },
          {
            package: "blockr.core",
            id: "file_storage_plugin",
            name: "File storage",
            version: 1,
            options: [],
            storage: true,
            module: "blockr.core/file-storage.js?v=8e1f0b2d"
          },
          {
            package: "blockr.core",
            id: "edit_board_plugin",
            name: "Edit board",
            version: 1,
            options: [],
            module: "blockr.core/edit-board.js?v=5c1e7a39"
          }
        ],
        frontend: {},
        options: {
          "blockr.core": {
            n_rows: {
              module: "blockr.core/n-rows-option.js?v=2b9c7e14",
              version: 1
            },
            dark_mode: {
              module: "blockr.core/dark-mode-option.js?v=a47e2c19",
              version: 1
            }
          }
        },
        lock: { board: false, load: false },
        board: {
          format: 1,
          packages: { "blockr.core": "0.2.0" },
          board: {
            id: "brisk_otter",
            name: "Iris review",
            blocks: {
              a: {
                registry_id: { package: "blockr.core", id: "dataset_block" },
                version: 1,
                state: { dataset: "iris", package: "datasets" },
                name: "Iris",
                locked: null
              },
              b: {
                registry_id: { package: "blockr.core", id: "head_block" },
                version: 1,
                state: { n: 6, direction: "head" },
                name: "Head",
                locked: null
              },
              c: {
                registry_id: { package: "blockr.core", id: "merge_block" },
                version: 1,
                state: { by: ["Species"], all_x: false, all_y: false },
                name: "Merge",
                locked: null
              },
              d: {
                registry_id: { package: "blockr.core", id: "subset_block" },
                version: 1,
                state: {
                  subset: "log(Sepal.Width - 3) > 0",
                  select: ""
                },
                name: "Wide sepals",
                locked: null
              },
              e: {
                registry_id: { package: "blockr.core", id: "rbind_block" },
                version: 1,
                state: {},
                name: "Bind",
                locked: null
              },
              f: {
                registry_id: { package: "blockr.core", id: "scatter_block" },
                version: 1,
                state: { x: "Sepal.Length", y: "Sepal.Width" },
                name: "Scatter",
                locked: null
              }
            },
            links: {
              ab: { from: "a", to: "b", input: "data" },
              ac: { from: "a", to: "c", input: "x" },
              bc: { from: "b", to: "c", input: "y" },
              ad: { from: "a", to: "d", input: "data" },
              be: { from: "b", to: "e", input: "" },
              de: { from: "d", to: "e", input: "" },
              keen_finch: { from: "a", to: "f", input: "data" }
            },
            stacks: { s1: { name: "Input", blocks: ["a", "b"], color: null } },
            options: {
              "blockr.core": { n_rows: { value: 50, version: 1 } }
            },
            plugins: {}
          }
        }
      }
    ]
  ]
};

// inst/outputs/fixtures/table-output.json
var table_output_default = {
  description: "Sample table outputs, as the method of table_output() for data frames makes them, with the renderer that core gives table outputs.",
  outputs: [
    {
      description: "The second page of the first seven rows of iris, at three rows to a page, as the board option n_rows gives.",
      options: {
        "blockr.core": {
          n_rows: 3
        }
      },
      params: {
        page: 2
      },
      output: {
        renderer: {
          package: "blockr.core",
          id: "table_output",
          module: "blockr.core/basic-table.js?v=b7e2a915"
        },
        columns: [
          {
            name: "Sepal.Length",
            class: "numeric"
          },
          {
            name: "Sepal.Width",
            class: "numeric"
          },
          {
            name: "Petal.Length",
            class: "numeric"
          },
          {
            name: "Petal.Width",
            class: "numeric"
          },
          {
            name: "Species",
            class: "factor"
          }
        ],
        rows: [
          [
            4.6,
            3.1,
            1.5,
            0.2,
            "setosa"
          ],
          [
            5,
            3.6,
            1.4,
            0.2,
            "setosa"
          ],
          [
            5.4,
            3.9,
            1.7,
            0.4,
            "setosa"
          ]
        ],
        total: 7,
        page: 2,
        page_size: 3
      }
    },
    {
      description: "The last page of airquality, sorted by Ozone from the largest, at fifty rows to a page, where the rows without Ozone come last and a missing value is null.",
      options: {
        "blockr.core": {
          n_rows: 50
        }
      },
      params: {
        page: 4,
        sort: {
          column: "Ozone",
          desc: true
        }
      },
      output: {
        renderer: {
          package: "blockr.core",
          id: "table_output",
          module: "blockr.core/basic-table.js?v=b7e2a915"
        },
        columns: [
          {
            name: "Ozone",
            class: "integer"
          },
          {
            name: "Solar.R",
            class: "integer"
          },
          {
            name: "Wind",
            class: "numeric"
          },
          {
            name: "Temp",
            class: "integer"
          },
          {
            name: "Month",
            class: "integer"
          },
          {
            name: "Day",
            class: "integer"
          }
        ],
        rows: [
          [
            null,
            255,
            12.6,
            75,
            8,
            23
          ],
          [
            null,
            153,
            5.7,
            88,
            8,
            27
          ],
          [
            null,
            145,
            13.2,
            77,
            9,
            27
          ]
        ],
        total: 153,
        page: 4,
        page_size: 50
      }
    },
    {
      description: "Cells of many kinds: an infinite number and NaN as null, which JSON cannot hold, a factor as its labels, a date and a time as R prints them, a list-column as a summary of each cell that is not a single value, and names that R would change, such as 2019 and a name that repeats.",
      options: {
        "blockr.core": {
          n_rows: 50
        }
      },
      params: {},
      output: {
        renderer: {
          package: "blockr.core",
          id: "table_output",
          module: "blockr.core/basic-table.js?v=b7e2a915"
        },
        columns: [
          {
            name: "number",
            class: "numeric"
          },
          {
            name: "count",
            class: "integer"
          },
          {
            name: "flag",
            class: "logical"
          },
          {
            name: "text",
            class: "character"
          },
          {
            name: "level",
            class: "factor"
          },
          {
            name: "date",
            class: "Date"
          },
          {
            name: "time",
            class: "POSIXct"
          },
          {
            name: "2019",
            class: "integer"
          },
          {
            name: "text",
            class: "character"
          },
          {
            name: "cells",
            class: "list"
          }
        ],
        rows: [
          [
            1.5,
            1,
            true,
            "a",
            "low",
            "2024-01-31",
            "2024-01-31 12:30:00",
            1,
            "v",
            "<integer> [3]"
          ],
          [
            null,
            null,
            false,
            null,
            "high",
            null,
            "2024-01-31 13:30:00",
            2,
            "w",
            "one"
          ],
          [
            null,
            3,
            null,
            "c",
            null,
            "2024-02-02",
            "2024-01-31 14:30:00",
            3,
            "x",
            "<NULL>"
          ],
          [
            null,
            4,
            true,
            "d",
            "low",
            "2024-02-03",
            "2024-01-31 15:30:00",
            4,
            "y",
            "<data.frame> [6 \xD7 2]"
          ],
          [
            null,
            5,
            true,
            "e",
            "high",
            "2024-02-04",
            "2024-01-31 16:30:00",
            5,
            "z",
            "<lm>"
          ]
        ],
        total: 5,
        page: 1,
        page_size: 50
      }
    },
    {
      description: "A table without rows, which has one page, holding no rows.",
      options: {
        "blockr.core": {
          n_rows: 50
        }
      },
      params: {},
      output: {
        renderer: {
          package: "blockr.core",
          id: "table_output",
          module: "blockr.core/basic-table.js?v=b7e2a915"
        },
        columns: [
          {
            name: "Sepal.Length",
            class: "numeric"
          },
          {
            name: "Sepal.Width",
            class: "numeric"
          },
          {
            name: "Petal.Length",
            class: "numeric"
          },
          {
            name: "Petal.Width",
            class: "numeric"
          },
          {
            name: "Species",
            class: "factor"
          }
        ],
        rows: [],
        total: 0,
        page: 1,
        page_size: 50
      }
    },
    {
      description: "The first page of a table whose total row count is unknown, as for a lazy table, whose count would run its whole query, so that the renderer shows no page count.",
      options: {
        "blockr.core": {
          n_rows: 3
        }
      },
      params: {},
      output: {
        renderer: {
          package: "blockr.core",
          id: "table_output",
          module: "blockr.core/basic-table.js?v=b7e2a915"
        },
        columns: [
          {
            name: "Sepal.Length",
            class: "numeric"
          },
          {
            name: "Sepal.Width",
            class: "numeric"
          },
          {
            name: "Petal.Length",
            class: "numeric"
          },
          {
            name: "Petal.Width",
            class: "numeric"
          },
          {
            name: "Species",
            class: "factor"
          }
        ],
        rows: [
          [
            5.1,
            3.5,
            1.4,
            0.2,
            "setosa"
          ],
          [
            4.9,
            3,
            1.4,
            0.2,
            "setosa"
          ],
          [
            4.7,
            3.2,
            1.3,
            0.2,
            "setosa"
          ]
        ],
        total: null,
        page: 1,
        page_size: 3
      }
    }
  ]
};

// inst/outputs/fixtures/text-output.json
var text_output_default = {
  description: "Sample text outputs, as text_output() prints a result, at R's width of 80, with the renderer that core gives text outputs.",
  outputs: [
    {
      description: "Thirty integers, as print() wraps them at a width of 80.",
      options: {},
      params: {},
      output: {
        renderer: {
          package: "blockr.core",
          id: "text_output",
          module: "blockr.core/basic-text.js?v=3c8f61d0"
        },
        text: " [1]  1  2  3  4  5  6  7  8  9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25\n[26] 26 27 28 29 30"
      }
    },
    {
      description: "A named character vector, as print() quotes and aligns it.",
      options: {},
      params: {},
      output: {
        renderer: {
          package: "blockr.core",
          id: "text_output",
          module: "blockr.core/basic-text.js?v=3c8f61d0"
        },
        text: ' first second \n   "a"   "bb" '
      }
    }
  ]
};

// inst/outputs/fixtures/plot-output.json
var plot_output_default = {
  description: "Sample plot outputs, as plot_output() draws a captured base plot, with the renderer that core gives plot outputs. The PNG of each is the file its body_file names, beside this one.",
  outputs: [
    {
      description: "A scatter plot of iris, drawn at 320 by 200 CSS pixels and a pixel ratio of 2, so that its PNG has 640 by 400 pixels.",
      options: {},
      params: {},
      output: {
        renderer: {
          package: "blockr.core",
          id: "plot_output",
          module: "blockr.core/basic-plot.js?v=f19d4a73"
        },
        width: 320,
        height: 200
      },
      body: {
        type: "image/png"
      },
      body_file: "plot-output-scatter.png"
    }
  ]
};

// srcts/stubs/core.ts
var HELLO = hello_default.r[0]?.[0];
var SAMPLES = {
  "blockr.core": {
    table_output: table_output_default,
    text_output: text_output_default,
    plot_output: plot_output_default
  }
};
var CORE_CLASSES = {
  "blockr.core": {
    basic_frontend_plugin: { api: 1, default: basic_default },
    file_storage_plugin: { api: 1, default: file_storage_default },
    edit_board_plugin: { api: 1, default: edit_board_default }
  }
};
var INFO = Object.freeze({
  width: 640,
  height: 400,
  pixel_ratio: 1,
  bg: "#ffffff",
  fg: "#212529",
  accent: "#0d6efd",
  font: "sans-serif"
});
async function stubCore(options = {}) {
  const base = options.hello ?? HELLO;
  const given = options.modules ?? {};
  const offered = options.offered ?? {};
  const plugins2 = appPlugins(base);
  const modules = Object.fromEntries(
    Object.entries(base.modules).map(([pkg, byId]) => [pkg, { ...byId }])
  );
  for (const [pkg, byId] of Object.entries(offered)) {
    for (const id2 of Object.keys(byId)) {
      const key = interned(pkg, id2);
      if (plugins2.has(key) || nestedValue(base.modules, key) !== void 0 || nestedValue(base.options, key) !== void 0) {
        continue;
      }
      (modules[pkg] ??= {})[id2] = { module: moduleUrl(pkg, id2) };
    }
  }
  const hello = { ...base, modules };
  const named5 = (url) => {
    if (Object.hasOwn(given, url)) return given[url];
    const ids2 = [
      ...hello.plugins.filter((entry) => entry.module === url).map((entry) => interned(entry.package, entry.id)),
      ...nestedEntries(hello.modules).filter(([, source]) => source.module === url).map(([id3]) => id3),
      ...nestedEntries(hello.options).filter(([, entry]) => entry.module === url).map(([id3]) => id3)
    ];
    const id2 = ids2.find((key) => nestedValue(offered, key) !== void 0);
    if (id2 !== void 0) return nestedValue(offered, id2);
    const cls = ids2.find((key) => nestedValue(CORE_CLASSES, key) !== void 0);
    if (cls !== void 0) return nestedValue(CORE_CLASSES, cls);
    const core2 = ids2.find((key) => key.package === "blockr.core" && Object.hasOwn(coreOptions, key.id));
    return core2 === void 0 ? void 0 : { api: 1, default: coreOptions[core2.id] };
  };
  const logged = [];
  const restore = replaceLogger((line) => {
    logged.push(line);
  }, true);
  const r = fixtureR(hello, options);
  const menus = stubMenus();
  const dialogs = stubDialogs();
  const started = start2({
    transport: r.transport,
    loader: {
      importer(url) {
        const exports = named5(url);
        if (exports !== void 0) return Promise.resolve(exports);
        return Promise.reject(new TypeError(`The test gives no module ${url}.`));
      },
      stylesheet: () => Promise.resolve()
    },
    ...options.el === void 0 ? {} : { frontEnds: pageFrontEnds(options.el) },
    measure: options.measure ?? { info: () => INFO, watch: () => () => void 0 },
    showMenu: menus.show,
    showDialog: dialogs.show,
    localStorage: memoryStorage()
  });
  let first;
  try {
    first = await acting(() => started.ready);
  } catch (error) {
    restore();
    throw error;
  }
  const core = () => started.core() ?? first;
  function menu(target2, opts = {}) {
    if (target2 === void 0) return menus.open();
    const before = menus.open();
    core().boardActions.menu(target2, { ...opts, el: document.body, anchor: new DOMRect(0, 0, 0, 0) });
    const opened = menus.open();
    if (opened === void 0 || opened === before) {
      throw new Error(`No board action applies to the target ${JSON.stringify(target2)}, so that no menu opens.`);
    }
    return opened;
  }
  return {
    get core() {
      return core();
    },
    menu,
    advanced: () => dialogs.open(),
    sent: r.sent,
    settled: async () => {
      for (let quiet = 0; quiet < 3; ) {
        const before = r.sent.length;
        await acting(() => new Promise((resolve) => setTimeout(resolve, 0)));
        quiet = r.pending() === 0 && r.sent.length === before ? quiet + 1 : 0;
      }
    },
    logged,
    stop: () => {
      actingNow(() => {
        started.stop();
      });
      restore();
    }
  };
}
function moduleUrl(pkg, id2) {
  return `${pkg}/${id2}.js`;
}
function fixtureR(hello, options) {
  const sent2 = [];
  let pending = 0;
  let listener;
  const results = /* @__PURE__ */ new Map();
  const transport = {
    send(message, bodies) {
      if (message.some((request) => options.refuse?.includes(request.kind) === true)) {
        return Promise.reject(new Error("The transport is closed."));
      }
      sent2.push(...message);
      for (const request of message) {
        if (request.kind === "cancel" || request.kind === "forget") {
          if (request.kind === "forget") for (const block of request.blocks) results.delete(block);
          continue;
        }
        pending++;
        setTimeout(() => {
          void replyTo(request, bodies.get(request.id)).then(([reply, body]) => {
            pending--;
            listener?.received(reply, body === void 0 ? null : Promise.resolve(body));
          });
        }, 0);
      }
      return Promise.resolve();
    },
    listen(heard) {
      listener = heard;
      setTimeout(() => {
        heard.started();
      }, 0);
    }
  };
  async function replyTo(request, body) {
    const { id: id2 } = request;
    switch (request.kind) {
      case "hello":
        results.clear();
        return [{ ...hello, id: id2 }];
      case "blockr_options": {
        const values = options.blockrOptions ?? {};
        return [
          {
            id: id2,
            status: "ok",
            values: Object.fromEntries(request.names.flatMap((name2) => Object.hasOwn(values, name2) ? [[name2, values[name2] ?? null]] : []))
          }
        ];
      }
      case "evaluate": {
        const given = options.evaluate?.(request) ?? {};
        const reply = {
          status: "ok",
          summary: null,
          reason: null,
          conditions: [],
          stdout: "",
          stderr: "",
          ...given,
          id: id2,
          block: request.block,
          revision: request.revision
        };
        if (reply.status === "ok") results.set(request.block, { revision: request.revision, registry_id: request.recipe.registry_id });
        return [reply];
      }
      case "output": {
        const held4 = results.get(request.block);
        if (held4?.revision !== request.revision) {
          return [{ id: id2, status: "missing", missing: [{ block: request.block, revision: request.revision }] }];
        }
        const given = options.output?.(request);
        const made2 = given ?? sample(held4.registry_id);
        if (made2 === void 0) return [failed2(id2, "output", `The fixtures hold no output of block "${request.block}".`)];
        const reply = { id: id2, status: "ok", output: made2.output, conditions: [...given?.conditions ?? []] };
        return made2.body === void 0 ? [reply] : [{ ...reply, body: { type: made2.body.type } }, made2.body];
      }
      default: {
        const raised = [...options.conditions?.(request) ?? []];
        let answer2;
        try {
          answer2 = await options.answer?.(request, body);
        } catch (error) {
          return [failed2(id2, "request", errorMessage(error), raised)];
        }
        if (answer2 === void 0) return [failed2(id2, "request", `The test gives no answer to the request ${JSON.stringify(request)}.`)];
        if (answer2 instanceof Blob) {
          const announced = answer2 instanceof File ? { type: answer2.type, name: answer2.name } : { type: answer2.type };
          return [{ id: id2, status: "ok", body: announced, conditions: raised }, answer2];
        }
        return [{ id: id2, status: "ok", value: answer2, conditions: raised }];
      }
    }
  }
  function sample(registryId2) {
    const renderer = blockRegistry(hello).get(interned(registryId2.package, registryId2.id))?.renderers?.[0];
    const samples = renderer?.package == null ? void 0 : nestedValue(SAMPLES, interned(renderer.package, renderer.id));
    const first = samples?.outputs[0];
    if (renderer === void 0 || first === void 0) return void 0;
    const output = { ...first.output, renderer };
    const announced = first.body;
    return isObject(announced) && typeof announced.type === "string" ? { output, body: new Blob([], { type: announced.type }) } : { output };
  }
  return { transport, sent: sent2, pending: () => pending };
}
function failed2(id2, phase, message, before = []) {
  return {
    id: id2,
    status: "error",
    conditions: [...before, { severity: "error", class: ["blockr_error", "error", "condition"], phase, message }]
  };
}

// srcts/stubs/menu-module.ts
init_log2();
init_internal();
function menuModuleTests(exports) {
  return TESTS.map(({ name: name2, check: check2 }) => ({ name: name2, run: () => running2(exports, check2) }));
}
async function running2(exports, check2) {
  if (typeof document === "undefined") {
    throw new Error("The tests of a module that draws the menus of board actions run on a DOM, such as happy-dom's.");
  }
  const module = mountableModule(exports, "under test", null);
  const lines = [];
  const restore = replaceLogger((line) => {
    lines.push(line);
  });
  const trigger = document.createElement("button");
  trigger.textContent = "Open the menu";
  document.body.append(trigger);
  const menus = [];
  try {
    await check2(tester(module, trigger, menus, lines));
  } finally {
    await acting(() => {
      for (const menu of menus) menu.drop();
    });
    restore();
    trigger.remove();
  }
  const errors = lines.filter((line) => line.level === "error");
  if (errors.length > 0) {
    throw new Error(`Core logged errors as the test ran:
${errors.map((line) => line.message).join("\n")}`);
  }
}
function tester(module, trigger, menus, lines) {
  const draw = drawWith(module);
  return {
    async open(start3) {
      const ran = [];
      const opened = [];
      trigger.focus();
      let hide;
      let menu;
      await acting(() => {
        const made2 = openMenu(start3, {
          board: () => ({}),
          target: { block: "a" },
          core: () => ({}),
          applies: () => true,
          run(batch2, action3) {
            ran.push({ action: action3.id, batch: batch2 });
            return Promise.resolve();
          },
          async trigger(action3) {
            const batch2 = await action3.run?.({}, { block: "a" }, {});
            if (batch2 !== void 0) ran.push({ action: action3.id, batch: batch2 });
          },
          advanced(action3, how) {
            opened.push({ action: action3.id, ...how });
            return Promise.resolve();
          },
          failed(_action, failure) {
            log.error(failure);
          },
          closed() {
            hide?.();
            hide = void 0;
          }
        });
        menus.push(made2);
        menu = made2;
        if (!made2.closed()) hide = draw(made2, { el: trigger, anchor: new DOMRect(16, 24, 0, 0) });
      });
      if (menu === void 0) throw new Error("No menu opened.");
      return { menu, ran, opened };
    },
    item: (name2) => until(() => byRole(ITEM, name2), `The menu shows no item named "${name2}", an element of the role ${roles(ITEM)}.`),
    checkable: (name2) => until(
      () => byRole(CHECKABLE, name2),
      `The menu shows no item named "${name2}" that says whether it is checked, an element of the role ${roles(CHECKABLE)}.`
    ),
    choice: (name2) => until(() => byRole(CHOICE, name2), `The menu shows no choice of a multi named "${name2}", an element of the role ${roles(CHOICE)}.`),
    field: (name2) => until(() => fieldNamed(name2), `The menu shows no field named "${name2}".`),
    button: (name2) => until(() => byRole(["button"], name2), `The menu shows no button named "${name2}".`),
    icon: (item2) => [...item2.querySelectorAll("*")].find(
      (el) => [el.getAttribute("aria-label"), el.getAttribute("title")].some((said) => said?.trim().startsWith(OPEN) === true)
    ),
    async gone(name2) {
      await until(
        () => (byRole([...ITEM, ...CHOICE], name2) ?? fieldNamed(name2)) === void 0 || void 0,
        `The menu still shows "${name2}", which the level that it shows now does not hold.`
      );
    },
    async shown(text) {
      await until(() => document.body.textContent.includes(text) || void 0, `The menu does not show "${text}".`);
    },
    async loading(shows) {
      await until(
        () => document.querySelector(LOADS) !== null === shows || void 0,
        shows ? "The menu does not show that its level loads, through an element of the role status or progressbar, or one marked aria-busy." : "The menu still shows that its level loads, once the level has come."
      );
    },
    async click(el) {
      await acting(() => {
        el.click();
      });
      await pause();
    },
    async clickOutside() {
      const outside2 = document.createElement("div");
      document.body.append(outside2);
      const init = { bubbles: true, cancelable: true, composed: true, button: 0, pointerId: 1, pointerType: "mouse", isPrimary: true };
      const Pointer = typeof PointerEvent === "undefined" ? MouseEvent : PointerEvent;
      await acting(() => {
        outside2.dispatchEvent(new Pointer("pointerdown", { ...init, buttons: 1 }));
        outside2.dispatchEvent(new MouseEvent("mousedown", { ...init, buttons: 1 }));
        outside2.dispatchEvent(new Pointer("pointerup", init));
        outside2.dispatchEvent(new MouseEvent("mouseup", init));
        outside2.dispatchEvent(new MouseEvent("click", init));
      });
      outside2.remove();
      await pause();
    },
    async type(field, text) {
      await acting(() => {
        field.focus();
        if (field instanceof HTMLInputElement || field instanceof HTMLTextAreaElement) {
          Reflect.set(Object.getPrototypeOf(field), "value", text, field);
        } else {
          field.textContent = text;
        }
        field.dispatchEvent(new Event("input", { bubbles: true }));
      });
      await pause();
    },
    async press(key, on) {
      if (on === void 0) await focusInMenu(trigger);
      const target2 = on ?? document.activeElement ?? document.body;
      await acting(() => {
        target2.dispatchEvent(new KeyboardEvent("keydown", { key, bubbles: true, cancelable: true, composed: true }));
        target2.dispatchEvent(new KeyboardEvent("keyup", { key, bubbles: true, cancelable: true, composed: true }));
      });
      await pause();
    },
    act: (fn) => acting(fn),
    async closed(opened, after) {
      await until(() => opened.menu.closed() || void 0, `The menu did not close ${after}, so the module did not pass that on.`);
      await until(
        () => document.querySelector(ANY_ROW) === null || void 0,
        "The module left the rows of the menu on the page as the menu closed, so the function that its render() returned does not take them off."
      );
      if (document.activeElement !== trigger) {
        throw new Error(
          "The keyboard's focus is not back at the element that the user triggered the menu from, as the menu closed, since an element of the module's still holds it."
        );
      }
    },
    takeErrors() {
      const errors = lines.filter((line) => line.level === "error");
      lines.splice(0, lines.length, ...lines.filter((line) => line.level !== "error"));
      return errors;
    }
  };
}
var ITEM = ["menuitem", "menuitemradio", "option"];
var CHECKABLE = ["menuitemcheckbox", "menuitemradio", "option"];
var CHOICE = ["menuitemcheckbox", "checkbox", "option"];
var ANY_ROW = '[role="menu"], [role="menuitem"], [role="menuitemradio"], [role="menuitemcheckbox"], [role="listbox"], [role="option"]';
var LOADS = '[role="status"], [role="progressbar"], [aria-busy="true"]';
var FIELDS = 'input:not([type]), input[type="text"], input[type="search"], textarea, [role="textbox"], [role="searchbox"], [role="combobox"]';
var OPEN = "Show all options";
function roles(given) {
  return given.length === 1 ? given[0] ?? "" : `${given.slice(0, -1).join(", ")} or ${given.at(-1) ?? ""}`;
}
function byRole(given, name2) {
  const selector = [...given.map((role) => `[role="${role}"]`), ...given.includes("checkbox") ? ['input[type="checkbox"]'] : [], ...given.includes("button") ? ["button"] : []];
  return [...document.querySelectorAll(selector.join(", "))].find((el) => {
    const said = nameOf2(el);
    return said === name2 || said.startsWith(`${name2},`) || said.startsWith(`${name2} `);
  });
}
function fieldNamed(name2) {
  return [...document.querySelectorAll(FIELDS)].find((el) => nameOf2(el) === name2);
}
function nameOf2(el) {
  const doc = el.ownerDocument;
  const by = el.getAttribute("aria-labelledby")?.trim() ?? "";
  if (by !== "") return squashed(by.split(/\s+/).map((id2) => doc.getElementById(id2)?.textContent ?? "").join(" "));
  const label = el.getAttribute("aria-label")?.trim() ?? "";
  if (label !== "") return squashed(label);
  if (el instanceof HTMLInputElement || el instanceof HTMLTextAreaElement) {
    const labels = [...el.labels ?? []].map((each) => each.textContent).join(" ");
    return squashed(labels.trim() !== "" ? labels : el.getAttribute("title") ?? "");
  }
  return squashed(el.textContent);
}
function squashed(text) {
  return text.replace(/\s+/g, " ").trim();
}
function ticked(el) {
  if (el instanceof HTMLInputElement) return el.checked;
  return el.getAttribute("aria-checked") === "true" || el.getAttribute("aria-selected") === "true";
}
function valueOf(el) {
  return el instanceof HTMLInputElement || el instanceof HTMLTextAreaElement ? el.value : el.textContent;
}
async function pause(ms = 10) {
  await acting(() => new Promise((resolve) => setTimeout(resolve, ms)));
}
async function until(found, failure) {
  const ends2 = Date.now() + 2e3;
  for (; ; ) {
    const value2 = found();
    if (value2 !== void 0) return value2;
    if (Date.now() > ends2) throw new Error(failure);
    await pause();
  }
}
async function focusInMenu(trigger) {
  for (let i = 0; i < 30; i++) {
    const active = document.activeElement;
    if (active !== null && active !== trigger && active !== document.body) return;
    await pause();
  }
}
function must(holds2, failure) {
  if (!holds2) throw new Error(failure);
}
function ranAs(opened, expected, what) {
  must(jsonEqual(opened.ran, expected), `${what}, but core ran ${JSON.stringify(opened.ran)}.`);
}
function action2(label, more) {
  return {
    package: "blockr.test",
    id: `${label.toLowerCase().replace(/[^a-z]+/g, "_")}_action`,
    label,
    on: ["block"],
    category: "edit",
    ...more
  };
}
function call(name2, args) {
  return [{ id: interned("blockr.test", name2), ...args === void 0 ? {} : { args } }];
}
function item(label, more = {}) {
  return { kind: "item", label, pick: () => call("pick", { label }), ...more };
}
var ADVANCED = { render: () => () => void 0 };
var COLUMNS4 = action2("Columns", {
  quick: () => ({
    rows: [
      {
        kind: "multi",
        label: "Columns",
        choices: [
          { id: "a", label: "a", picked: true },
          { id: "b", label: "b", picked: false },
          { id: "c", label: "c", picked: false }
        ],
        apply: (picked) => call("columns", { picked: [...picked] })
      }
    ]
  })
});
var APPEND = action2("Append block", {
  advanced: ADVANCED,
  quick: () => ({ filter: true, picked: { input: "data" }, rows: [item("Head", { advanced: { class: "head" } }), item("Tail")] })
});
var TESTS = [
  {
    name: "draws the rows of the menu of a target, and runs the board action of the row that the user clicks",
    async check(t) {
      const remove2 = action2("Remove block", { category: "remove", run: () => call("remove") });
      const opened = await t.open({
        actions: [remove2, action2("Add block", { category: "add", run: () => call("add") }), action2("Rename", { quick: () => ({ rows: [] }) })]
      });
      await t.item("Add block");
      await t.item("Rename");
      await t.click(await t.item("Remove block"));
      await t.closed(opened, "after the user clicked the row Remove block");
      ranAs(opened, [{ action: remove2.id, batch: call("remove") }], "A click on the row Remove block runs the board action Remove block");
    }
  },
  {
    name: "runs the batch of the item that the user clicks, by the item's index in the level's rows, whatever the order in which the module shows them",
    async check(t) {
      const append = action2("Append block", {
        quick: () => ({
          title: "Append block",
          rows: [item("Head", { heading: "Transform" }), item("Plot", { heading: "Visualize" }), item("Filter", { heading: "Transform" })]
        })
      });
      const opened = await t.open({ action: append });
      await t.item("Head");
      await t.item("Plot");
      await t.click(await t.item("Filter"));
      await t.closed(opened, "after the user clicked the item Filter");
      ranAs(opened, [{ action: append.id, batch: call("pick", { label: "Filter" }) }], "A click on the item Filter runs the batch of Filter");
    }
  },
  {
    name: "says whether each item that gives checked is checked, and runs the pick of such an item that the user clicks",
    async check(t) {
      const layout = action2("Layout", {
        quick: () => ({
          rows: [item("Left to right", { checked: true }), item("Top to bottom", { checked: false }), item("Fit to view")]
        })
      });
      const opened = await t.open({ action: layout });
      await t.item("Fit to view");
      must(ticked(await t.checkable("Left to right")), "The item Left to right does not say that it is checked, which its checked is.");
      must(!ticked(await t.checkable("Top to bottom")), "The item Top to bottom says that it is checked, which its checked is not.");
      await t.click(await t.checkable("Left to right"));
      await t.closed(opened, "after the user clicked the item Left to right");
      ranAs(opened, [{ action: layout.id, batch: call("pick", { label: "Left to right" }) }], "A click on the item Left to right runs its pick");
    }
  },
  {
    name: "shows the next level that an item opens in place of the menu's, from which Escape goes back, and closes the menu on Escape from the first level",
    async check(t) {
      const edit = action2("Edit link", {
        quick: () => ({
          rows: [{ kind: "item", label: "Change source\u2026", pick: () => ({ title: "Source", rows: [item("Dataset")] }) }, item("Remove link")]
        })
      });
      const opened = await t.open({ action: edit });
      await t.click(await t.item("Change source\u2026"));
      await t.item("Dataset");
      await t.gone("Change source\u2026");
      await t.press("Escape");
      await t.item("Change source\u2026");
      await t.gone("Dataset");
      await t.press("Escape");
      await t.closed(opened, "on Escape from the first level");
      ranAs(opened, [], "Escape runs nothing");
    }
  },
  {
    name: "submits a text row's value on Enter, and shows in place why its check refuses a value",
    async check(t) {
      const rename = action2("Rename", {
        quick: () => ({
          rows: [
            {
              kind: "text",
              label: "Name",
              value: "Head",
              check: (value2) => value2.trim() === "" ? "A block needs a name." : void 0,
              submit: (value2) => call("rename", { name: value2 })
            }
          ]
        })
      });
      const opened = await t.open({ action: rename });
      const field = await t.field("Name");
      must(valueOf(field) === "Head", `The field Name holds "${valueOf(field)}", where the text row's value is "Head".`);
      await t.type(field, "");
      await t.press("Enter", await t.field("Name"));
      await t.shown("A block needs a name.");
      must(!opened.menu.closed(), "The menu closed as the user submitted a value that the text row's check refuses.");
      ranAs(opened, [], "A value that the check refuses runs nothing");
      await t.type(await t.field("Name"), "Tail");
      await t.press("Enter", await t.field("Name"));
      await t.closed(opened, "after the user submitted a value on Enter");
      ranAs(opened, [{ action: rename.id, batch: call("rename", { name: "Tail" }) }], "Enter in the field Name submits its value, Tail");
    }
  },
  {
    name: "narrows the rows as the user types into the filter, and picks the first row left on Enter",
    async check(t) {
      const add = action2("Add block", { quick: () => ({ filter: true, rows: [item("Head"), item("Tail"), item("Sort")] }) });
      const opened = await t.open({ action: add });
      await t.type(await t.field("Filter"), "ta");
      await t.item("Tail");
      await t.gone("Head");
      await t.gone("Sort");
      await t.press("Enter", await t.field("Filter"));
      await t.closed(opened, "after the user pressed Enter in the filter");
      ranAs(opened, [{ action: add.id, batch: call("pick", { label: "Tail" }) }], "Enter in the filter picks Tail, the first row left");
    }
  },
  {
    name: "ticks the choices of a multi that the user clicks, and applies them as the user clicks outside the menu",
    async check(t) {
      const opened = await t.open({ action: COLUMNS4 });
      must(ticked(await t.choice("a")), "The choice a does not show that it is ticked, as the multi picked it.");
      must(!ticked(await t.choice("b")), "The choice b shows that it is ticked, which the multi did not pick.");
      await t.click(await t.choice("b"));
      await t.act(() => void 0);
      must(ticked(await t.choice("b")), "The choice b does not show that it is ticked, once the user clicked it.");
      ranAs(opened, [], "Ticking a choice runs nothing until the menu closes");
      await t.clickOutside();
      await t.closed(opened, "after the user clicked outside the menu");
      ranAs(opened, [{ action: COLUMNS4.id, batch: call("columns", { picked: ["a", "b"] }) }], "A click outside the menu applies the ticks, a and b");
    }
  },
  {
    name: "applies the ticks of a multi as Tab closes the menu",
    async check(t) {
      const opened = await t.open({ action: COLUMNS4 });
      await t.click(await t.choice("c"));
      await t.press("Tab");
      await t.closed(opened, "on Tab");
      ranAs(opened, [{ action: COLUMNS4.id, batch: call("columns", { picked: ["a", "c"] }) }], "Tab applies the ticks, a and c");
    }
  },
  {
    name: "drops the ticks of a multi on Escape",
    async check(t) {
      const opened = await t.open({ action: COLUMNS4 });
      await t.click(await t.choice("b"));
      await t.press("Escape");
      await t.closed(opened, "on Escape");
      ranAs(opened, [], "Escape drops the ticks");
    }
  },
  {
    name: "shows that a level loads while its promise is pending, and then the level",
    async check(t) {
      let resolve = () => void 0;
      const append = action2("Append block", {
        quick: () => new Promise((resolved) => {
          resolve = resolved;
        })
      });
      await t.open({ action: append });
      await t.loading(true);
      await t.act(() => {
        resolve({ rows: [item("Head")] });
      });
      await t.item("Head");
      await t.loading(false);
    }
  },
  {
    name: "shows the message of a promise that rejects in place of the rows",
    async check(t) {
      const append = action2("Append block", { quick: () => Promise.reject(new Error("R gave no columns.")) });
      await t.open({ action: append });
      await t.shown("R gave no columns.");
      t.takeErrors();
    }
  },
  {
    name: "opens the advanced action from the level's open icon, with what the level picked and the filter's text",
    async check(t) {
      const opened = await t.open({ action: APPEND });
      await t.type(await t.field("Filter"), "he");
      await t.gone("Tail");
      await t.click(await t.button(OPEN));
      await t.closed(opened, `after the user clicked the button ${OPEN}`);
      must(
        jsonEqual(opened.opened, [{ action: APPEND.id, picked: { input: "data" }, filter: "he" }]),
        `A click on the level's open icon opens the advanced action with what the level picked and the filter's text, but core opened ${JSON.stringify(opened.opened)}.`
      );
      ranAs(opened, [], "The open icon picks no item");
    }
  },
  {
    name: "opens the advanced action from an item's open icon, with what the item hands it, and picks the item where the user clicks elsewhere on it",
    async check(t) {
      const opened = await t.open({ action: APPEND });
      const icon = t.icon(await t.item("Head"));
      if (icon === void 0) throw new Error(`The item Head shows no open icon, an element inside it whose aria-label or title starts with ${OPEN}.`);
      must(t.icon(await t.item("Tail")) === void 0, "The item Tail shows an open icon, which it does not give.");
      await t.click(icon);
      await t.closed(opened, "after the user clicked the open icon of the item Head");
      must(
        jsonEqual(opened.opened, [{ action: APPEND.id, picked: { class: "head" }, filter: "" }]),
        `A click on the open icon of the item Head opens the advanced action with what the item hands it, but core opened ${JSON.stringify(opened.opened)}.`
      );
      ranAs(opened, [], "The open icon picks no item");
      const again = await t.open({ action: APPEND });
      await t.click(await t.item("Head"));
      await t.closed(again, "after the user clicked the item Head");
      ranAs(again, [{ action: APPEND.id, batch: call("pick", { label: "Head" }) }], "A click on the item Head, beside its open icon, picks it");
      must(again.opened.length === 0, "A click on the item Head, beside its open icon, opened the advanced action.");
    }
  },
  {
    name: "draws no open icon where the board action has no advanced action",
    async check(t) {
      const opened = await t.open({ action: action2("Append block", { quick: () => ({ rows: [item("Head", { advanced: { class: "head" } })] }) }) });
      const head = await t.item("Head");
      must(t.icon(head) === void 0, "The item Head shows an open icon, where its board action has no advanced action.");
      await t.act(() => void 0);
      must(byRole(["button"], OPEN) === void 0, `The level shows the button ${OPEN}, where its board action has no advanced action.`);
      must(!opened.menu.closed(), "The menu closed by itself.");
    }
  }
];

// srcts/stubs/index.ts
init_internal();
export {
  HELLO,
  INFO,
  READY,
  interned as id,
  menuModuleTests,
  mount,
  stubBlockHost,
  stubCore,
  stubOptionHost,
  stubOutputHost
};
