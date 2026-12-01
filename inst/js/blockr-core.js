// srcts/scheduler/scheduler.ts
import { ROOT_CONTEXT } from "@opentelemetry/api";
import { action, batch, computed, effect, signal, untracked } from "./vendor-64fbb1b0.js";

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
      const count2 = (left2.get(next) ?? 0) - 1;
      left2.set(next, count2);
      if (count2 === 0) order.push(next);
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

// srcts/protocol/client.ts
import { context as context3, SpanKind, SpanStatusCode as SpanStatusCode2 } from "@opentelemetry/api";

// srcts/util/util.ts
function own(record, key2) {
  return Object.hasOwn(record, key2) ? record[key2] : void 0;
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
    return keys.length === Object.keys(b).length && keys.every((key2) => Object.hasOwn(b, key2) && jsonEqual(a[key2], b[key2]));
  }
  return false;
}
function without(record, keys) {
  if (!keys.some((key2) => Object.hasOwn(record, key2))) return record;
  return Object.fromEntries(
    Object.entries(record).filter(([key2]) => !keys.includes(key2))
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
function listing(items) {
  if (items.length <= 1) return items.join("");
  return `${items.slice(0, -1).join(", ")} and ${items.at(-1) ?? ""}`;
}
function quoted(items) {
  return listing(items.map((item) => `"${item}"`));
}
function isPackageName(name3) {
  return typeof name3 === "string" && name3 !== "";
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

// srcts/util/ids.ts
import { idText, isIdRecord } from "@blockr/core/ids";

// srcts/util/interned.ts
var made = /* @__PURE__ */ new Map();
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

// srcts/util/ids.ts
function internedRecord(record) {
  return interned(record.package, record.id);
}
var numbers = /* @__PURE__ */ new Map();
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
function nestedRecord(entries) {
  const record = {};
  for (const [id2, value2] of entries) {
    (record[id2.package] ??= {})[id2.id] = value2;
  }
  return record;
}
function idAttributes(of, x) {
  const pkg = of.replace(/\.[a-z_]+$/, ".package");
  return { [of]: x.id, ...x.package === null ? {} : { [pkg]: x.package } };
}
function givenPluginClassId(given, call) {
  if (!isIdRecord(given)) {
    throw new TypeError(
      `${call} names a plugin by the id of its class, as core.id("blockr.dag", "dag_plugin") gives it, not by ${JSON.stringify(given)}.`
    );
  }
  return interned(given.package, given.id);
}
function givenOptionId(given, call) {
  if (!isIdRecord(given)) {
    throw new TypeError(
      `${call} names a board option by its id, as core.id("blockr.core", "n_rows") gives it, not by ${JSON.stringify(given)}.`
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

// srcts/util/notification.ts
var raiseNothing = () => () => void 0;
var repliedNothing = () => void 0;
var notifyNothing = () => () => void 0;
var refusedNothing = () => void 0;
function givenNotifier(opts, call) {
  if (opts?.notifier === void 0) return void 0;
  if (typeof opts.notifier !== "function") throw new TypeError(`The \`notifier\` of ${call} is a function.`);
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
var SEVERITIES = ["message", "warning", "error"];
var KINDS = ["block", "link", "stack", "option", "plugin"];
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

// srcts/util/validate.ts
import { Validator } from "./vendor-64fbb1b0.js";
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
var wrappers = /* @__PURE__ */ new Set([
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
function describe(errors, fails) {
  return errors.filter((error) => !wrappers.has(error.keyword)).map((error) => {
    const at = error.instanceLocation.replace(/^#/, "");
    return `${fails}${at === "" ? "" : ` at ${at}`}: ${error.error}`;
  });
}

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

// srcts/log/log.ts
var THRESHOLDS = ["fatal", "error", "warn", "info", "debug", "trace"];
var logging;
var awaited = false;
var held = [];
var replaced = [];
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
var log = /* @__PURE__ */ createLog("blockr.core");
var consoleLogger = (line) => {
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

// srcts/log/settings.ts
var LOGGERS = ["console", "otel", "condition"];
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
  const named4 = typeof value2 === "string" && value2 !== "" ? THRESHOLDS.filter((level2) => level2.startsWith(value2)) : [];
  const [level] = named4;
  if (named4.length === 1 && level !== void 0) return level;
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

// srcts/trace/trace.ts
import { context, isSpanContextValid, SpanStatusCode, trace } from "@opentelemetry/api";
var SCOPE = "blockr.core";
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

// srcts/trace/steps.ts
import { context as context2, trace as trace2 } from "@opentelemetry/api";
function steps(name3, start2 = performance.now(), parent = context2.active()) {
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
        const whole = tracer().startSpan(name3, { startTime: start2 }, parent);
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

// srcts/protocol/client.ts
var SessionEndedError = class extends Error {
  constructor(id2) {
    super(`The session ended before R replied to request ${id2}.`);
    this.name = "SessionEndedError";
  }
};
function sameMajor(a, b) {
  return a.split(".")[0] === b.split(".")[0];
}
function createClient(transport, options) {
  let next = 0;
  let state2 = "none";
  let stopped;
  let shared = /* @__PURE__ */ new Set();
  const waiting2 = /* @__PURE__ */ new Map();
  let held3 = [];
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
    for (const call of calls) {
      waiting2.set(call.id, call);
    }
    const sent2 = transport.send(
      outbound.map((entry) => entry.message),
      bodies
    ).then(
      () => {
        for (const call of calls) {
          call.sent = true;
          if (call.aborted) cancel(call);
        }
      },
      (error) => {
        for (const call of calls) {
          if (waiting2.get(call.id) === call) {
            waiting2.delete(call.id);
            call.settle({ error: asError(error) });
          }
        }
      }
    );
    if (bodies.size > 0) {
      sending.add(sent2);
      void sent2.finally(() => sending.delete(sent2));
    }
  }
  function cancel(call) {
    if (waiting2.get(call.id) !== call || !shared.has("cancel")) return;
    quietly(transport.send([{ kind: "cancel", request: call.id }], /* @__PURE__ */ new Map()));
  }
  function abort(entry, call) {
    const index = held3.indexOf(entry);
    if (index >= 0) {
      held3.splice(index, 1);
      call.settle(cancelled(call.id));
    } else if (call.sent) {
      cancel(call);
    } else {
      call.aborted = true;
    }
  }
  function queue(entry) {
    if (stopped !== void 0) {
      entry.call?.settle({ error: stopped });
    } else if (state2 === "ready") {
      dispatch([entry]);
    } else {
      held3.push(entry);
    }
  }
  function end() {
    state2 = "none";
    shared = /* @__PURE__ */ new Set();
    ends2 += 1;
    const lost = [...waiting2.values()];
    waiting2.clear();
    for (const call of lost) {
      call.settle({ error: new SessionEndedError(call.id) });
    }
  }
  function stop(theirs, ours) {
    stopped = new Error(
      `R speaks version ${theirs} of the wire protocol, where the client speaks ${ours}, so the client sends R nothing.`
    );
    end();
    const lost = held3;
    held3 = [];
    for (const { call } of lost) {
      call?.settle({ error: stopped });
    }
  }
  function sendHello() {
    const named4 = options.hello();
    const id2 = mint2();
    const call = {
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
          if (sameMajor(reply.protocol, named4.protocol)) {
            const theirs = new Set(reply.capabilities);
            shared = new Set(named4.capabilities.filter((c) => theirs.has(c)));
            state2 = "ready";
            const outbound = held3;
            held3 = [];
            dispatch(outbound);
          } else {
            stop(reply.protocol, named4.protocol);
          }
        }
        guard(() => {
          options.session(reply);
        });
      }
    };
    transmit([{ message: { ...named4, id: id2, kind: "hello" }, call }], /* @__PURE__ */ new Map());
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
    received(item, body) {
      const call = waiting2.get(item.id);
      if (call === void 0) return;
      if (!("status" in item)) {
        const note = item.progress;
        guard(() => {
          call.progress?.(note);
        });
        return;
      }
      waiting2.delete(item.id);
      if (body === null) {
        call.settle({ reply: item, body: null });
      } else {
        body.then(
          (blob2) => {
            call.settle({ reply: item, body: blob2 });
          },
          (error) => {
            call.settle({ error: asError(error) });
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
          abort(entry, call);
        };
        const call = {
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
        const entry = { message, call };
        if (signal5?.aborted === true) {
          call.settle(cancelled(id2));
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
      const lost = held3;
      held3 = [];
      end();
      for (const { call } of lost) {
        call?.settle({ error: new SessionEndedError(call.id) });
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
  const named4 = spanName(request);
  if (named4 === void 0) return void 0;
  return tracer().startSpan(
    named4,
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
      const named4 = { "blockr.request.type": request.type, "blockr.request.name": request.name };
      switch (request.type) {
        case "block_class":
          return { ...named4, "blockr.block.id": request.block, ...idAttributes("blockr.block.registry_id", request.registry_id) };
        case "option":
          return { ...named4, ...idAttributes("blockr.option.id", request.option) };
        case "plugin":
          return { ...named4, ...idAttributes("blockr.plugin.class_id", request.plugin) };
        case "output_class":
          return { ...named4, "blockr.block.id": request.output.block, "blockr.block.revision": request.output.revision };
        case "renderer":
          return {
            ...named4,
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

// srcts/protocol/reply.ts
var registries = /* @__PURE__ */ new WeakMap();
var plugins = /* @__PURE__ */ new WeakMap();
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

// srcts/protocol/messages.ts
var PROTOCOL_VERSION = "1.0";

// srcts/scheduler/status.ts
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
function unevaluated(revision, running2) {
  return {
    status: "unevaluated",
    revision,
    evaluated: null,
    running: running2,
    conditions: NO_CONDITIONS,
    stdout: "",
    stderr: "",
    summary: null,
    reason: null,
    keptWaiting: null,
    unsent: null
  };
}
function failedToSend(failure, revision, evaluated, running2) {
  return {
    status: failure.revision === revision ? "failed" : "stale",
    revision,
    evaluated,
    running: running2,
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
function replied(outcome, revision, running2) {
  return {
    status: outcome.revision !== revision ? "stale" : REPLIED[outcome.status],
    revision,
    evaluated: outcome.revision,
    running: running2,
    conditions: outcome.conditions,
    stdout: outcome.stdout,
    stderr: outcome.stderr,
    summary: outcome.summary,
    reason: outcome.reason,
    keptWaiting: null,
    unsent: null
  };
}
function waiting(kept, revision, evaluated, running2) {
  return {
    status: "waiting",
    revision,
    evaluated,
    running: running2,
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
    const running2 = input2.running.has(id2);
    const kept = keptWaiting(input2.inputs.get(id2), statuses);
    const now = kept !== null ? waiting(kept, revision, outcome?.revision ?? null, running2) : failure !== void 0 ? failedToSend(failure, revision, outcome?.revision ?? null, running2) : outcome === void 0 ? unevaluated(revision, running2) : replied(outcome, revision, running2);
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
    const named4 = absent.length === 1 ? "block" : "blocks";
    return new Error(`The board holds no ${named4} ${quoted(absent)} to evaluate.`);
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
  const paramsFor = (id2, at) => pending.some((item) => item.block === id2) || sent2.some(
    (evaluation) => evaluation.oneTime !== void 0 && evaluation.block === id2 && evaluation.revision === at
  );
  let oldest = Infinity;
  for (const item of [...sent2, ...asked]) oldest = Math.min(oldest, item.id);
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
  for (const item of pending) {
    queued.push({ block: item.block, priority: item.priority, oneTime: item.oneTime });
  }
  queued.sort(
    (a, b) => (a.priority === b.priority ? 0 : a.priority > b.priority ? -1 : 1) || (index.get(a.block) ?? 0) - (index.get(b.block) ?? 0)
  );
  let slots = input2.queue + 1 - sent2.length;
  const send = [];
  const reject = [];
  const rejected = /* @__PURE__ */ new Set();
  if (!input2.holding) {
    for (const item of queued) {
      if (item.oneTime !== void 0) {
        if (rejected.has(item.oneTime)) continue;
        const kept = statuses.get(item.block)?.keptWaiting ?? null;
        if (kept !== null) {
          reject.push({ oneTime: item.oneTime, error: waitingError(item.block, kept) });
          rejected.add(item.oneTime);
          continue;
        }
      }
      if (slots <= 0 || !graph.upstream(item.block).every(available)) continue;
      send.push(
        item.oneTime === void 0 ? { block: item.block } : { block: item.block, oneTime: item.oneTime }
      );
      planned.add(item.block);
      slots -= 1;
    }
  }
  const busy = asked.length > 0 || sent2.some((evaluation) => (evaluationPriority(evaluation) ?? 0) >= 0) || queued.some((item) => item.priority >= 0);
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
  for (const name3 of declared) {
    const link = links.find((candidate) => candidate.input === name3);
    if (link !== void 0) recipe.push({ input: name3, block: link.from });
    else if (bound.has(name3)) recipe.push({ input: name3 });
    else unlinked.push(name3);
  }
  return { recipe, unlinked };
}
function variadic(declared, links, bound) {
  const recipe = links.map((link) => ({ input: link.input, block: link.from }));
  for (const name3 of bound) {
    if (!links.some((link) => link.input === name3)) recipe.push({ input: name3 });
  }
  const unlinked = recipe.length === 0 ? ["..."] : [];
  for (const name3 of declared) {
    if (name3 === "...") continue;
    if (!links.some((link) => link.input === name3) && !bound.has(name3)) unlinked.push(name3);
  }
  return { recipe, unlinked };
}
function sameInputs(a, b) {
  return a.length === b.length && a.every((input2, i) => input2.input === b[i]?.input && input2.block === b[i].block);
}

// srcts/scheduler/revisions.ts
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
  const count2 = options.nextRevision ?? counter();
  let stopped;
  const ended = () => options.signal?.aborted === true;
  const endedError = () => new Error("Another board opened.");
  let idleSince;
  let planned;
  let passTimer;
  let wakeTimer;
  function revision() {
    try {
      return count2();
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
  function send(item) {
    const recipe = blockRecipe(item.block);
    const at = revisions.value.get(item.block);
    const block = board.value === void 0 ? void 0 : own(board.value.blocks, item.block);
    if (recipe === void 0 || at === void 0 || block === void 0) return;
    let oneTime;
    if (item.oneTime !== void 0) {
      const found = oneTimes.value.get(item.oneTime);
      if (found === void 0 || !("params" in found)) return;
      oneTime = { id: item.oneTime, priority: found.priority, params: found.params };
    }
    const id2 = ++ids2;
    sent2.value = new Map(sent2.value).set(id2, {
      id: id2,
      at: Date.now(),
      block: item.block,
      revision: at,
      oneTime: oneTime === void 0 ? void 0 : { id: oneTime.id, priority: oneTime.priority },
      background: item.background === true,
      cancelled: false
    });
    if (oneTime !== void 0) {
      oneTimes.value = sent(oneTimes.value, oneTime.id, item.block, { id: id2, recipe });
    }
    const controller = new AbortController();
    controllers.set(id2, controller);
    const cause = causes.get(item.block);
    client.request(
      {
        kind: "evaluate",
        block: item.block,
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
        for (const item of plan.send) send(item);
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
function setting(value2, fallback, name3, counts = false) {
  if (value2 === void 0) return fallback;
  const number = typeof value2 === "string" ? asNumber(value2) : value2;
  if (number === -1) return Infinity;
  if (typeof number === "number" && Number.isFinite(number) && number >= 0 && (!counts || Number.isInteger(number))) {
    return number;
  }
  throw new RangeError(
    `The blockr option ${name3} is ${shown(value2)}, where it takes ${counts ? "a whole number" : "a number"} of 0 or more, or -1.`
  );
}
function flag(value2, fallback, name3) {
  if (value2 === void 0) return fallback;
  const logical = typeof value2 === "string" ? asLogical(value2) : value2;
  if (typeof logical === "boolean") return logical;
  throw new TypeError(`The blockr option ${name3} is ${shown(value2)}, where it takes TRUE or FALSE.`);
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

// srcts/store/store.ts
import { signal as signal3 } from "./vendor-64fbb1b0.js";

// srcts/store/words.ts
var adjectives = [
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
var animals = [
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

// srcts/store/ids.ts
var RAND_IDS = [
  "adjective_animal",
  "adjective_adjective_animal",
  "letters_6",
  "letters_8",
  "letters_12",
  "bytes_4",
  "bytes_8",
  "uuid"
];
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
var draws = {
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

// srcts/store/check.ts
var HEX_COLOR = "^#[0-9a-fA-F]{6}$";
var hexColor = new RegExp(HEX_COLOR);
var validators = /* @__PURE__ */ new WeakMap();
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
    const at = JSON.stringify([link.to, link.input]);
    fed.set(at, [...fed.get(at) ?? [], id2]);
  }
  for (const [at, links] of fed) {
    if (links.length < 2) continue;
    const [to, input2] = JSON.parse(at);
    failures.push(
      `The input "${input2}" of block "${to}" takes the links ${quoted(links)}, where it takes one.`
    );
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
    for (const [name3, value2] of Object.entries(byId)) {
      if (name3 === "") {
        failures.push(`The board holds a value of a board option of ${pkg} under an empty id.`);
        continue;
      }
      const id2 = interned(pkg, name3);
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
function inserted(record, key2, value2, before) {
  if (typeof before !== "string" || !Object.hasOwn(record, before)) {
    return { ...record, [key2]: value2 };
  }
  const members = Object.entries(record);
  members.splice(members.findIndex(([name3]) => name3 === before), 0, [key2, value2]);
  return Object.fromEntries(members);
}
function spliced(items, index, count2, ...added) {
  const copy = [...items];
  copy.splice(index, count2, ...added);
  return copy;
}
function arrayIndex(segment) {
  return /^(0|[1-9]\d*)$/.test(segment) ? Number(segment) : void 0;
}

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
function patch(board, patches2, placed, failures) {
  let next = board;
  const inverse = [];
  const places = {};
  const plugins2 = /* @__PURE__ */ new Set();
  for (const [i, given] of patches2.entries()) {
    const name3 = `The patch ${String(i + 1)}`;
    const problems = malformed(given);
    if (problems.length > 0) {
      failures.push(`${name3} ${problems.join(", ")}.`);
      continue;
    }
    const segments = segmentsFromPath(given.path) ?? [];
    const misplaced2 = outside(segments, given.op);
    if (misplaced2 !== void 0) {
      failures.push(`${name3}, ${given.op} at "${given.path}", ${misplaced2}.`);
      continue;
    }
    const place = given.op === "add" ? own(placed, given.path) : void 0;
    const applied = applyPatch(next, given, segments, place);
    if ("failure" in applied) {
      failures.push(`${name3}, ${given.op} at "${given.path}", ${applied.failure}.`);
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
  const entries = given.map(([id2, block]) => {
    const held3 = block;
    if (!isObject(held3) || !isIdRecord(held3.registry_id, true)) return [id2, block];
    const registryId2 = internedRecord(held3.registry_id);
    return registryId2 === block.registry_id ? [id2, block] : [id2, { ...block, registry_id: registryId2 }];
  });
  const same2 = entries.every(([, block], i) => block === given[i]?.[1]);
  return same2 ? part : { ...part, add: Object.fromEntries(entries) };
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
function collection(name3, current2, part, modify, places, before, failures) {
  if (part === void 0) {
    return { next: current2, inverse: {}, places: {}, changed: [], touched: [] };
  }
  const order = Object.keys(current2);
  const removed = /* @__PURE__ */ new Set();
  for (const id2 of part.rm ?? []) {
    if (Object.hasOwn(current2, id2)) removed.add(id2);
    else failures.push(`The board holds no ${name3(id2)} to remove.`);
  }
  const readd = {};
  const readdPlaces = {};
  for (const id2 of removed) {
    readd[id2] = current2[id2];
    const after = order.slice(order.indexOf(id2) + 1);
    readdPlaces[id2] = after.find((other) => !removed.has(other)) ?? null;
  }
  const kept = order.filter((id2) => !removed.has(id2)).map((id2) => [id2, current2[id2]]);
  const keptSuccessor = (named4) => named4 === null ? null : removed.has(named4) ? own(readdPlaces, named4) ?? null : named4;
  const moves2 = [];
  for (const [id2, named4] of Object.entries(before ?? {})) {
    if (Object.hasOwn(part.add ?? {}, id2)) continue;
    const at = kept.findIndex(([other]) => other === id2);
    const entry = kept[at];
    if (entry === void 0) {
      failures.push(`The board holds no ${name3(id2)} to move.`);
      continue;
    }
    const to = keptSuccessor(named4);
    const was = kept[at + 1]?.[0] ?? null;
    if (to === was || to === id2) continue;
    if (to !== null && !kept.some(([other]) => other === to)) {
      failures.push(`The board holds no ${name3(to)} for ${name3(id2)} to go before.`);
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
      failures.push(`The board holds ${name3(id2)} already.`);
      continue;
    }
    const named4 = own(before ?? {}, id2);
    const successor = named4 === void 0 ? own(places ?? {}, id2) ?? null : keptSuccessor(named4);
    const at = successor === null ? -1 : kept.findIndex(([other]) => other === successor);
    if (at < 0 && successor !== null && named4 !== void 0) {
      failures.push(
        `The board holds no ${name3(successor)} for ${name3(id2)} to go before.`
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
      failures.push(`The board holds no ${name3(id2)} to change.`);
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
    ([name3, value2]) => !jsonEqual(own(current2, name3), value2)
  );
  const restore = {};
  const remove2 = [];
  const removing2 = [];
  for (const name3 of unset) {
    if (Object.hasOwn(set, name3)) failures.push(both(name3));
    const was = own(current2, name3);
    if (was === void 0) continue;
    removing2.push(name3);
    restore[name3] = was;
  }
  for (const [name3] of setting2) {
    const was = own(current2, name3);
    if (was === void 0) remove2.push(name3);
    else restore[name3] = was;
  }
  return {
    next: setting2.length === 0 && removing2.length === 0 ? current2 : { ...without(current2, removing2), ...Object.fromEntries(setting2) },
    set: setting2.map(([name3]) => name3),
    unset: removing2,
    restore,
    remove: remove2
  };
}
var ID_EXAMPLE = '{ package: "blockr.core", id: "n_rows" }';
var SET_EXAMPLE = `{ id: ${ID_EXAMPLE}, value: 50 }`;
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
  const name3 = mod.name === old.name ? void 0 : mod.name;
  const locked2 = mod.locked === void 0 || mod.locked === old.locked ? void 0 : mod.locked;
  return {
    value: {
      ...old,
      state: state2.next,
      name: name3 ?? old.name,
      locked: locked2 === void 0 ? old.locked : locked2
    },
    inverse: {
      ...Object.keys(state2.restore).length === 0 ? {} : { state: state2.restore },
      ...state2.remove.length === 0 ? {} : { unset: state2.remove },
      ...name3 === void 0 ? {} : { name: old.name },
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

// srcts/store/error.ts
var StoreError = class extends Error {
  failures;
  constructor(message, failures) {
    super([message, ...failures.map((failure) => `- ${failure}`)].join("\n"));
    this.name = "StoreError";
    this.failures = failures;
  }
};
function thrown(of, error, attributes) {
  const failure = `${of}: ${errorMessage(error)}`;
  log.error(new Error(failure, { cause: error }), attributes);
  return failure;
}

// srcts/store/expand.ts
var ROUNDS = 10;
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
  const placed = {};
  for (const [id2, stack] of Object.entries(board.stacks)) {
    if (stacksRm.includes(id2)) continue;
    const mod = own(stacksMod, id2);
    const blocks = mod?.blocks ?? stack.blocks;
    if (blocks.some((block) => gone.has(block))) {
      placed[id2] = { ...mod, blocks: blocks.filter((block) => !gone.has(block)) };
    }
  }
  if (incident.length === 0 && Object.keys(placed).length === 0) return delta;
  return {
    ...delta,
    ...incident.length === 0 ? {} : { links: { ...delta.links, rm: [...linksRm, ...incident] } },
    ...Object.keys(placed).length === 0 ? {} : { stacks: { ...delta.stacks, mod: { ...stacksMod, ...placed } } }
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
  const held3 = delta.patches ?? [];
  const fixed2 = (given.patches ?? []).map(({ path }) => segmentsFromPath(path) ?? []);
  const added = [];
  for (const patch2 of patches2) {
    const segments = segmentsFromPath(patch2.path) ?? [];
    if ([...held3, ...added].some((other) => same(other, patch2))) continue;
    if (fixed2.some((other) => overlap(other, segments, board))) continue;
    added.push(patch2);
  }
  if (added.length === 0) return delta;
  return { ...delta, patches: [...held3, ...added] };
}
function same(a, b) {
  return a.op === b.op && a.path === b.path && jsonEqual(a.value, b.value);
}

// srcts/store/lock.ts
function fixes(board, block, boardLock) {
  if (!boardLock) return false;
  const held3 = board === void 0 ? void 0 : own(board.blocks, block);
  return held3?.locked !== false;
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

// srcts/store/undo.ts
function fit(delta, board) {
  const blocks = collection2(board.blocks, delta.blocks);
  const kept = /* @__PURE__ */ new Set([
    ...Object.keys(board.blocks).filter((id2) => !(blocks.rm ?? []).includes(id2)),
    ...Object.keys(blocks.add ?? {})
  ]);
  const holds = (id2) => kept.has(id2);
  const links = collection2(
    board.links,
    delta.links,
    (link) => (link.from === void 0 || holds(link.from)) && (link.to === void 0 || holds(link.to))
  );
  const held3 = (id2) => Object.hasOwn(board.links, id2) && !(links.rm ?? []).includes(id2);
  const before = Object.fromEntries(
    Object.entries(delta.links?.before ?? {}).flatMap(([id2, named4]) => {
      if (Object.hasOwn(links.add ?? {}, id2)) return [[id2, named4]];
      if (!held3(id2)) return [];
      return [[id2, named4 !== null && Object.hasOwn(board.links, named4) ? named4 : null]];
    })
  );
  const stacks = collection2(board.stacks, delta.stacks);
  const placed = (stack) => stack.blocks === void 0 ? stack : { ...stack, blocks: stack.blocks.filter(holds) };
  return prune({
    blocks,
    links: { ...links, ...Object.keys(before).length === 0 ? {} : { before } },
    stacks: {
      ...stacks.rm === void 0 ? {} : { rm: stacks.rm },
      ...stacks.add === void 0 ? {} : { add: Object.fromEntries(Object.entries(stacks.add).map(([id2, s]) => [id2, placed(s)])) },
      ...stacks.mod === void 0 ? {} : { mod: Object.fromEntries(Object.entries(stacks.mod).map(([id2, s]) => [id2, placed(s)])) }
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
    const held3 = nestedValue(kept, id2);
    plugins2.push([id2, held3 === void 0 ? frozenCopy(state2.default) : held3]);
  }
  return nestedRecord(plugins2);
}

// srcts/store/open.ts
var FORMAT = 1;
var COLLECTIONS = ["blocks", "links", "stacks", "options", "plugins"];
var PROPERTIES = ["id", "name", ...COLLECTIONS];
var refused = "The store refused to open the board";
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
  const lacking = COLLECTIONS.filter((name3) => !isObject(board[name3]));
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
    ...Object.fromEntries(Object.entries(record).filter(([name3]) => PROPERTIES.includes(name3))),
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
  const held3 = keptPlugins(read.plugins, app, registeredClass);
  const plugins2 = droppedPlugins(read.plugins, app, registeredClass).map((id2) => ({
    about: { plugin: id2 },
    package: id2.package
  }));
  const migrated2 = migrate({ ...read, plugins: held3 }, json.board, reply, registrations);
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

// srcts/store/registrations.ts
import { computed as computed2, signal as signal2 } from "./vendor-64fbb1b0.js";
var STATE_FUNCTIONS = [["update", "an"], ["afterStep", "an"], ["migrate", "a"]];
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
    const named4 = `The plugin class "${idText(id2)}"`;
    if (classes2.value.has(id2)) {
      throw new Error(`${named4} is registered already.`);
    }
    for (const [member, article] of STATE_FUNCTIONS) {
      if (given[member] !== void 0) {
        throw new Error(`${named4} gives ${article} ${member} outside its state.`);
      }
    }
    if (given.start !== void 0 && typeof given.start !== "function") {
      throw new Error(`${named4} has a start that is no function.`);
    }
    for (const member of ["ui", "frontend"]) {
      const drawn2 = given[member];
      if (drawn2 !== void 0 && (!isObject(drawn2) || typeof drawn2.render !== "function")) {
        throw new Error(`${named4} has a ${member} without a render() function.`);
      }
    }
    const frontend = given.frontend;
    if (isObject(frontend) && frontend.advanced !== void 0 && typeof frontend.advanced !== "function") {
      throw new Error(`${named4} has a frontend whose advanced is no function.`);
    }
    const storage = given.storage;
    if (storage !== void 0) {
      if (!isObject(storage) || typeof storage.controls !== "function") {
        throw new Error(`${named4} has a storage without a controls() function.`);
      }
      if (storage.subscribe !== void 0 && typeof storage.subscribe !== "function") {
        throw new Error(`${named4} has a storage whose subscribe is no function.`);
      }
      if (storage.load !== void 0 && typeof storage.load !== "function") {
        throw new Error(`${named4} has a storage whose load is no function.`);
      }
    }
    if (given.commands !== void 0 && !Array.isArray(given.commands)) {
      throw new Error(`${named4} gives commands that are no array.`);
    }
    const what = `the state of the plugin class "${idText(id2)}"`;
    let validate;
    const state2 = given.state;
    if (state2 !== void 0) {
      if (!isObject(state2) || !isObject(state2.schema) || !Object.hasOwn(state2, "default")) {
        throw new Error(`${named4} gives a state without a schema and a default.`);
      }
      for (const [member] of STATE_FUNCTIONS) {
        if (state2[member] !== void 0 && typeof state2[member] !== "function") {
          throw new Error(`${named4} has a state whose ${member} is no function.`);
        }
      }
      validate = compile(what, state2.schema);
      checkInitial(what, validate, state2.default, "default");
    }
    const item = { def: def.id === id2 ? def : { ...def, id: id2 }, validate };
    classes2.value = new Map([...classes2.value, [id2, item]]);
    return () => {
      if (classes2.value.get(id2) !== item) return;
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
        const named4 = `The board option "${idText(id2)}"`;
        const what = `the board option "${idText(id2)}"`;
        if (optionIndex.value.has(id2)) {
          throw new Error(`${named4} is registered already.`);
        }
        const ui = def.ui;
        if (!isObject(ui) || typeof ui.render !== "function") {
          throw new Error(`${named4} has no UI module with a render() function.`);
        }
        const { onChange } = def;
        if (onChange !== void 0 && typeof onChange !== "function") {
          throw new Error(`The onChange of ${what} is no function.`);
        }
        if (def.migrate !== void 0 && typeof def.migrate !== "function") {
          throw new Error(`${named4} has a migrate that is no function.`);
        }
        const { scope } = def;
        if (scope !== void 0 && scope !== "board" && scope !== "user") {
          throw new Error(`${named4} has the scope ${JSON.stringify(scope)}, where a scope is "board" or "user".`);
        }
        const validate = compile(what, def.schema);
        if (typeof def.default !== "function") {
          checkInitial(what, validate, def.default, "default");
        }
        const item = { def: def.id === id2 ? def : { ...def, id: id2 }, validate };
        options.value = [...options.value, item];
        return () => {
          options.value = options.value.filter((x) => x !== item);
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

// srcts/store/store.ts
var ENDED = "Another board opened in a new store, so this store changes its board no more.";
function createStore(options = {}) {
  const registrations = createRegistrations(options.migration);
  const board = signal3(void 0);
  let hello = options.hello;
  const registry = signal3(
    options.hello === void 0 ? /* @__PURE__ */ new Map() : blockRegistry(options.hello)
  );
  const packages = signal3(options.hello?.packages ?? {});
  const history = signal3({ undo: [], redo: [] });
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
  function run(start2, deltas, how, refused2) {
    const applied = [];
    const inverses = [];
    let current3 = start2;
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
        registry.value,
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
      const after = afterStep(current3, start2, registrations);
      if (after !== void 0 && "failures" in after) throw new StoreError(refused2, after.failures);
      if (after !== void 0) {
        const delta = inverses.length > 0 ? after : { ...after, undo: false };
        applyOne(delta, delta, void 0, "What afterStep returned: ");
      }
    }
    return { applied, inverses };
  }
  function exists(next, key2) {
    return typeof key2 === "string" ? Object.hasOwn(next.blocks, key2) : nestedValue(next.plugins, key2) !== void 0;
  }
  function describe2(key2) {
    return typeof key2 === "string" ? `block "${key2}"` : `the plugin "${idText(key2)}"`;
  }
  function named4(deltas) {
    const failures = [];
    const compare = (key2, edit) => {
      if (edit === void 0) return;
      const id2 = edits.get(key2);
      if (id2 !== edit) {
        failures.push(
          id2 === void 0 ? `The delta was built on edit ${String(edit)} of ${describe2(key2)}, which the board lacks.` : `The delta was built on edit ${String(edit)} of ${describe2(key2)}, which another edit has replaced with edit ${String(id2)}.`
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
    for (const key2 of new Set(applied.flatMap(({ changed }) => [...changed.targets]))) {
      if (exists(last, key2)) edits.set(key2, step2);
      else edits.delete(key2);
    }
  }
  function runOnBoard(deltas, how) {
    const refused2 = "The store rejected the delta";
    const start2 = current2(refused2);
    const failures = named4(deltas);
    if (failures.length > 0) throw new StoreError(refused2, failures);
    return { start: start2, ...run(start2, deltas, how, refused2) };
  }
  function apply(delta, by = "user", opts = {}) {
    guard2();
    const origin = originOf(by);
    const given = isDeltas(delta) ? delta : [delta];
    if (given.length === 0) return false;
    const deltas = opts.undo === false ? given.map((each) => ({ ...each, undo: false })) : given;
    busy = true;
    try {
      const { start: start2, applied, inverses } = runOnBoard(deltas, { afterStep: true });
      if (applied.length === 0) return false;
      number(applied, applied.at(-1)?.board ?? start2);
      const undoStep = inverses.length > 0;
      if (undoStep) {
        history.value = { undo: [...history.value.undo, { origin, inverses }], redo: [] };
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
      const { start: start2, applied } = runOnBoard(deltas, { afterStep: false });
      return applied.at(-1)?.board ?? start2;
    } finally {
      busy = was;
    }
  }
  function revert(back, by) {
    guard2();
    const origin = originOf(by);
    const { undo, redo } = history.value;
    const at = back ? lastStepIndex(undo, origin) : redo.length - 1;
    const step2 = (back ? undo : redo)[at];
    if (step2 === void 0) return;
    busy = true;
    try {
      const refused2 = back ? "The store refused to undo the step" : "The store refused to redo the step";
      const start2 = current2(refused2);
      const { applied, inverses } = run(
        start2,
        step2.inverses.map(({ delta }) => delta),
        { fit: true, places: step2.inverses.map(({ places }) => places), afterStep: true },
        refused2
      );
      number(applied, applied.at(-1)?.board ?? start2);
      const kept = { origin: step2.origin, inverses };
      history.value = back ? { undo: [...undo.slice(0, at), ...undo.slice(at + 1)], redo: [...redo, kept] } : { undo: [...undo, kept], redo: redo.slice(0, -1) };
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
  function prepareOpen(given) {
    if (typeof given !== "string") {
      hello = given;
      registry.value = blockRegistry(given);
      packages.value = given.packages;
      return { json: checkJsonBoard(given.board), reply: given };
    }
    const reply = lastHello();
    if (reply.lock.load) {
      throw new StoreError(refusedOpen, [
        "The load lock fixes the app to its opening board, so the store opens no other board."
      ]);
    }
    return { json: checkJsonBoard(parse(given)), reply };
  }
  function lastHello() {
    if (hello === void 0) {
      throw new StoreError(refusedOpen, ["The store opens a JSON board only once R has answered `hello`."]);
    }
    return hello;
  }
  function build(json, reply) {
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
  function open(given) {
    return settled(() => {
      stillOpen();
      if (opening2) {
        throw new StoreError(refusedOpen, [
          "The store holds a board or opens one already: a store opens one board, and core opens the next in a new store as it starts again."
        ]);
      }
      opening2 = true;
      try {
        const { json, reply } = prepareOpen(given);
        const opened = build(json, reply);
        guard2();
        busy = true;
        try {
          board.value = opened.board;
          const step2 = ++lastStep;
          for (const key2 of everyTarget(opened.board)) edits.set(key2, step2);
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
  function checkText(text) {
    return settled(() => {
      stillOpen();
      const { json, reply } = prepareOpen(text);
      return build(json, reply).dropped;
    });
  }
  function readText(text) {
    return settled(() => {
      stillOpen();
      const reply = lastHello();
      return build(checkJsonBoard(parse(text)), reply);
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
    const held3 = nestedEntries(next.plugins);
    const owned = /* @__PURE__ */ new Set([
      ...held3.map(([cls]) => cls.package),
      ...Object.values(next.blocks).flatMap(({ registry_id }) => registry_id.package ?? []),
      ...values.map(([id3]) => id3.package)
    ]);
    const recorded = Object.fromEntries(
      [...owned].sort().flatMap((pkg) => {
        const version = own(packages.value, pkg);
        return version === void 0 ? [] : [[pkg, version]];
      })
    );
    const blocks = Object.fromEntries(
      Object.entries(next.blocks).map(([id3, block]) => [
        id3,
        {
          registry_id: block.registry_id,
          version: registry.value.get(block.registry_id)?.version ?? 1,
          state: block.state,
          name: block.name,
          locked: block.locked
        }
      ])
    );
    const app = hello === void 0 ? /* @__PURE__ */ new Map() : appPlugins(hello);
    const plugins2 = nestedRecord(held3.map(([cls, state2]) => [cls, { state: state2, version: app.get(cls)?.version ?? 1 }]));
    const { id: id2, name: name3, links, stacks } = next;
    return {
      format: FORMAT,
      packages: recorded,
      board: { id: id2, name: name3, blocks, links, stacks, options: options2, plugins: plugins2 }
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
    check: checkText,
    read: readText,
    undo: (origin) => {
      revert(true, origin);
    },
    redo: () => {
      revert(false);
    },
    canUndo: (origin) => lastStepIndex(history.value.undo, originOf(origin)) >= 0,
    canRedo: () => history.value.redo.length > 0,
    plugins: registrations.plugins,
    options: registrations.options,
    jsonBoard,
    save,
    blockRegistry: () => registry.value,
    packages: () => packages.value,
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

// srcts/mount/answers.ts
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
    for (const [key2, { request }] of kept) {
      if (!current2(request)) kept.delete(key2);
    }
  }
  function start2(ask, key2) {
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
    }).then((answer) => {
      if (key2 !== void 0 && ask.share === "keep" && answer.reply.status === "ok" && current2(ask.request)) {
        kept.set(key2, { answer, request: ask.request });
      }
      return answer;
    }).finally(() => {
      if (key2 !== void 0 && flights.get(key2) === flight) flights.delete(key2);
    });
    done.catch(() => void 0);
    const flight = { done, controller, progress, callers: 0 };
    if (key2 !== void 0) flights.set(key2, flight);
    return flight;
  }
  function join(flight, key2, signal6, progress) {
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
          if (key2 !== void 0 && flights.get(key2) === flight) flights.delete(key2);
          flight.controller.abort();
        }
      };
      signal6?.addEventListener("abort", abort, { once: true });
      flight.done.then(
        (answer) => {
          if (left2) return;
          leave2();
          resolve(answer);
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
      const key2 = ask.share === "once" ? void 0 : requestKey(ask.request);
      const answer = key2 === void 0 ? void 0 : kept.get(key2)?.answer;
      if (answer !== void 0) return Promise.resolve(answer);
      const flight = (key2 === void 0 ? void 0 : flights.get(key2)) ?? start2(ask, key2);
      return join(flight, key2, signal6, progress);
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
      Object.keys(object2).sort().map((name3) => [name3, sorted(object2[name3] ?? null)])
    );
  }
  return x;
}

// srcts/mount/load.ts
var API = 1;
var ModuleError = class extends Error {
  module;
  package;
  constructor(module, pkg, what, options) {
    const name3 = module.replace(/[?#].*$/, "");
    super(`The module ${name3} ${pkg === null ? "from no package" : `of ${pkg}`} ${what}`, options);
    this.name = "ModuleError";
    this.module = name3;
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

// srcts/mount/requests.ts
var ATTEMPTS = 3;
var RequestError = class extends Error {
  status;
  conditions;
  notReady;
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
async function blockRequest(deps, block, entry, name3, given, opts) {
  const spec = own(entry.requests, name3);
  if (spec === void 0) {
    throw new Error(`The block class "${idText(entry)}" has no request "${name3}".`);
  }
  if (!isObject(given)) {
    throw new TypeError(`The args of the request "${name3}" are an object of state args and parameters.`);
  }
  if (opts.file !== void 0 && spec.file !== true) {
    throw new TypeError(
      `The request "${name3}" of the block class "${idText(entry)}" takes no file, since its new_block_request() names no argument for one.`
    );
  }
  const notifier = givenNotifier(opts, `the request "${name3}" of block "${block}"`);
  const share = spec.action === true || opts.file !== void 0 ? "once" : spec.volatile === true ? "merge" : "keep";
  const what = `The request "${name3}" of block "${block}"`;
  const module = sourceModule({ block }, entry.package);
  const inCaller = keepContext();
  for (let attempt3 = 1; ; attempt3++) {
    const reads = await evaluateReads(deps, block, entry, name3, spec.inputs, opts.signal);
    if (!deps.bound()) throw deps.unboundError();
    const board = deps.store.board();
    const state2 = own(board.blocks, block)?.state;
    if (state2 === void 0) throw new Error(`Block "${block}" left the board, so its request "${name3}" did not go to R.`);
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
      name: name3,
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
        deps.replied(module, { type: "block_class", name: name3 }, conditions, notifier);
        if (body !== null) return body;
        return "value" in reply && reply.value !== void 0 ? reply.value : null;
      case "missing":
        if (attempt3 < ATTEMPTS) continue;
        throw new RequestError(`${what} gave up, since R kept lacking the results it reads.`, {
          status: "missing"
        });
      case "cancelled":
        throw new RequestError(`R cancelled the request "${name3}" of block "${block}".`, { status: "cancelled" });
      default:
        deps.replied(module, { type: "block_class", name: name3 }, conditions, notifier);
        throw new RequestError(`R replied ${reply.status} to the request "${name3}" of block "${block}".`, {
          status: reply.status,
          conditions
        });
    }
  }
}
async function evaluateReads(deps, block, entry, name3, names, signal5) {
  const what = `The request "${name3}" of block "${block}"`;
  if (names.length === 0) return [];
  const inputs = deps.scheduler.inputs(block);
  if (inputs === void 0) throw new Error(`Block "${block}" left the board, so its request "${name3}" did not go to R.`);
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
function optionReader(values, named4, unnamed) {
  return (given) => {
    const id2 = givenOptionId(given, "option()");
    if (!named4.includes(id2)) throw new Error(unnamed(idText(id2)));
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
  const named4 = idText(option);
  const def = store.options.registered().get(option);
  if (def === void 0) {
    throw new Error(`No package registers the board option "${named4}" whose UI to mount.`);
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
    return !ended() && !deps.replaced.aborted;
  }
  const unboundError = () => new Error(`Another board opened, so the host of the board option "${named4}" no longer changes it.`);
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
      const notifier = givenNotifier(opts, `a submit of the board option "${named4}"`);
      try {
        await deps.commands.run(interned("blockr.core", "set_option"), { id: option, value: next });
      } catch (error) {
        deps.refused(error, { option }, notifier);
        throw error;
      }
    },
    request(name3, args = {}, opts = {}) {
      if (typeof name3 !== "string" || name3 === "") {
        return Promise.reject(new TypeError("A request of a board option is named by a non-empty string."));
      }
      if (!isObject(args)) return Promise.reject(new TypeError(`The args of the request "${name3}" are an object.`));
      if (!bound()) return Promise.reject(unboundError());
      return optionRequest(deps, module, option, name3, args, opts);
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
    log: createLog(module.package ?? null)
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
    const kept = deps.keepOptions([option], `the UI of the board option "${named4}"`, end);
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
      fail(new Error(`The UI of the board option "${named4}" failed in render(): ${errorMessage(error)}`, { cause: error }));
    }
  })();
  function fail(error) {
    if (ended()) return;
    log.error(asError(error));
    deps.raise(coreNotification("module_failed", "error", errorMessage(error), { module }));
  }
  return end;
}
async function optionRequest(deps, module, option, name3, args, opts) {
  const named4 = idText(option);
  const notifier = givenNotifier(opts, `the request "${name3}" of the board option "${named4}"`);
  const { reply, body } = await deps.scheduler.request(
    { kind: "request", type: "option", option, name: name3, args: { ...args } },
    {
      ...opts.file === void 0 ? {} : { body: opts.file },
      ...opts.signal === void 0 ? {} : { signal: opts.signal },
      ...opts.progress === void 0 ? {} : { progress: opts.progress.bind(opts) }
    }
  );
  const conditions = "conditions" in reply ? reply.conditions : [];
  switch (reply.status) {
    case "ok":
      deps.replied(module, { type: "option", name: name3 }, conditions, notifier);
      if (body !== null) return body;
      return "value" in reply && reply.value !== void 0 ? reply.value : null;
    case "cancelled":
      throw new RequestError(`R cancelled the request "${name3}" of the board option "${named4}".`, { status: "cancelled" });
    default:
      deps.replied(module, { type: "option", name: name3 }, conditions, notifier);
      throw new RequestError(`R replied ${reply.status} to the request "${name3}" of the board option "${named4}".`, {
        status: reply.status,
        conditions
      });
  }
}

// srcts/mount/output.ts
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
  let held3;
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
  function named4() {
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
    const ids2 = named4();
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
      if (held3 !== void 0 && fits2(held3.asked, want.asked, want.ids)) {
        stopAsking();
      } else if (shelf.last !== void 0 && shelf.last !== held3 && fits2(shelf.last.asked, want.asked, want.ids)) {
        stopAsking();
        take(shelf.last);
      } else {
        const key2 = outputRequestKey(want.asked);
        if (asking?.key !== key2) {
          stopAsking();
          asking = join(key2, want.asked);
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
  function join(key2, asked) {
    let flight = shelf.flights.get(key2);
    if (flight === void 0) {
      const aborted = new AbortController();
      const done = scheduler.request(
        { kind: "output", block, revision: asked.revision, options: asked.options, info: asked.info, params: asked.params },
        { signal: aborted.signal }
      ).then((answer) => {
        if (answer.reply.status === "ok" && "output" in answer.reply && !deps.replaced.aborted) {
          shelf.last = { asked, output: answer.reply.output, body: answer.body };
        }
        heard(answer.reply);
        return answer;
      });
      const started = { done, controller: aborted, callers: 0 };
      void done.catch((failure) => {
        if (!aborted.signal.aborted) unanswered(errorMessage(failure));
      }).finally(() => {
        if (shelf.flights.get(key2) === started) shelf.flights.delete(key2);
      });
      shelf.flights.set(key2, started);
      flight = started;
    }
    const mine = flight;
    mine.callers += 1;
    let left2 = false;
    const ask = {
      key: key2,
      leave() {
        if (left2) return;
        left2 = true;
        mine.callers -= 1;
        if (mine.callers === 0) {
          if (shelf.flights.get(key2) === mine) shelf.flights.delete(key2);
          mine.controller.abort();
        }
      }
    };
    mine.done.then(
      (answer) => {
        if (left2) return;
        left2 = true;
        mine.callers -= 1;
        if (asking === ask) asking = void 0;
        received2(asked, answer);
      },
      (failure) => {
        if (left2) return;
        left2 = true;
        mine.callers -= 1;
        if (asking === ask) asking = void 0;
        if (!ended()) failed2(coreFailure("output_unanswered", errorMessage(failure)));
      }
    );
    return ask;
  }
  function received2(asked, { reply, body }) {
    if (ended()) return;
    switch (reply.status) {
      case "ok":
        take({ asked, output: reply.output, body });
        return;
      case "error":
        failed2(whyFailed(reply, block));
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
  function failed2(why) {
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
    held3 = next;
    error = null;
    const named5 = next.output.renderer;
    expect(named5);
    if (drawing !== void 0 && rendererIdOf(drawing.prepared.renderer) !== rendererIdOf(named5)) unmountRenderer();
    draw();
    announce2();
    wake();
  }
  function draw() {
    if (held3 === void 0 || drawing !== void 0 || !onScreen()) return;
    const named5 = held3.output.renderer;
    prepare(named5).then(
      (prepared) => {
        if (ended() || drawing !== void 0 || held3 === void 0 || rendererIdOf(held3.output.renderer) !== rendererIdOf(prepared.renderer) || !onScreen()) {
          return;
        }
        mountRenderer(prepared);
      },
      (failure) => {
        fail(failure, named5);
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
  function current2(name3, signal5) {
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
              `The request "${name3}" of the output of block "${block}" did not go to R, since the block reads ${status.status}.`,
              { notReady: [{ block, status }] }
            )
          );
          return true;
        }
        if (status.status === "ready" && held3?.asked.revision === status.revision) {
          resolve(held3);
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
  async function request(prepared, name3, args, opts) {
    const what = `The request "${name3}" of the output of block "${block}"`;
    const notifier = givenNotifier(opts, `the request "${name3}" of the output of block "${block}"`);
    const module = rendererModule(prepared.renderer);
    const requested2 = { type: opts.scope === "renderer" ? "renderer" : "output_class", name: name3 };
    const inCaller = keepContext();
    for (let attempt3 = 1; ; attempt3++) {
      const target2 = await current2(name3, opts.signal);
      const output = { block, revision: target2.asked.revision };
      const fields = { output, name: name3, args: { ...args }, options: target2.asked.options, params: target2.asked.params };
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
  function checkRequest(name3, args, opts) {
    if (typeof name3 !== "string" || name3 === "") return new TypeError("A request of an output is named by a non-empty string.");
    if (!isObject(args)) return new TypeError(`The args of the request "${name3}" are an object.`);
    if (!isObject(opts)) return new TypeError(`The options of the request "${name3}" are an object.`);
    const scope = opts.scope;
    if (scope !== void 0 && scope !== "class" && scope !== "renderer") {
      return new TypeError(`A request of an output has the scope "class" or "renderer", not ${JSON.stringify(scope)}.`);
    }
    return void 0;
  }
  function outputHost(prepared) {
    const listeners = /* @__PURE__ */ new Set();
    let named5;
    let following = true;
    const notified = /* @__PURE__ */ new Set();
    const module = rendererModule(prepared.renderer);
    return {
      block,
      output: () => held3?.output ?? null,
      body: () => held3?.body ?? null,
      params: () => held3?.asked.params ?? EMPTY,
      id: interned,
      option(id2) {
        let memo = named5;
        if (memo === void 0 || memo.for !== held3) {
          const read = optionReader(
            optionsFor(held3?.asked),
            outputOptions,
            (unnamed) => `The output family of block class "${className}" names no board option "${unnamed}" in R, so the renderer "${idText(prepared.renderer)}" cannot read it.`
          );
          memo = { for: held3, read };
          named5 = memo;
        }
        return memo.read(id2);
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
      request(name3, args = {}, opts = {}) {
        const invalid = checkRequest(name3, args, opts);
        if (invalid !== void 0) return Promise.reject(invalid);
        if (!following || !bound()) return Promise.reject(unboundError());
        return request(prepared, name3, args, opts);
      },
      emit(name3, payload) {
        if (following && bound()) deps.emit({ block, name: name3, payload });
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
    failed2(coreFailure("board_option_failed", withoutOptions(by, missing)));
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
      Object.keys(object2).sort().map((name3) => [name3, sorted2(object2[name3] ?? null)])
    );
  }
  return x;
}
function rendererIdOf(renderer) {
  return interned(renderer.package, renderer.id);
}

// srcts/mount/user-picks.ts
function pickKey(id2) {
  return `blockr/board_option/${id2.package}/${id2.id}`;
}
function createUserPicks(storage) {
  const made2 = /* @__PURE__ */ new Map();
  function stored(key2) {
    let text;
    try {
      text = storage?.getItem(key2) ?? null;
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
      const key2 = pickKey(id2);
      return made2.has(key2) ? made2.get(key2) : stored(key2);
    },
    set(id2, pick2) {
      const key2 = pickKey(id2);
      made2.set(key2, pick2);
      try {
        if (storage === void 0) throw new Error("The browser gives no local storage.");
        storage.setItem(key2, JSON.stringify({ value: pick2.value, version: pick2.version }));
      } catch (error) {
        log.warn(
          `The browser did not keep the pick of the board option "${idText(id2)}", which holds for this page alone: ${errorMessage(error)}`
        );
      }
    },
    remove(id2) {
      const key2 = pickKey(id2);
      made2.delete(key2);
      try {
        storage?.removeItem(key2);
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
  const held3 = new Map(Object.entries(items));
  return {
    getItem: (key2) => held3.get(key2) ?? null,
    setItem: (key2, value2) => {
      held3.set(key2, value2);
    },
    removeItem: (key2) => {
      held3.delete(key2);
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
  function keepOptions(ids2, by, failed2 = () => void 0) {
    if (ids2.length === 0) return { added: Promise.resolve([]), stop: () => void 0 };
    let stopped = false;
    const off = store.subscribe((change, board) => {
      if ("opened" in change) return;
      const removed = (change.delta.options?.unset ?? []).filter(
        (id2) => ids2.includes(id2) && nestedValue(board.options, id2) === void 0
      );
      if (removed.length === 0) return;
      void addOptions(removed, by).then((failures) => {
        if (!stopped && failures.length > 0) failed2(failures);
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
      const named4 = classOptions(entry);
      const kept = keepOptions(named4, by, () => {
        if (ended()) return;
        end();
        lacking(named4);
      });
      stopKeeping = kept.stop;
      const failures = await kept.added;
      if (ended()) return;
      if (failures.length > 0) {
        kept.stop();
        lacking(named4);
        return;
      }
      host.name(named4);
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
      { store, scheduler, loader, answers, shelves, measure, replaced: replaced2, addOptions, keepOptions, emit, raise, replied: replied2, notify, onScreen },
      el,
      block
    ),
    mountOption: (el, option) => mountOption(
      { store, commands, scheduler, replaced: replaced2, keepOptions, raise, replied: replied2, notify, refused: refused2 },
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
  let named4 = [];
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
        named4.flatMap((id2) => {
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
        named4,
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
    request(name3, args = {}, opts = {}) {
      if (!bound()) return Promise.reject(unboundError());
      return blockRequest({ ...deps, bound, unboundError }, block, entry, name3, args, opts);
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
    name(options) {
      named4 = options;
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

// srcts/transport/shiny.ts
var name = "blockr";
function shinyTransport(options = {}) {
  const page = window;
  const shiny = options.shiny ?? page.Shiny;
  if (shiny === void 0) {
    throw new Error("The Shiny transport needs Shiny's JS API, window.Shiny.");
  }
  const fetcher = options.fetch ?? window.fetch.bind(window);
  const onDisconnected = options.onDisconnected ?? disconnected(page.jQuery);
  let start2 = null;
  let session = 0;
  return {
    async send(message, bodies) {
      const at = session;
      const text = JSON.stringify(message);
      refuseLarger(text, start2?.max_message_size);
      for (const [id2, body] of bodies) {
        await post(fetcher, start2, id2, body);
      }
      if (at !== session) {
        throw new Error("The session ended before its message was sent.");
      }
      shiny.setInputValue(name, text, { priority: "event" });
    },
    sessionId() {
      const token = start2?.token;
      return typeof token === "string" ? token : void 0;
    },
    listen(listener) {
      shiny.addCustomMessageHandler(name, (message) => {
        if (message instanceof ArrayBuffer) {
          for (const [item, body] of framed(message)) {
            listener.received(item, body);
          }
        } else if (Array.isArray(message)) {
          for (const item of message) {
            if (typeof item !== "object" || item === null) continue;
            const [carried, body] = received(item, fetcher);
            listener.received(carried, body);
          }
        } else if (isSessionStart(message)) {
          session += 1;
          start2 = message;
          listener.started();
        }
      });
      onDisconnected(() => {
        session += 1;
        start2 = null;
        listener.ended();
      });
    }
  };
}
function disconnected(jquery) {
  if (jquery === void 0) {
    throw new Error("The Shiny transport needs the jQuery that Shiny puts on the page.");
  }
  return (fn) => {
    jquery(document).on("shiny:disconnected", fn);
  };
}
function isSessionStart(message) {
  return typeof message === "object" && message !== null && typeof message.body_url === "string";
}
function framed(frame) {
  const length = new DataView(frame).getUint32(0, true);
  const json = new TextDecoder().decode(new Uint8Array(frame, 4, length));
  const bytes = frame.slice(4 + length);
  return JSON.parse(json).flatMap((item) => {
    if (typeof item !== "object" || item === null) return [];
    const announced = "status" in item && "body" in item ? item.body : null;
    if (typeof announced !== "object" || announced === null) {
      return [[item, null]];
    }
    const body = Promise.resolve(blob([bytes], announced));
    return [[item, body]];
  });
}
function received(item, fetcher) {
  const announced = "status" in item && "body" in item ? item.body : null;
  if (typeof announced !== "object" || announced === null) return [item, null];
  const { data, url, ...body } = announced;
  const reply = { ...item, body };
  let bytes;
  if (data !== void 0) {
    bytes = new Promise((resolve) => {
      resolve(blob([fromBase64(data)], body));
    });
  } else if (url !== void 0) {
    bytes = fetchBody(fetcher, url, body);
  } else {
    bytes = Promise.reject(
      new Error(`R sent no bytes of the body of its reply to ${reply.id}.`)
    );
  }
  bytes.catch(() => void 0);
  return [reply, bytes];
}
async function fetchBody(fetcher, url, body) {
  const response = await fetcher(url);
  if (!response.ok) {
    throw new Error(
      `R served no body at ${url}: ${String(response.status)} ${await response.text()}`
    );
  }
  const bytes = await response.blob();
  fetcher(url, { method: "DELETE" }).then((response2) => response2.text()).catch(() => void 0);
  return blob([bytes], body);
}
function refuseLarger(text, max) {
  if (max === void 0 || text.length * 3 <= max) return;
  const size = new TextEncoder().encode(text).length;
  if (size > max) {
    throw new Error(
      `The message of ${byteCount(size)} is larger than the ${byteCount(max)} that the blockr option \`max_message_size\` allows.`
    );
  }
}
function byteCount(n) {
  return `${n.toLocaleString("en-US")} bytes`;
}
async function post(fetcher, start2, id2, body) {
  if (start2 === null) {
    throw new Error("No session runs that a body could be posted to.");
  }
  const max = start2.max_request_size;
  if (max !== void 0 && body.size > max) {
    throw new Error(
      `The body of request ${id2}, of ${String(body.size)} bytes, is larger than the ${String(max)} bytes that R takes.`
    );
  }
  const url = `${start2.body_url}${start2.body_url.includes("?") ? "&" : "?"}id=${encodeURIComponent(id2)}`;
  const response = await fetcher(url, {
    method: "POST",
    body,
    headers: {
      "Content-Type": body.type === "" ? "application/octet-stream" : body.type
    }
  });
  const text = await response.text();
  if (!response.ok) {
    throw new Error(`R refused the body of request ${id2}: ${text}`);
  }
}
function blob(parts, body) {
  return body.name === void 0 ? new Blob(parts, { type: body.type }) : new File(parts, body.name, { type: body.type });
}
function fromBase64(data) {
  const text = atob(data);
  const bytes = new Uint8Array(text.length);
  for (let i = 0; i < text.length; i += 1) {
    bytes[i] = text.charCodeAt(i);
  }
  return bytes;
}

// srcts/core/blockr-options.ts
function createBlockrOptions(client) {
  const found = /* @__PURE__ */ new Map();
  let batch2;
  function ask(name3) {
    let asked = found.get(name3);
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
        batch2.set(name3, { resolve, reject });
      });
      found.set(name3, asked);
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
      for (const [name3, settle2] of names) {
        found.delete(name3);
        settle2.reject(failure);
      }
      return;
    }
    for (const [name3, settle2] of names) {
      settle2.resolve(Object.hasOwn(values, name3) ? values[name3] ?? null : void 0);
    }
  }
  return {
    async read(name3) {
      if (typeof name3 !== "string" || name3 === "") {
        throw new TypeError("A blockr option is read by its name, a non-empty string.");
      }
      return ask(name3);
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

// srcts/commands/commands.ts
import { context as otelContext, trace as trace3 } from "@opentelemetry/api";
import { computed as computed3, signal as signal4 } from "./vendor-64fbb1b0.js";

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
var name2 = {
  type: "string",
  description: "A name that the user sees and may change, which nothing refers to."
};
var input = {
  type: "string",
  description: 'An input of the block a link goes to, such as "data", or empty for a variadic block, which takes such links in their order.'
};
var state = {
  type: "object",
  description: "Values of a block's state args, which the schema of its class types."
};
var stateArgs = {
  type: "array",
  items: { type: "string" },
  uniqueItems: true,
  description: "Names of a block's state args."
};
var blockIds = {
  type: "array",
  items: blockId,
  uniqueItems: true,
  description: "Ids of blocks, in order."
};
var locked = {
  type: ["boolean", "null"],
  description: "A block's lock, which fixes its state where the board lock is on: true locks the block, false leaves it open, and null follows the board lock."
};
var color = {
  type: ["string", "null"],
  pattern: HEX_COLOR,
  description: 'A hex colour, such as "#66c2a5", which frontends draw a stack in, or null for none. A frontend draws a stack without a colour in a default of its own.'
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
var value = {
  description: "A JSON value, which the schema of what it is set on types."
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
var statePatches = {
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

// srcts/commands/core.ts
var CORE2 = "blockr.core";
function refuse(command2, failures) {
  return refusal(interned(CORE2, command2), failures);
}
var newBlock = {
  registry_id: { ...registryId, description: "The class of the new block." },
  id: {
    ...blockId,
    description: "The new block's id, which is minted where it is left out."
  },
  name: {
    ...name2,
    description: "The new block's name, which its class gives where it is left out."
  },
  state: {
    ...state,
    description: "Values of the new block's state args, which the schema of its class types, in place of those its class starts a block with."
  }
};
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
          name: { ...name2, description: "The block's name, which it keeps where this is left out." },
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
          ...name2,
          description: `The new stack's name, the first free "Stack n" where it is left out.`
        },
        blocks: { ...blockIds, description: "The blocks of the new stack, in order." },
        color: {
          ...color,
          description: "The new stack's colour, which frontends draw it in, or null for none. The stack gets null where this is left out, and a frontend draws a stack without a colour in a default of its own."
        }
      }),
      run(board2, { id: id2, name: name3, blocks: blocks2 = [], color: color2 = null }, { mintId: mintId2 }) {
        const stack = id2 ?? mintId2((id3) => Object.hasOwn(board2.stacks, id3));
        const left2 = leave(board2, stack, blocks2);
        return {
          stacks: {
            add: {
              [stack]: { name: name3 ?? suggestedName(Object.values(board2.stacks)), blocks: blocks2, color: color2 }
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
          name: { ...name2, description: "The stack's name, which it keeps where this is left out." },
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
      args: object({ name: { ...name2, description: "The board's name, which it keeps where this is left out." } }),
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

// srcts/commands/commands.ts
var CommandError = class extends Error {
  // The id of the command that was stopped, such as
  // { package: "blockr.core", id: "remove_block" }. It is left out only where
  // the store refused a batch as a whole, after the dry run of each command's
  // deltas had passed, which the first line says. There, a plugin class's
  // afterStep failed, or returned what the store refuses, and the failures name
  // the class.
  command;
  // What stopped the command:
  // - "registry": the command registry refused to run it, as where no command
  //   has its id, its args fail their schema or the store holds no board.
  // - "preflight": its preflight() answered false. The assistant's edit tool
  //   reads this to tell the model what to check.
  // - "command": the command refused, throwing the refusal() of its context.
  // - "code": the command's own preflight(), prepare() or run() threw
  //   anything else. That is the cause, and the command registry has logged
  //   it at error.
  // - "store": the store refused its deltas. The StoreError is the cause.
  by;
  failures;
  // The command's place in the batch that run() or plan() was given, counted
  // from 0, where it was stopped as one of a batch.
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
function firstLine({ command: command2, by, index }) {
  if (command2 === void 0) {
    return by === "store" ? "The store refused the batch as a whole, after the deltas of each command had passed" : "The command registry refused a command that it cannot name";
  }
  const named4 = idText(command2);
  if (index !== void 0) return `The batch was refused at command ${String(index + 1)}, "${named4}"`;
  if (by === "code") return `The command "${named4}" failed`;
  if (by === "store") return `The store refused the deltas of the command "${named4}"`;
  return `The command "${named4}" refused to run`;
}
function refusal(id2, failures, by = "command") {
  return new CommandError({ command: id2, by, failures });
}
var DROPPED = "A board opened while it prepared, which drops it.";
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
    const named4 = `The command "${idText(id2)}"`;
    if (typeof command2.label !== "string" || command2.label === "") {
      throw new Error(`${named4} has no label.`);
    }
    if (typeof command2.run !== "function") {
      throw new Error(`${named4} has no run().`);
    }
    if (commands.value.has(id2)) {
      throw new Error(`${named4} is registered already.`);
    }
    const validate = command2.args === void 0 ? void 0 : compile(`the args of the command "${idText(id2)}"`, command2.args, "fail their schema");
    const item = {
      id: id2,
      command: command2,
      validate,
      context: { ...shared, refusal: (failures) => refusal(id2, failures) }
    };
    commands.value = new Map([...commands.value, [id2, item]]);
    return () => {
      if (commands.value.get(id2) !== item) return;
      const rest = new Map(commands.value);
      rest.delete(id2);
      commands.value = rest;
    };
  }
  function lookup(name3, given) {
    const id2 = nameOf(name3);
    if (id2 === void 0) {
      throw new CommandError({
        by: "registry",
        failures: [
          `No command is named ${JSON.stringify(name3)}, where a command is named by its id, as core.id("blockr.core", "remove_block") gives it.`
        ]
      });
    }
    const item = commands.value.get(id2);
    if (item === void 0) {
      throw refusal(id2, [`No command "${idText(id2)}" is registered.`], "registry");
    }
    const args = given ?? {};
    const failures = item.validate?.(args) ?? [];
    if (failures.length > 0) {
      throw refusal(id2, failures.map((failure) => `The args ${failure}`), "registry");
    }
    return { item, args };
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
  function allow(item, board, args) {
    const { command: command2, context: context4 } = item;
    const passes2 = attempt2(item, () => command2.preflight?.(board, args, context4) ?? true);
    if (!passes2) {
      throw refusal(
        item.id,
        [`It fails its preflight on the board as it is, with the args ${JSON.stringify(args)}.`],
        "preflight"
      );
    }
  }
  function build(item, board, args) {
    const { command: command2, context: context4 } = item;
    const returned = attempt2(item, () => command2.run(board, args, context4));
    const deltas2 = isDeltas(returned) ? returned : [returned];
    return deltas2.map((delta) => withEdits(command2.undo === false ? { ...delta, undo: false } : delta));
  }
  function deltas(item, args) {
    const board = current2(item.id);
    allow(item, board, args);
    if (item.command.prepare === void 0) return build(item, board, args);
    return prepared(item, board, args);
  }
  async function prepared(item, board, args) {
    const input2 = await prepare(item, board, args);
    if (ended()) throw refusal(item.id, [DROPPED], "registry");
    const now = current2(item.id);
    allow(item, now, args);
    return build(item, now, input2);
  }
  async function prepare(item, board, args) {
    try {
      return await item.command.prepare?.(board, args, item.context);
    } catch (error) {
      throw failed(item, error);
    }
  }
  async function planned(batch2, then) {
    const within = keepContext();
    const checked3 = batch2.map((call, index) => {
      const name3 = isObject(call) ? call.id : call;
      try {
        return lookup(name3, call.args);
      } catch (error) {
        throw inBatch(index, nameOf(name3), error);
      }
    });
    const [first] = checked3;
    if (first === void 0) return then([]);
    const inputs = /* @__PURE__ */ new Map();
    let built = [];
    let again = true;
    while (again) {
      again = false;
      built = [];
      let start2;
      try {
        start2 = current2(first.item.id);
      } catch (error) {
        throw inBatch(0, first.item.id, error);
      }
      let board = start2;
      for (const [index, { item, args }] of checked3.entries()) {
        try {
          allow(item, board, args);
          if (item.command.prepare !== void 0 && !inputs.has(index)) {
            inputs.set(index, await within(() => prepare(item, board, args)));
            if (ended()) throw refusal(item.id, [DROPPED], "registry");
            if (store.board() !== start2) {
              again = true;
              break;
            }
          }
          built.push(...build(item, board, inputs.has(index) ? inputs.get(index) : args));
          board = byStore(item.id, () => store.dryRun(built));
        } catch (error) {
          throw inBatch(index, item.id, error);
        }
      }
    }
    return within(() => then(built));
  }
  function runBatch(batch2, origin) {
    const names = batch2.map((call) => nameOf(isObject(call) ? call.id : void 0));
    const attributes = {
      "blockr.command.packages": names.map((name3) => name3?.package),
      "blockr.command.ids": names.map((name3) => name3?.id),
      ...originAttributes(origin)
    };
    return traced("command batch", attributes, () => planned(batch2, (built) => byStore(void 0, () => store.apply(built, origin))));
  }
  async function traced(name3, attributes, run) {
    const span = tracer().startSpan(name3, { attributes });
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
        const { item, args } = lookup(id2, given);
        allow(item, current2(item.id), args);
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
      const named4 = nameOf(target2);
      const attributes = { ...named4 === void 0 ? {} : idAttributes("blockr.command.id", named4), ...originAttributes(origin) };
      return traced(`command ${named4 === void 0 ? "unnamed" : named4.id}`, attributes, async () => {
        const within = keepContext();
        const { item, args } = lookup(target2, given);
        const step2 = deltas(item, args);
        const ready = Array.isArray(step2) ? step2 : await step2;
        return within(() => byStore(item.id, () => store.apply(ready, origin)));
      });
    },
    async plan(target2, given) {
      if (isBatch(target2)) return planned(target2, (built) => built);
      const { item, args } = lookup(target2, given);
      return deltas(item, args);
    }
  };
  for (const command2 of coreCommands(store)) {
    registry.register(CORE2, command2);
  }
  return registry;
}
function nameOf(name3) {
  return isIdRecord(name3) ? interned(name3.package, name3.id) : void 0;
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
function failed(item, error) {
  if (error instanceof CommandError) return error;
  const failure = new CommandError({ command: item.id, by: "code", failures: [errorMessage(error)], cause: error });
  log.error(failure);
  return failure;
}
function attempt2(item, fn) {
  try {
    return fn();
  } catch (error) {
    throw failed(item, error);
  }
}

// srcts/actions/given.ts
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
function openMenu(start2, parts) {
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
  function entry(action2, state2, actions) {
    return {
      id: ++levels,
      action: action2,
      ...actions === void 0 ? {} : { actions },
      state: state2,
      filter: "",
      values: /* @__PURE__ */ new Map(),
      tried: /* @__PURE__ */ new Set(),
      ticks: /* @__PURE__ */ new Map()
    };
  }
  function place(state2, action2, replacing) {
    const next = entry(action2, state2);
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
  function finish(batch2, action2) {
    if (batch2.length === 0) {
      end();
      return Promise.resolve();
    }
    return closing(parts.run(batch2, action2));
  }
  function closing(ran) {
    ran.catch(() => void 0);
    end(ran);
    return ran;
  }
  function settle2(given, action2, what, replacing) {
    let value2;
    try {
      value2 = given();
    } catch (error) {
      place(failure(action2, what, error), action2, replacing);
      return Promise.resolve();
    }
    if (!isThenable(value2)) return outcome(value2, action2, what, replacing);
    const loading = place({ kind: "loading" }, action2, replacing);
    const current2 = () => !ended && stack.at(-1) === loading;
    return Promise.resolve(value2).then(
      (resolved) => current2() ? outcome(resolved, action2, what, loading) : void 0,
      (error) => {
        if (current2()) place(failure(action2, what, error), action2, loading);
      }
    );
  }
  function outcome(value2, action2, what, replacing) {
    if (what === "quick" && value2 === void 0) {
      if (action2.advanced !== void 0) return advanced(action2, {});
      place(failure(action2, what, new TypeError(NO_LEVEL)), action2, replacing);
      return Promise.resolve();
    }
    if (what !== "quick" && isBatch2(value2)) return finish(value2, action2);
    if ((what === "quick" || what === "pick") && isLevel(value2)) {
      place({ kind: "level", level: value2 }, action2, replacing);
      return Promise.resolve();
    }
    place(failure(action2, what, new TypeError(GAVE[what])), action2, replacing);
    return Promise.resolve();
  }
  function failure(action2, what, error) {
    log.error(new Error(`${SUBJECTS[what]} "${idText(action2)}" failed: ${errorMessage(error)}`, { cause: error }));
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
      const { label, heading, icon, detail, category, checked: checked3 } = row;
      return {
        kind: "item",
        label,
        ...heading === void 0 ? {} : { heading },
        ...icon === void 0 ? {} : { icon },
        ...detail === void 0 ? {} : { detail },
        ...category === void 0 ? {} : { category },
        ...checked3 === void 0 ? {} : { checked: checked3 },
        ...row.advanced !== void 0 && current2.action?.advanced !== void 0 ? { advanced: true } : {}
      };
    }
    if (row.kind === "multi") {
      const ticked = ticks(current2, index, row);
      return {
        kind: "multi",
        label: row.label,
        choices: (choices ?? row.choices).map(({ id: id2, label }) => ({ id: id2, label, picked: ticked.has(id2) }))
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
  function enter(action2) {
    if (action2.run !== void 0) return closing(parts.trigger(action2));
    if (action2.quick !== void 0) return settle2(() => action2.quick?.(parts.board(), parts.target, parts.core()), action2, "quick");
    return advanced(action2, {});
  }
  function advanced(action2, opened) {
    let resolve = () => void 0;
    let reject = () => void 0;
    const ran = closing(
      new Promise((resolved, rejected) => {
        resolve = resolved;
        reject = rejected;
      })
    );
    parts.advanced(action2, opened).then(resolve, reject);
    return ran;
  }
  function openAdvanced(index) {
    const shown2 = at(index);
    if (shown2 === void 0) return Promise.resolve();
    const { current: current2, found } = shown2;
    const { action: action2, state: state2 } = current2;
    if (action2?.advanced === void 0 || state2.kind !== "level") return Promise.resolve();
    let picked = state2.level.picked;
    if (index !== void 0) {
      const row = found?.row;
      if (row?.kind !== "item" || row.advanced === void 0) return Promise.resolve();
      picked = row.advanced;
    }
    if (!parts.applies(action2)) {
      end();
      return Promise.resolve();
    }
    return advanced(action2, {
      ...picked === void 0 ? {} : { picked },
      ...state2.level.filter === true ? { filter: current2.filter } : {}
    });
  }
  function submit(current2, row, index, action2) {
    const value2 = current2.values.get(index) ?? row.value ?? "";
    current2.tried.add(index);
    if (refused2(current2, row, value2) !== void 0) {
      changed();
      return Promise.resolve();
    }
    return settle2(() => row.submit(value2), action2, "submit");
  }
  function applied(current2) {
    const { action: action2, state: state2 } = current2;
    if (action2 === void 0 || state2.kind !== "level") return [];
    return state2.level.rows.flatMap((row, index) => {
      if (row.kind !== "multi" || !current2.ticks.has(index)) return [];
      const ticked = ticks(current2, index, row);
      const before = row.choices.filter((choice) => choice.picked).map(({ id: id2 }) => id2);
      const picked = row.choices.filter((choice) => ticked.has(choice.id)).map(({ id: id2 }) => id2);
      if (picked.length === before.length && picked.every((id2, i) => id2 === before[i])) return [];
      try {
        const batch2 = row.apply(picked);
        if (!isBatch2(batch2)) throw new TypeError(NO_BATCH);
        return batch2;
      } catch (error) {
        parts.failed(action2, new Error(`${SUBJECTS.submit} "${idText(action2)}" failed: ${errorMessage(error)}`, { cause: error }));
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
    const action2 = current2.actions?.[found.index];
    if (action2 !== void 0) {
      if (parts.applies(action2)) return enter(action2);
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
    const ticked = new Set(ticks(current2, found.index, row));
    if (ticked.has(choice)) ticked.delete(choice);
    else ticked.add(choice);
    current2.ticks.set(found.index, ticked);
    changed();
  }
  if ("actions" in start2) {
    const board = parts.board();
    const actions = inMenuOrder(start2.actions);
    stack.push(
      entry(void 0, { kind: "level", level: { rows: actions.map((action2) => actionRow(action2, board, parts.target)) } }, actions)
    );
  } else {
    void enter(start2.action);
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
function actionRow(action2, board, target2) {
  let detail;
  try {
    const given = action2.detail?.(board, target2);
    if (typeof given === "string" && given !== "") detail = given;
  } catch (error) {
    log.error(new Error(`The detail of the board action "${idText(action2)}" failed: ${errorMessage(error)}`, { cause: error }));
  }
  return {
    kind: "item",
    label: action2.label,
    ...action2.icon === void 0 ? {} : { icon: action2.icon },
    ...detail === void 0 ? {} : { detail },
    category: action2.category,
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
  return Array.isArray(value2) && value2.every((call) => isObject(call) && isIdRecord(call.id));
}
function isLevel(value2) {
  if (!isObject(value2) || !Array.isArray(value2.rows)) return false;
  if (!optional(value2.title, "string") || !optional(value2.filter, "boolean")) return false;
  return value2.rows.every(isRow);
}
function isRow(row) {
  if (!isObject(row) || typeof row.label !== "string" || row.label === "") return false;
  switch (row.kind) {
    case "item":
      return typeof row.pick === "function" && [row.heading, row.icon, row.detail, row.category].every((member) => optional(member, "string")) && optional(row.checked, "boolean");
    case "multi":
      return typeof row.apply === "function" && Array.isArray(row.choices) && row.choices.every(
        (choice) => isObject(choice) && typeof choice.id === "string" && typeof choice.label === "string" && typeof choice.picked === "boolean"
      );
    case "text":
      return typeof row.submit === "function" && optional(row.value, "string") && optional(row.check, "function");
    default:
      return false;
  }
}
function optional(member, type) {
  return member === void 0 || typeof member === type;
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
  function render(el, action2, target2, given, finish, left2) {
    const module = action2.advanced;
    const controller = new AbortController();
    const { signal: signal5 } = controller;
    let cleanup;
    let pending = false;
    const gone = () => !signal5.aborted && !pending && !held3(target2);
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
        return Promise.reject(new Error(`The advanced action of the board action "${idText(action2)}" has ended, so its done() runs nothing.`));
      }
      if (pending) {
        return Promise.reject(new Error(`The advanced action of the board action "${idText(action2)}" runs a done() already.`));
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
            `The done() of the advanced action of the board action "${idText(action2)}" takes a batch of commands, as [{ id: core.id("blockr.core", "remove_block"), args: { id: "a" } }], or none.`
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
        failed2(action2, error);
        return end2;
      }
      if (isThenable2(rendered)) {
        Promise.resolve(rendered).then(took, (error) => {
          if (!signal5.aborted) failed2(action2, error);
        });
      } else {
        took(rendered);
      }
    }
    return end2;
  }
  function failed2(action2, error) {
    const why = new Error(`The advanced action of the board action "${idText(action2)}" failed in render(): ${errorMessage(error)}`, { cause: error });
    log.error(why);
    const plugin = parts.classOf(action2);
    parts.raise(
      coreNotification("module_failed", "error", why.message, plugin === void 0 ? {} : { module: sourceModule({ plugin }, plugin.package) })
    );
  }
  function renders(action2, target2) {
    return parts.signal?.aborted !== true && held3(target2) && parts.applies(action2, target2);
  }
  function held3(target2) {
    if (!store.hasBoard()) return false;
    if ("board" in target2) return true;
    const board = store.board();
    const plugins2 = parts.core().plugins.appPlugins();
    const objects = "selection" in target2 ? target2.selection : ["input" in target2 ? { block: target2.block } : target2];
    return objects.every((object2) => holdsObject(board, object2, plugins2));
  }
  function mountIn(shown2, el, other) {
    if (!isElement(el)) {
      throw new TypeError("The `el` of mount() is the element in which core renders the advanced action.");
    }
    const target2 = other === void 0 ? shown2.target : targetGiven(other);
    if (shown2.closed || !renders(shown2.action, target2)) return () => void 0;
    const own2 = sameTarget(target2, shown2.target);
    const { picked, filter } = shown2.opening;
    const given = shown2.first && own2 ? { ...picked === void 0 ? {} : { picked }, ...filter === void 0 ? {} : { filter } } : {};
    const unmount = render(
      el,
      shown2.action,
      target2,
      given,
      (calls, notifier) => finishShown(shown2, own2, calls, notifier),
      () => {
        end(shown2);
      }
    );
    shown2.mounts.add(unmount);
    return () => {
      shown2.mounts.delete(unmount);
      unmount();
    };
  }
  async function finishShown(shown2, own2, calls, notifier) {
    if (calls === void 0 || calls.length === 0) {
      end(shown2);
      return;
    }
    const { opening: opening2 } = shown2;
    const triggered = shown2.first && own2;
    const deltas = await parts.run(calls, {
      ...opening2.call === void 0 ? {} : { call: opening2.call },
      extend: triggered ? opening2.extend : void 0,
      notifier: notifier ?? (triggered ? opening2.notifier : void 0)
    });
    end(shown2, deltas);
  }
  function end(shown2, deltas) {
    if (shown2.closed) return;
    unmountAll(shown2);
    if (shown2.first) {
      shown2.first = false;
      shown2.settle();
    }
    const { ended } = shown2;
    if (ended === void 0) {
      shown2.early = { deltas };
      return;
    }
    attempt(() => {
      if (deltas === void 0) ended();
      else ended(deltas);
    });
  }
  function close(shown2) {
    if (shown2.closed) return;
    shown2.closed = true;
    unmountAll(shown2);
    if (shown2.first) {
      shown2.first = false;
      shown2.settle();
    }
    if (places.get(shown2.key) === shown2) places.delete(shown2.key);
  }
  function unmountAll(shown2) {
    const mounts = [...shown2.mounts];
    shown2.mounts.clear();
    for (const unmount of mounts) unmount();
  }
  function showIn(shown2, args) {
    const { place } = shown2;
    const at = { el: shown2.opening.el, ...parts.signal === void 0 ? {} : { signal: parts.signal } };
    if (place === DIALOG) return parts.dialog(args, at);
    let returned;
    try {
      returned = place(args);
    } catch (error) {
      log.error(
        new Error(`The place that was to show the advanced action of the board action "${idText(args.id)}" failed, so core's dialog shows it: ${errorMessage(error)}`, {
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
    log.error(`The place that shows the advanced action of the board action "${idText(args.id)}" returned no function, which core calls once done() ends it.`);
    return () => void 0;
  }
  function replace(shown2) {
    const before = places.get(shown2.key);
    if (before !== void 0) {
      const { ended } = before;
      if (before.place === DIALOG && ended !== void 0) {
        attempt(() => {
          ended();
        });
      }
      close(before);
    }
    places.set(shown2.key, shown2);
  }
  return {
    open(action2, target2, opening2) {
      if (parts.signal?.aborted === true || action2.advanced === void 0) return Promise.resolve();
      return new Promise((resolve) => {
        const caller = opening2.place;
        const frontend = caller === void 0 ? parts.frontend() : void 0;
        const place = caller?.show ?? frontend ?? DIALOG;
        const key2 = caller !== void 0 ? caller.key : frontend !== void 0 ? FRONTEND : DIALOG;
        const shown2 = {
          action: action2,
          target: target2,
          opening: opening2,
          place,
          key: key2,
          mounts: /* @__PURE__ */ new Set(),
          first: true,
          closed: false,
          ended: void 0,
          early: void 0,
          settle: resolve
        };
        replace(shown2);
        const args = Object.freeze({
          id: interned(action2.package, action2.id),
          title: action2.label,
          target: target2,
          mount: (el, other) => mountIn(shown2, el, other),
          close: () => {
            close(shown2);
          }
        });
        shown2.ended = showIn(shown2, args);
        const { early } = shown2;
        if (early !== void 0 && !shown2.closed) {
          shown2.early = void 0;
          const { ended } = shown2;
          attempt(() => {
            if (early.deltas === void 0) ended();
            else ended(early.deltas);
          });
        }
      });
    },
    mount(el, action2, target2, picked) {
      if (!renders(action2, target2)) return () => void 0;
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
        if (stopped) return;
        if (!held3(target2)) {
          stop();
          return;
        }
        current2 = render(el, action2, target2, given, finish, stop);
      };
      const finish = async (calls, notifier) => {
        if (calls !== void 0 && calls.length > 0) {
          await parts.run(calls, notifier === void 0 ? {} : { notifier });
        }
        again();
      };
      again();
      return stop;
    }
  };
}
function sameTarget(a, b) {
  return JSON.stringify(a) === JSON.stringify(b);
}
function isThenable2(value2) {
  return (typeof value2 === "object" || typeof value2 === "function") && value2 !== null && typeof value2.then === "function";
}

// srcts/ui/blocks.tsx
import { ComboBoxItem, Text } from "@blockr/ui";
import { jsx, jsxs } from "react/jsx-runtime";
function blockItem(board, registry, id2) {
  const block = own(board.blocks, id2);
  const cls = block === void 0 ? void 0 : registry.get(block.registry_id)?.name ?? idText(block.registry_id);
  return { id: id2, name: block?.name ?? id2, detail: cls === void 0 ? id2 : `${id2} \xB7 ${cls}` };
}
function blockTexts(item) {
  return [item.name, item.detail, item.id];
}
function blockRow(item) {
  return /* @__PURE__ */ jsxs(ComboBoxItem, { id: item.id, textValue: item.name, children: [
    /* @__PURE__ */ jsx(Text, { slot: "label", className: "bc:shrink-0 bc:truncate", children: item.name }),
    /* @__PURE__ */ jsx(Text, { slot: "description", children: item.detail })
  ] });
}
function blockName(board, block) {
  return own(board.blocks, block)?.name ?? block;
}
function classInputs(board, registry, block) {
  const held3 = own(board.blocks, block);
  return (held3 === void 0 ? void 0 : registry.get(held3.registry_id)?.inputs) ?? [];
}
function isVariadicBlock(board, registry, block) {
  return classInputs(board, registry, block).includes("...");
}

// srcts/ui/edits.ts
import { useMemo, useState } from "react";
function useEdits(core) {
  const [refusal2, setRefusal] = useState(null);
  return useMemo(() => {
    const opts = { notifier: () => void 0 };
    function run(title, target2, given) {
      setRefusal(null);
      const running2 = isCommandName(target2) ? core.commands.run(target2, given, "user", opts) : typeof given === "function" ? given(target2, opts) : core.commands.run(target2, "user", opts);
      return running2.then(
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
import { useCallback, useSyncExternalStore } from "react";

// srcts/ui/search.ts
import { useState as useState2 } from "react";
import { useFilter } from "@blockr/ui";
function useSearch(all, texts, none = "No options", start2 = "") {
  const { contains } = useFilter({ sensitivity: "base" });
  const [query, setQuery] = useState2(start2);
  const [started, setStarted] = useState2(start2 !== "");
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
import { useState as useState3 } from "react";
import { Button, SearchField } from "@blockr/ui";
import { jsx as jsx2, jsxs as jsxs2 } from "react/jsx-runtime";

// srcts/ui/ui.tsx
import { useRef as useRef2, useState as useState6 } from "react";
import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import { Button as Button2, Icon as Icon2, TextField } from "@blockr/ui";

// srcts/card/footer.tsx
import { useCallback as useCallback2, useId, useState as useState4 } from "react";
import { Icon } from "@blockr/ui";
import { CircleX, Info, TriangleExclamationPoint } from "./vendor-64fbb1b0.js";
import { jsx as jsx3, jsxs as jsxs3 } from "react/jsx-runtime";
var SEVERITIES2 = ["error", "warning", "message"];
function useFooter(status, notifications) {
  const shown2 = useShown(status);
  const opened = useOpened(OPEN_AT_START);
  return { status, shown: shown2, settled: isSettled(status, shown2), notifications, ...opened };
}
function useOpened(atStart) {
  const [open, setOpen] = useState4(atStart);
  const panel = useId();
  const toggle = useCallback2((severity) => {
    setOpen((was) => {
      const next = new Set(was);
      if (!next.delete(severity)) next.add(severity);
      return next;
    });
  }, []);
  return { open, toggle, panel };
}
function Footer({ status, shown: shown2, settled: settled2 }) {
  return /* @__PURE__ */ jsx3(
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
  return /* @__PURE__ */ jsx3(
    "div",
    {
      role: "group",
      "aria-label": "Status",
      "aria-busy": status?.running === true,
      className: `bc:flex bc:flex-wrap bc:items-center bc:gap-2 bc:font-mono bc:text-xs bc:transition-opacity ${className} ${settled2 ? "" : "bc:opacity-50"}`,
      children: pills.map(({ severity, n }) => {
        const mark = MARKS[severity];
        return /* @__PURE__ */ jsxs3(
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
              /* @__PURE__ */ jsx3(SeverityIcon, { severity }),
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
  return /* @__PURE__ */ jsx3("ul", { id: panel, "aria-label": "Conditions", className: "bc:m-0 bc:grid bc:list-none bc:gap-2 bc:p-0", children: listed2.map(({ severity, message }, i) => /* @__PURE__ */ jsx3(Banner, { severity, message }, i)) });
}
function isSettled(status, shown2) {
  return status !== void 0 && status === shown2 && !status.running;
}
function counted(status, notifications, severity) {
  const n = notifications.filter((notification) => notification.severity === severity).length;
  return severity === "message" && (status?.reason ?? null) !== null ? n + 1 : n;
}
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
function Banner({ severity, message }) {
  const mark = MARKS[severity];
  return /* @__PURE__ */ jsxs3(
    "li",
    {
      "data-severity": severity,
      className: `bc:flex bc:items-start bc:gap-2 bc:rounded-md bc:border-0 bc:border-l-4 bc:px-3 bc:py-2 ${mark.border} ${mark.tint}`,
      children: [
        /* @__PURE__ */ jsx3("span", { className: `bc:mt-0.5 ${mark.text}`, children: /* @__PURE__ */ jsx3(SeverityIcon, { severity }) }),
        /* @__PURE__ */ jsxs3("span", { className: "bc:grid bc:min-w-0 bc:gap-0.5", children: [
          /* @__PURE__ */ jsx3("span", { className: `bc:font-sans bc:text-xs bc:font-semibold ${mark.text}`, children: mark.label }),
          /* @__PURE__ */ jsx3("span", { className: "bc:font-mono bc:text-xs bc:whitespace-pre-wrap", children: message })
        ] })
      ]
    }
  );
}
function SeverityIcon({ severity }) {
  return /* @__PURE__ */ jsx3(Icon, { icon: SEVERITY_ICONS[severity], size: 12 });
}
var SEVERITY_ICONS = {
  error: CircleX,
  warning: TriangleExclamationPoint,
  message: Info
};
function useShown(status) {
  const [kept, setKept] = useState4(void 0);
  const now = status !== void 0 && status.status !== "stale" && status.status !== "unevaluated" ? status : void 0;
  if (now !== void 0 && now !== kept) setKept(now);
  return now ?? kept;
}
var OPEN_AT_START = /* @__PURE__ */ new Set(["error"]);

// srcts/card/mounted.tsx
import { useLayoutEffect, useRef } from "react";
import { jsx as jsx4 } from "react/jsx-runtime";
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
    const start2 = () => {
      if (!gone) cleanup = mount(el);
    };
    if (deferred) queueMicrotask(start2);
    else start2();
    return () => {
      gone = true;
      queueMicrotask(() => {
        cleanup?.();
      });
    };
  }, [mount, deferred]);
  return /* @__PURE__ */ jsx4("div", { ref, role: label === void 0 ? void 0 : "region", "aria-label": label, className, ...data });
}

// srcts/card/status.ts
import { useState as useState5 } from "react";
function useSized(status) {
  const ready = status?.status === "ready";
  const [sized, setSized] = useState5(ready);
  if (ready && !sized) setSized(true);
  return sized || ready;
}

// srcts/ui/ui.tsx
import { jsx as jsx5, jsxs as jsxs4 } from "react/jsx-runtime";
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
  const root = createRoot(el);
  flushSync(() => {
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
  return /* @__PURE__ */ jsxs4(
    "div",
    {
      role: "alert",
      className: `bc:flex bc:items-start bc:gap-2 bc:rounded-md bc:border-0 bc:border-l-4 bc:px-3 bc:py-2 ${mark.border} ${mark.tint}`,
      children: [
        /* @__PURE__ */ jsx5("span", { className: `bc:mt-0.5 ${mark.text}`, children: /* @__PURE__ */ jsx5(SeverityIcon, { severity: "error" }) }),
        /* @__PURE__ */ jsxs4("div", { className: "bc:grid bc:min-w-0 bc:flex-1 bc:gap-1 bc:text-sm bc:break-words", children: [
          /* @__PURE__ */ jsx5("p", { className: `bc:m-0 bc:font-semibold ${mark.text}`, children: title }),
          reasons2.length === 1 ? /* @__PURE__ */ jsx5("p", { className: "bc:m-0 bc:whitespace-pre-wrap", children: reasons2[0] }) : /* @__PURE__ */ jsx5("ul", { className: "bc:m-0 bc:list-disc bc:pl-5", children: reasons2.map((reason, i) => /* @__PURE__ */ jsx5("li", { className: "bc:whitespace-pre-wrap", children: reason }, i)) })
        ] })
      ]
    }
  );
}

// srcts/picker/picker.tsx
import { useMemo as useMemo2, useState as useState7 } from "react";
import { flushSync as flushSync2 } from "react-dom";
import { Button as Button3, ComboBox, ComboBoxItem as ComboBoxItem2, ComboBoxSection, Form, Select, SelectItem, Text as Text2, TextField as TextField2 } from "@blockr/ui";
import { useBoard } from "@blockr/core/react";
import { jsx as jsx6, jsxs as jsxs5 } from "react/jsx-runtime";
function BlockPicker({ core, mode, done, filter = "", autofocus = false }) {
  const registry = core.blockRegistry();
  const edits = useEdits(core);
  const [picked, setPicked] = useState7(void 0);
  const [input2, setInput] = useState7(void 0);
  const [inputName, setInputName] = useState7("");
  const [place, setPlace] = useState7(void 0);
  const [id2, setId] = useState7("");
  const [name3, setName] = useState7("");
  const [errors, setErrors] = useState7({});
  const [busy, setBusy] = useState7(false);
  const takes = mode.kind === "after" || mode.kind === "on";
  const options = useMemo2(() => blockClasses([...registry.values()].filter((entry2) => !takes || entry2.inputs.length > 0)), [registry, takes]);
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
      ...optional2("id", blockIdError(id2, core.store.board())),
      ...link.kind === "name" ? optional2("input", inputNameError(inputName, link.taken)) : {}
    };
  }
  async function submit(event) {
    event.preventDefault();
    const form = event.currentTarget;
    const found = check2();
    flushSync2(() => {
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
      ...filled("name", name3)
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
  return /* @__PURE__ */ jsxs5(
    Form,
    {
      "aria-label": "Add block",
      validationBehavior: "aria",
      onSubmit: (event) => {
        void submit(event);
      },
      children: [
        /* @__PURE__ */ jsx6(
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
            onChange: (key2) => {
              setPicked(key2 === null ? void 0 : Number(key2));
              if (takes) setInput(void 0);
              setErrors((now) => without3(now, "registry"));
            },
            children: (category) => /* @__PURE__ */ jsx6(ComboBoxSection, { id: category.id, title: category.name, items: category.items, children: (item) => /* @__PURE__ */ jsxs5(ComboBoxItem2, { id: item.key, textValue: item.name, children: [
              /* @__PURE__ */ jsx6(Text2, { slot: "label", className: "bc:shrink-0 bc:truncate", children: item.name }),
              item.description === "" ? null : /* @__PURE__ */ jsx6(Text2, { slot: "description", children: item.description }),
              item.pkg === null ? null : /* @__PURE__ */ jsx6("span", { className: BADGE, children: item.pkg })
            ] }) })
          }
        ),
        link.kind === "pick" ? /* @__PURE__ */ jsx6(
          Select,
          {
            label: link.label,
            isRequired: true,
            items: link.inputs.map((input3) => ({ id: input3 })),
            value: chosen ?? null,
            onChange: (key2) => {
              if (key2 !== null) setInput(String(key2));
            },
            children: (item) => /* @__PURE__ */ jsx6(SelectItem, { id: item.id, children: item.id })
          }
        ) : null,
        link.kind === "name" ? /* @__PURE__ */ jsxs5("div", { className: places === void 0 ? "bc:grid" : "bc:grid bc:grid-cols-2 bc:items-start bc:gap-2", children: [
          /* @__PURE__ */ jsx6(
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
                setErrors((now) => without3(now, "input"));
              },
              onBlur: () => {
                setErrors((now) => ({ ...now, ...optional2("input", inputNameError(inputName, link.taken)) }));
              }
            }
          ),
          places === void 0 ? null : /* @__PURE__ */ jsx6(
            Select,
            {
              label: "Position",
              isRequired: true,
              items: Array.from({ length: places.length + 1 }, (_, i) => ({ id: String(i + 1) })),
              value: position === void 0 ? null : String(position),
              isDisabled: places.length === 0,
              onChange: (key2) => {
                if (key2 !== null) setPlace(Number(key2));
              },
              children: (item) => /* @__PURE__ */ jsx6(SelectItem, { id: item.id, children: item.id })
            }
          )
        ] }) : null,
        link.kind === "fixed" ? /* @__PURE__ */ jsx6("p", { className: classes.hint, children: link.line }) : null,
        link.kind === "no_free_inputs" ? /* @__PURE__ */ jsx6("p", { className: classes.alert, children: link.why }) : null,
        /* @__PURE__ */ jsxs5("div", { className: "bc:grid bc:grid-cols-2 bc:items-start bc:gap-2", children: [
          /* @__PURE__ */ jsx6(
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
                setErrors((now) => without3(now, "id"));
              },
              onBlur: () => {
                setErrors((now) => ({ ...now, ...optional2("id", blockIdError(id2, core.store.board())) }));
              }
            }
          ),
          /* @__PURE__ */ jsx6(
            TextField2,
            {
              label: "Name",
              value: name3,
              placeholder: entry?.block_name,
              description: "Optional. The class's name where left empty.",
              autoComplete: "off",
              onChange: setName
            }
          )
        ] }),
        /* @__PURE__ */ jsx6("div", { children: /* @__PURE__ */ jsx6(Button3, { type: "submit", variant: "primary", isDisabled: busy || link.kind === "no_free_inputs", children: "Add block" }) }),
        /* @__PURE__ */ jsx6(Refusal, { refusal: edits.refusal })
      ]
    }
  );
}
function linkChoice(mode, board, registry, entry) {
  if (mode.kind === "before") {
    const target2 = own(board.blocks, mode.to);
    const free = freeInputs(board, registry, mode.to) ?? [];
    const name3 = target2?.name ?? mode.to;
    const of = `of "${name3}"`;
    if (mode.input !== void 0 && mode.input !== "") return fixedInput(free, mode.input, name3);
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
function fixedInput(free, input2, name3) {
  const named4 = `the input "${input2}" of "${name3}"`;
  if (free.includes(input2)) return { kind: "fixed", input: input2, line: `The new block feeds ${named4}.` };
  return { kind: "no_free_inputs", why: `A link feeds ${named4} already.` };
}
function pickedBatch(core, mode, on, args, into, before) {
  const block = typeof args.id === "string" ? args.id : core.mintId((id2) => Object.hasOwn(core.store.board().blocks, id2));
  const add = { id: interned(CORE2, "add_block"), args: { ...args, id: block } };
  const linked = (from, to, id2) => ({
    id: interned(CORE2, "add_link"),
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
      return [add, linked(block, mode.to, link), { id: interned(CORE2, "change_link"), args: { id: link, before } }];
    }
    case "on":
      return on === void 0 ? [] : [add, linked(on.from, block), { id: interned(CORE2, "change_link"), args: { id: mode.link, from: block } }];
  }
}
function linksInto(board, to) {
  return Object.keys(board.links).filter((id2) => own(board.links, id2)?.to === to);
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
function isVariadic(free) {
  return free.length === 1 && free[0] === "";
}
function blockClasses(entries) {
  return entries.map(classItem).sort(byGroupAndName);
}
function classItem(entry) {
  const registryId2 = interned(entry.package, entry.id);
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
function byCategory(items) {
  const categories = /* @__PURE__ */ new Map();
  for (const item of items) {
    const members = categories.get(item.category) ?? [];
    members.push(item);
    categories.set(item.category, members);
  }
  return [...categories].map(([name3, members]) => ({ id: `category:${name3}`, name: name3, items: members }));
}
var BADGE = "bc:ml-auto bc:shrink-0 bc:rounded-sm bc:border bc:border-border bc:px-1 bc:text-xs bc:text-muted-foreground";
function filled(arg, value2) {
  const trimmed = value2.trim();
  return trimmed === "" ? {} : { [arg]: trimmed };
}
function optional2(key2, error) {
  return error === void 0 ? {} : { [key2]: error };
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
function without3(errors, key2) {
  return Object.fromEntries(Object.entries(errors).filter(([field]) => field !== key2));
}

// srcts/actions/icons.ts
import { iconMarkup } from "@blockr/ui";
import { Box, Layers, Link, Trash } from "./vendor-64fbb1b0.js";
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

// srcts/actions/targets.ts
var KINDS2 = {
  board: true,
  block: true,
  input: true,
  link: true,
  stack: true,
  option: true,
  plugin: true,
  selection: true
};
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

// srcts/actions/add.tsx
import { jsx as jsx7 } from "react/jsx-runtime";
function addingBoardActions(registry) {
  const adds = (taking) => [...registry().values()].some((entry) => !taking || hasInput(entry));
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
function classLevel(core, taking, batch2) {
  const registry = core.blockRegistry();
  const entries = [...registry.values()].filter((entry) => !taking || hasInput(entry));
  return {
    filter: true,
    rows: blockClasses(entries).map((item) => ({
      kind: "item",
      label: item.name,
      heading: item.category,
      ...item.icon === "" ? {} : { icon: item.icon },
      ...item.pkg === null ? {} : { detail: item.pkg },
      pick() {
        const entry = registry.get(item.registryId);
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
    render({ el, core, target: target2, filter, done }) {
      const at = mode(target2);
      if (at === void 0) return () => void 0;
      const autofocus = filter !== void 0 || focused.delete(el);
      return drawForm(
        el,
        /* @__PURE__ */ jsx7(
          BlockPicker,
          {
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
          }
        )
      );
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

// srcts/actions/inputs.tsx
import { useState as useState8 } from "react";
import { flushSync as flushSync3 } from "react-dom";
import { Button as Button4, ComboBox as ComboBox2, Form as Form2, GridList, GridListItem, Icon as Icon3, TextField as TextField3, useDragAndDrop } from "@blockr/ui";
import { X } from "./vendor-64fbb1b0.js";
import { useBoard as useBoard2 } from "@blockr/core/react";
import { jsx as jsx8, jsxs as jsxs6 } from "react/jsx-runtime";
var ADD_LINK = interned(CORE2, "add_link");
var CHANGE_LINK = interned(CORE2, "change_link");
var REMOVE_LINK = interned(CORE2, "remove_link");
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
  variadic: variadic2,
  prepare,
  children
}) {
  const edits = useEdits(core);
  const [busy, setBusy] = useState8(false);
  const name3 = blockName(board, block);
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
    await edits.run(`Could not change the inputs of the block "${name3}".`, calls, done);
    setBusy(false);
  }
  return /* @__PURE__ */ jsxs6(
    Form2,
    {
      "aria-label": "Change inputs",
      validationBehavior: "aria",
      className: "bc:font-sans bc:text-sm",
      onSubmit: (event) => {
        void submit(event);
      },
      children: [
        /* @__PURE__ */ jsx8("p", { className: classes.hint, children: variadic2 ? `The inputs of the block "${name3}", which it takes in this order.` : `The inputs of the block "${name3}".` }),
        children,
        /* @__PURE__ */ jsx8("div", { className: "bc:flex bc:gap-2", children: /* @__PURE__ */ jsx8(Button4, { type: "submit", variant: "primary", isDisabled: busy, children: "Apply" }) }),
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
  const changes2 = [];
  const adds = [];
  const minted = /* @__PURE__ */ new Set();
  for (const input2 of classInputs(board, registry, block)) {
    const source = shownSource(board, registry, block, input2, given);
    const id2 = linkFeeding(board, registry, block, input2);
    const from = id2 === void 0 ? void 0 : own(board.links, id2)?.from;
    if (id2 === void 0) {
      if (source !== null) adds.push({ id: ADD_LINK, args: { id: mint(core, minted), from: source, to: block, input: input2 } });
    } else if (source === null) {
      removes.push({ id: REMOVE_LINK, args: { id: id2 } });
    } else if (source !== from) {
      changes2.push({ id: CHANGE_LINK, args: { id: id2, from: source } });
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
  return /* @__PURE__ */ jsxs6("div", { className: "bc:flex bc:items-end bc:gap-2", children: [
    /* @__PURE__ */ jsx8(
      ComboBox2,
      {
        label: input2,
        ...search,
        value: source,
        placeholder: "Search blocks",
        isRequired: source !== null,
        className: "bc:min-w-0 bc:flex-1",
        onChange: (key2) => {
          if (key2 !== null) onChange(String(key2));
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
  const [changes2, setChanges] = useState8(UNCHANGED);
  const [checked3, setChecked] = useState8(/* @__PURE__ */ new Set());
  const shown2 = shownInputs(board, block, changes2);
  const { dragAndDropHooks } = useDragAndDrop({
    getItems: (keys) => [...keys].map((key2) => ({ "text/plain": String(key2) })),
    onReorder(event) {
      const [moved] = [...event.keys];
      if (moved === void 0) return;
      const keys = shown2.map(({ key: key2 }) => key2);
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
    error: checked3.has(input2.key) ? nameError(board, shown2, input2.key) : void 0
  }));
  function prepare() {
    flushSync3(() => {
      setChecked(new Set(shown2.map(({ key: key2 }) => key2)));
    });
    return shown2.some(({ key: key2 }) => nameError(board, shown2, key2) !== void 0) ? void 0 : variadicBatch(core, board, block, shown2);
  }
  return /* @__PURE__ */ jsxs6(InputsForm, { ...parts, variadic: true, prepare, children: [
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
function shownInputs(board, block, changes2) {
  const removed = new Set(changes2.removed);
  const held3 = (from) => from !== void 0 && Object.hasOwn(board.blocks, from);
  const links = createGraph(board).linksInto(block).flatMap((id2) => {
    const link = own(board.links, id2);
    if (link === void 0 || removed.has(id2)) return [];
    const change = own(changes2.links, id2);
    const from = change?.from;
    return [{ key: id2, from: held3(from) ? from : link.from, input: change?.input ?? link.input }];
  });
  const inputs = [...links, ...changes2.added.filter(({ from }) => held3(from))];
  const { order } = changes2;
  if (order === void 0) return inputs;
  const place = ({ key: key2 }) => {
    const at = order.indexOf(key2);
    return at === -1 ? order.length : at;
  };
  return inputs.sort((a, b) => place(a) - place(b));
}
function withChange(changes2, key2, change) {
  if (changes2.added.some((input2) => input2.key === key2)) {
    return { ...changes2, added: changes2.added.map((input2) => input2.key === key2 ? { ...input2, ...change } : input2) };
  }
  return { ...changes2, links: { ...changes2.links, [key2]: { ...own(changes2.links, key2), ...change } } };
}
function withRemoved(changes2, key2) {
  if (changes2.added.some((input2) => input2.key === key2)) {
    return { ...changes2, added: changes2.added.filter((input2) => input2.key !== key2) };
  }
  return { ...changes2, removed: [...changes2.removed, key2] };
}
function reordered(keys, moved, target2, position) {
  const others = keys.filter((key2) => key2 !== moved);
  const at = others.indexOf(target2);
  if (moved === target2 || position === "on" || at === -1) return null;
  const index = position === "before" ? at : at + 1;
  const next = [...others.slice(0, index), moved, ...others.slice(index)];
  return next.every((key2, i) => key2 === keys[i]) ? null : next;
}
function nameError(board, shown2, key2) {
  const input2 = shown2.find((other) => other.key === key2);
  if (input2 === void 0 || input2.input.trim() === own(board.links, key2)?.input) return void 0;
  const taken = shown2.flatMap((other) => other.key === key2 ? [] : [other.input.trim()]);
  return inputNameError(input2.input, taken);
}
function variadicBatch(core, board, block, shown2) {
  const into = createGraph(board).linksInto(block);
  const minted = /* @__PURE__ */ new Set();
  const order = [];
  const changes2 = [];
  const adds = [];
  for (const { key: key2, from, input: input2 } of shown2) {
    const name3 = input2.trim();
    const link = own(board.links, key2);
    if (link === void 0) {
      const id2 = mint(core, minted);
      order.push(id2);
      adds.push({ id: ADD_LINK, args: { id: id2, from, to: block, ...name3 === "" ? {} : { input: name3 } } });
      continue;
    }
    order.push(key2);
    const args = { ...from === link.from ? {} : { from }, ...name3 === link.input ? {} : { input: name3 } };
    if (Object.keys(args).length > 0) changes2.push({ id: CHANGE_LINK, args: { id: key2, ...args } });
  }
  const kept = into.filter((id2) => order.includes(id2));
  return [
    ...into.filter((id2) => !order.includes(id2)).map((id2) => ({ id: REMOVE_LINK, args: { id: id2 } })),
    ...changes2,
    ...adds,
    ...moves([...kept, ...minted], order)
  ];
}
function moves(from, to) {
  if (from.length === to.length && from.every((id2, i) => id2 === to[i])) return [];
  return to.map((id2) => ({ id: CHANGE_LINK, args: { id: id2, before: null } }));
}
function inputText(board, { from, input: input2 }, place) {
  const source = blockName(board, from);
  const name3 = input2.trim();
  return name3 === "" ? `Input ${String(place)}, from ${source}` : `Input ${String(place)}, ${name3}, from ${source}`;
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
  return /* @__PURE__ */ jsxs6("div", { className: "bc:flex bc:min-w-0 bc:flex-1 bc:items-center bc:gap-2", onPointerDownCapture: holdStill, children: [
    /* @__PURE__ */ jsx8(
      ComboBox2,
      {
        "aria-label": `Source of ${what}`,
        ...search,
        value: input2.from,
        placeholder: "Search blocks",
        isRequired: true,
        className: "bc:min-w-0 bc:flex-1",
        onChange: (key2) => {
          if (key2 !== null && String(key2) !== input2.from) onChange({ from: String(key2) });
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
      onChange: (key2) => {
        if (key2 !== null) onAdd(String(key2));
      },
      children: blockRow
    }
  );
}
function RemoveButton({ label, onPress }) {
  return /* @__PURE__ */ jsx8(Button4, { variant: "quiet", "aria-label": label, onPress, className: "bc:size-7 bc:shrink-0 bc:justify-center bc:p-0", children: /* @__PURE__ */ jsx8("span", { title: label, className: "bc:flex bc:size-full bc:items-center bc:justify-center", children: /* @__PURE__ */ jsx8(Icon3, { icon: X, size: 10 }) }) });
}
var ROW = "bc:rounded-md bc:border bc:border-border bc:bg-muted bc:py-1 bc:data-dragging:opacity-60";

// srcts/actions/link-form.tsx
import { useState as useState9 } from "react";
import { flushSync as flushSync4 } from "react-dom";
import { Button as Button5, ComboBox as ComboBox3, Form as Form3, Select as Select2, SelectItem as SelectItem2, TextField as TextField4 } from "@blockr/ui";
import { useBoard as useBoard3 } from "@blockr/core/react";
import { jsx as jsx9, jsxs as jsxs7 } from "react/jsx-runtime";
var ADD_LINK2 = interned(CORE2, "add_link");
var CHANGE_LINK2 = interned(CORE2, "change_link");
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
    const fixed2 = given.to === block ? "to" : "from";
    const start2 = fixed2 === "to" ? { ...given, to: block } : { ...given, from: block };
    return drawForm(el, /* @__PURE__ */ jsx9(LinkForm, { core, start: start2, fixed: fixed2, done }));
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
  const name3 = block === void 0 ? "" : blockName(board, block);
  if (end === "from") return `A link from "${name3}".`;
  return input2 === void 0 ? `A link into "${name3}".` : `A link into the input "${input2}" of "${name3}".`;
}
function EditLink({ core, id: id2, done }) {
  const link = useBoard3(core, (board) => own(board.links, id2));
  return link === void 0 ? null : /* @__PURE__ */ jsx9(LinkForm, { core, editing: { id: id2, link }, done });
}
function LinkForm({
  core,
  start: start2 = {},
  fixed: fixed2,
  fixedInput: fixedInput2,
  editing,
  done
}) {
  const except = editing?.id;
  const [from, setFrom] = useState9(editing?.link.from ?? start2.from);
  const [to, setTo] = useState9(editing?.link.to ?? start2.to);
  const [input2, setInput] = useState9(editing?.link.input ?? start2.input);
  const [name3, setName] = useState9(
    () => editing !== void 0 && isVariadicBlock(core.store.board(), core.blockRegistry(), editing.link.to) ? editing.link.input : ""
  );
  const [place, setPlace] = useState9(void 0);
  const [errors, setErrors] = useState9({});
  const [busy, setBusy] = useState9(false);
  const edits = useEdits(core);
  const { source, target: target2, fromOptions, toOptions, variadic: variadic2, offered, chosen, hint, taken, among, fixedLine, targetName, few } = useBoard3(
    core,
    (board) => {
      const registry = core.blockRegistry();
      const others = withoutLink(board, except);
      const held3 = (block) => block !== void 0 && own(board.blocks, block) !== void 0;
      const source2 = held3(from) ? from : void 0;
      const target3 = held3(to) ? to : void 0;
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
      ...variadic2 ? optional3("input", inputNameError(name3, taken)) : {}
    };
  }
  function batch2(source2, target3) {
    const linkInput = fixedInput2 ?? (variadic2 ? name3.trim() : chosen);
    const link = { from: source2, to: target3, ...linkInput === void 0 ? {} : { input: linkInput } };
    const moved = among !== void 0 && position !== void 0 && position !== among.place;
    const before = moved ? among.others[position - 1] ?? null : void 0;
    if (editing === void 0) {
      const id2 = core.mintId((minted) => Object.hasOwn(core.store.board().links, minted));
      const added = { id: ADD_LINK2, args: { id: id2, ...link } };
      return before === void 0 ? [added] : [added, { id: CHANGE_LINK2, args: { id: id2, before } }];
    }
    return [{ id: CHANGE_LINK2, args: { id: editing.id, ...link, ...before === void 0 ? {} : { before } } }];
  }
  async function submit(event) {
    event.preventDefault();
    const form = event.currentTarget;
    const found = check2();
    flushSync4(() => {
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
    Form3,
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
            ComboBox3,
            {
              label: "From",
              ...fromSearch,
              value: source ?? null,
              placeholder: "Search blocks",
              isInvalid: errors.from !== void 0,
              errorMessage: errors.from,
              onChange: (key2) => {
                setFrom(key2 === null ? void 0 : String(key2));
                setErrors((now) => without3(now, "from"));
              },
              children: blockRow
            }
          ),
          fixed2 === "to" ? null : /* @__PURE__ */ jsx9(
            ComboBox3,
            {
              label: "To",
              ...toSearch,
              value: target2 ?? null,
              placeholder: "Search blocks",
              isInvalid: errors.to !== void 0,
              errorMessage: errors.to,
              description: toOptions.length === 0 ? "No block takes a link from this block." : void 0,
              onChange: (key2) => {
                setTo(key2 === null ? void 0 : String(key2));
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
            TextField4,
            {
              label: "Input name",
              value: name3,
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
                setErrors((now) => ({ ...now, ...optional3("input", inputNameError(name3, taken)) }));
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
              onChange: (key2) => {
                if (key2 !== null) setPlace(Number(key2));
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
            onChange: (key2) => {
              if (key2 !== null) setInput(String(key2));
            },
            children: (item) => /* @__PURE__ */ jsx9(SelectItem2, { id: item.id, children: item.id })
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
function optional3(key2, error) {
  return error === void 0 ? {} : { [key2]: error };
}

// srcts/actions/links.ts
var CREATE_LINK = "add_link_action";
var EDIT_LINK = "edit_link_action";
var ADD_LINK3 = interned(CORE2, "add_link");
var CHANGE_LINK3 = interned(CORE2, "change_link");
function createLinkAction(parts) {
  return {
    id: CREATE_LINK,
    label: "Create link",
    icon: LINK,
    on: ["block", "input", "board"],
    category: "add",
    offers(board, target2, lock) {
      if (lock.board) return false;
      const joining = joiningOn(board, parts);
      if ("board" in target2) return [...joining.takers].some((to) => fedBy(joining, to, true).length > 0);
      const block = heldBlock(board, target2);
      if (block === void 0) return false;
      const input2 = inputOf(target2);
      if (input2 !== void 0) return fedBy(joining, block, true, input2).length > 0;
      return feeds(joining, block, true).length > 0 || fedBy(joining, block, true).length > 0;
    },
    quick(board, target2, core) {
      const block = heldBlock(board, target2);
      if (block === void 0) return void 0;
      const joining = joiningOn(board, parts);
      const input2 = inputOf(target2);
      if (input2 !== void 0) {
        const rows2 = fedBy(joining, block, false, input2).map(
          (from) => ({ ...quickBlock(board, joining.registry, from), heading: "Take from", pick: () => newLink(core, parts, from, block, input2) })
        );
        return rows2.length === 0 ? void 0 : { filter: true, rows: rows2 };
      }
      const rows = [
        ...feeds(joining, block).map(
          (to) => ({ ...quickBlock(board, joining.registry, to), heading: "Send to", pick: () => newLink(core, parts, block, to) })
        ),
        ...fedBy(joining, block).map(
          (from) => ({ ...quickBlock(board, joining.registry, from), heading: "Take from", pick: () => newLink(core, parts, from, block) })
        )
      ];
      return rows.length === 0 ? void 0 : { filter: true, rows };
    },
    advanced: createLinkForm,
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
      const held3 = heldLink(board, target2);
      if (held3 === void 0) return void 0;
      const [id2, link] = held3;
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
    advanced: editLinkForm,
    role: "edit_link_role"
  };
}
function newLink(core, parts, from, to, input2) {
  const board = core.store.board();
  const adding = (into) => [
    {
      id: ADD_LINK3,
      args: { id: core.mintId((id2) => Object.hasOwn(core.store.board().links, id2)), from, to, ...into === void 0 ? {} : { input: into } }
    }
  ];
  if (input2 !== void 0) return adding(input2);
  const free = freeInputs(board, parts.blockRegistry(), to) ?? [];
  if (free.length < 2) return adding();
  return {
    title: `Into which input of ${blockName(board, to)}?`,
    picked: { from, to },
    rows: free.filter((input3) => parts.preflight(ADD_LINK3, { from, to, input: input3 })).map((input3) => ({ kind: "item", label: input3, pick: () => adding(input3) }))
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
function feeds(joining, block, first = false) {
  const upstream = joining.graph.withUpstream([block]);
  return passing(
    [...joining.takers].filter((to) => !upstream.has(to)),
    (to) => joining.preflight(ADD_LINK3, { from: block, to }),
    first
  );
}
function fedBy(joining, block, first = false, input2) {
  const takes = input2 === void 0 ? joining.takers.has(block) : freeInputs(joining.board, joining.registry, block)?.includes(input2) === true;
  if (!takes) return [];
  const downstream = joining.graph.withDownstream([block]);
  return passing(
    Object.keys(joining.board.blocks).filter((from) => !downstream.has(from)),
    (from) => joining.preflight(ADD_LINK3, { from, to: block, ...input2 === void 0 ? {} : { input: input2 } }),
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
  return Object.keys(board.blocks).filter((from) => from !== link.from && !downstream.has(from) && parts.preflight(CHANGE_LINK3, { id: id2, from })).map((from) => ({ ...quickBlock(board, registry, from), pick: () => [{ id: CHANGE_LINK3, args: { id: id2, from } }] }));
}
function inputRows(board, registry, parts, id2, link) {
  return classInputs(board, registry, link.to).filter((input2) => input2 !== link.input && parts.preflight(CHANGE_LINK3, { id: id2, input: input2 })).map((input2) => {
    const other = linkFeeding(board, registry, link.to, input2, id2);
    const from = other === void 0 ? void 0 : own(board.links, other)?.from;
    return {
      kind: "item",
      label: input2,
      ...from === void 0 ? {} : { detail: `swaps with ${blockName(board, from)}` },
      pick: () => [{ id: CHANGE_LINK3, args: { id: id2, input: input2 } }]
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
      return input2 === link.input ? [] : [{ id: CHANGE_LINK3, args: { id: id2, input: input2 } }];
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

// srcts/actions/stack-form.tsx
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
  ComboBox as ComboBox4,
  ComboBoxSection as ComboBoxSection2,
  Form as Form4,
  TextField as TextField5
} from "@blockr/ui";
import { useBoard as useBoard4 } from "@blockr/core/react";
import { jsx as jsx10, jsxs as jsxs8 } from "react/jsx-runtime";
var ADD_STACK = interned(CORE2, "add_stack");
var CHANGE_STACK = interned(CORE2, "change_stack");
var PALETTE = ["#66c2a5", "#fc8d62", "#8da0cb", "#e78ac3", "#a6d854", "#ffd92f", "#e5c494", "#b3b3b3"];
function suggestedColor(stacks) {
  const used = new Set(stacks.map((stack) => stack.color?.toLowerCase()));
  return PALETTE.find((color2) => !used.has(color2)) ?? PALETTE[stacks.length % PALETTE.length] ?? PALETTE[0];
}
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
  const [name3, setName] = useState10(editing?.stack.name ?? "");
  const [color2, setColor] = useState10(
    () => editing === void 0 ? suggestedColor(Object.values(core.store.board().stacks)) : editing.stack.color
  );
  const [blocks, setBlocks] = useState10(editing?.stack.blocks ?? given);
  const fixed2 = editing === void 0 && given.length > 0;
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
      line: fixed2 ? stackOf(board, kept2) : void 0
    };
  });
  const search = useSearch(options, blockTexts, "The board holds no block.");
  const sections = [
    { id: "free", title: "In no stack", items: search.items.filter((item) => item.free) },
    { id: "held", title: "In another stack", items: search.items.filter((item) => !item.free) }
  ].filter((section) => section.items.length > 0);
  function batch2() {
    const trimmed = name3.trim();
    const hex3 = color2 === null ? null : stackColor(color2);
    if (editing === void 0) {
      const id3 = core.mintId((minted) => Object.hasOwn(core.store.board().stacks, minted));
      return [{ id: ADD_STACK, args: { id: id3, blocks: kept, color: hex3, ...trimmed === "" ? {} : { name: trimmed } } }];
    }
    const { id: id2, stack } = editing;
    const changed = {
      ...trimmed === "" || trimmed === stack.name ? {} : { name: trimmed },
      ...sameBlocks(kept, stack.blocks) ? {} : { blocks: kept },
      ...sameColor(hex3, stack.color) ? {} : { color: hex3 }
    };
    return Object.keys(changed).length === 0 ? [] : [{ id: CHANGE_STACK, args: { id: id2, ...changed } }];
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
    Form4,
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
            TextField5,
            {
              label: "Name",
              value: name3,
              placeholder: fallbackName,
              description: editing === void 0 ? `Optional. "${fallbackName}" where left empty.` : void 0,
              autoComplete: "off",
              onChange: setName
            }
          ),
          /* @__PURE__ */ jsx10(StackColor, { color: color2, onChange: setColor })
        ] }),
        fixed2 ? null : /* @__PURE__ */ jsx10(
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

// srcts/actions/stacks.ts
var CREATE_STACK = "add_stack_action";
var EDIT_STACK = "edit_stack_action";
var ADD_TO_STACK = "add_to_stack_action";
var ADD_STACK2 = interned(CORE2, "add_stack");
var CHANGE_STACK2 = interned(CORE2, "change_stack");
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
      const rows = [nameRow(suggestedName(Object.values(board.stacks)), (name3) => newStack(core, blocks, name3))];
      return blocks.length === 0 ? { rows } : { title: `New stack of ${blocksLabel(board, blocks)}`, rows };
    },
    advanced: createStackForm,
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
      const held3 = heldStack(board, target2);
      if (held3 === void 0) return void 0;
      const [id2, stack] = held3;
      return {
        rows: [
          levelItem("Colour\u2026", { title: `Colour of ${stack.name}`, rows: colourRows(board, id2, stack) }),
          levelItem("Blocks\u2026", { title: `Blocks in ${stack.name}`, filter: true, rows: [blocksRow(board, id2, stack)] })
        ]
      };
    },
    advanced: editStackForm,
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
    offers: (board, target2, lock) => !lock.board && joinable(board, heldBlocks(board, target2)).length > 0,
    quick(board, target2) {
      const blocks = heldBlocks(board, target2);
      const stacks = joinable(board, blocks);
      if (stacks.length === 0) return void 0;
      return {
        title: `Add ${blocksLabel(board, blocks)} to`,
        rows: stacks.map(
          ([id2, stack]) => ({
            kind: "item",
            label: stack.name,
            icon: swatch(stack.color),
            detail: count(stack.blocks.length),
            pick: () => [{ id: CHANGE_STACK2, args: { id: id2, blocks: [...stack.blocks, ...blocks.filter((block) => !stack.blocks.includes(block))] } }]
          })
        )
      };
    },
    role: "add_to_stack_role"
  };
}
function newStack(core, blocks, name3) {
  return [
    {
      id: ADD_STACK2,
      args: {
        id: core.mintId((id2) => Object.hasOwn(core.store.board().stacks, id2)),
        name: name3,
        color: suggestedColor(Object.values(core.store.board().stacks)),
        blocks
      }
    }
  ];
}
function joinable(board, blocks) {
  return Object.entries(board.stacks).filter(([, stack]) => blocks.some((block) => !stack.blocks.includes(block)));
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
        pick: () => [{ id: CHANGE_STACK2, args: { id: id2, color: color2 } }]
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
    apply: (picked) => [{ id: CHANGE_STACK2, args: { id: id2, blocks: [...picked] } }]
  };
}
function count(blocks) {
  return blocks === 1 ? "1 block" : `${String(blocks)} blocks`;
}
function blocksLabel(board, blocks) {
  const [only] = blocks;
  return blocks.length === 1 && only !== void 0 ? blockName(board, only) : count(blocks.length);
}
function heldStack(board, target2) {
  if (!("stack" in target2)) return void 0;
  const stack = own(board.stacks, target2.stack);
  return stack === void 0 ? void 0 : [target2.stack, stack];
}

// srcts/actions/core.ts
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
          rows: [nameRow(object2.name, (name3) => name3 === object2.name ? [] : [{ id: object2.command, args: { id: object2.id, name: name3 } }])]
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
      advanced: editInputs,
      role: "edit_inputs_role"
    },
    editStackAction(),
    addToStackAction(),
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
  // Puts the blocks that the target holds into a stack that the board holds.
  { id: "add_to_stack_role", on: ["block", "selection"], default: "add_to_stack_action" },
  // Removes the block, the link or the stack.
  { id: "remove_block_role", on: ["block"], default: "remove_block_action" },
  { id: "remove_link_role", on: ["link"], default: "remove_link_action" },
  { id: "remove_stack_role", on: ["stack"], default: "remove_stack_action" },
  // Removes every link, block and stack of the selection.
  { id: "remove_selected_role", on: ["selection"], default: "remove_selected_action" }
];
function checkedPlayer(role, action2) {
  if (action2 === void 0) return { why: "no package registers that board action" };
  if (action2.role !== role.id) {
    return { why: action2.role === void 0 ? "that board action names no role" : `that board action names the role "${action2.role}"` };
  }
  if (action2.on.length !== role.on.length || action2.on.some((kind) => !role.on.includes(kind))) {
    return { why: `the on of that board action names ${quoted(action2.on)}, where the targets of the role are ${quoted(role.on)}` };
  }
  if (role.advanced === true && action2.advanced === void 0) {
    return { why: "that board action has no advanced action, which callers of the role mount" };
  }
  return { player: action2 };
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
    const named4 = `${of} gives the role "${id2}"`;
    const kinds = kindsFailure(role.on, "is empty, so that no board action could play it");
    if (kinds !== void 0) {
      throw new Error(`${named4}, whose on ${kinds}.`);
    }
    const fallback = role.default;
    if (typeof fallback !== "string" || fallback === "") {
      throw new Error(
        `${named4}, whose default ${JSON.stringify(fallback)} is no id of a board action of the class, as "append_block_action".`
      );
    }
    if (role.advanced !== void 0 && role.advanced !== true) {
      throw new Error(`${named4}, whose advanced is neither true nor left out.`);
    }
    const checked3 = role;
    const listed2 = actions.find((action2) => action2.id === fallback);
    const found = checkedPlayer(checked3, listed2);
    if ("why" in found) {
      const why = listed2 === void 0 ? "it is no board action that the class lists" : found.why;
      throw new Error(`${named4}, whose default "${fallback}" cannot play it, since ${why}.`);
    }
    return checked3;
  });
}

// srcts/actions/actions.ts
var NO_BOARD2 = "Core opens no board, since the blockr option board_actions holds for every board of the app.";
function createBoardActions(parts) {
  let registered = coreBoardActions(parts).map((action2) => Object.freeze({ ...action2, package: CORE2 }));
  const classes2 = /* @__PURE__ */ new Map();
  const roles = new Map(
    CORE_ROLES.map((role) => [role.id, { role, plugin: void 0 }])
  );
  const fallbackOf = (role) => {
    const held3 = roles.get(role);
    if (held3 === void 0) return void 0;
    return find({ package: held3.plugin?.package ?? CORE2, id: held3.role.default });
  };
  const find = (id2) => registered.find((each) => each.package === id2.package && each.id === id2.id);
  const players = /* @__PURE__ */ new Map();
  let offered;
  function player(role) {
    const action2 = players.get(role);
    return action2 !== void 0 && registered.includes(action2) ? action2 : void 0;
  }
  function inMenus() {
    const places = new Map(registered.map((action2, i) => [action2, i]));
    const placeOf = (action2, i) => {
      const fallback = action2.role === void 0 ? void 0 : fallbackOf(action2.role);
      return (fallback === void 0 ? void 0 : places.get(fallback)) ?? i;
    };
    return registered.map((action2, i) => ({ action: action2, at: placeOf(action2, i), i })).filter(({ action: action2 }) => action2.role === void 0 || player(action2.role) === action2).sort((a, b) => a.at - b.at || a.i - b.i).map(({ action: action2 }) => action2);
  }
  return {
    register(plugin, givenActions, givenRoles) {
      if (givenActions === void 0 && givenRoles === void 0) return () => void 0;
      const actions = givenActions === void 0 ? [] : checked2(plugin, givenActions, new Set(registered.filter((each) => each.package === plugin.package).map(({ id: id2 }) => id2)));
      const taken = () => new Map([...roles.values()].map(({ role, plugin: by }) => [role.id, by === void 0 ? CORE2 : by.package]));
      const listed2 = givenRoles === void 0 ? [] : checkedRoles(plugin, givenRoles, taken(), actions);
      registered = [...registered, ...actions];
      for (const action2 of actions) classes2.set(action2, plugin);
      for (const role of listed2) roles.set(role.id, { role, plugin });
      offered = void 0;
      return () => {
        registered = registered.filter((action2) => !actions.includes(action2));
        for (const action2 of actions) classes2.delete(action2);
        for (const role of listed2) {
          if (roles.get(role.id)?.role === role) roles.delete(role.id);
          players.delete(role.id);
        }
        offered = void 0;
      };
    },
    registered: () => registered,
    classOf: (action2) => classes2.get(action2),
    role: (id2) => roles.get(id2)?.role,
    choosePlayers(value2) {
      const picks = picksOf(value2);
      players.clear();
      offered = void 0;
      const failures = [];
      for (const [role, id2] of picks) {
        if (!roles.has(role)) failures.push(`${picking(id2, role)}, but no package registers that role.`);
      }
      for (const { role } of roles.values()) {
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
function picking(action2, role) {
  return `The blockr option board_actions picks the board action "${idText(action2)}" to play the role "${role}"`;
}
function picksOf(value2) {
  if (value2 === void 0 || Array.isArray(value2) && value2.length === 0) return /* @__PURE__ */ new Map();
  if (isObject(value2)) {
    const entries = Object.entries(value2);
    if (entries.every((entry) => isIdRecord(entry[1]))) {
      return new Map(entries.map(([role, pick2]) => [role, pick2]));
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
  return given.map((action2) => {
    if (!isObject(action2)) {
      throw new Error(`${of} gives a board action that is no object.`);
    }
    const { id: id2 } = action2;
    if (typeof id2 !== "string" || id2 === "") {
      throw new Error(`${of} gives a board action whose id ${JSON.stringify(id2)} is no non-empty string, as "remove_block_action".`);
    }
    const named4 = `${of} gives the board action "${id2}"`;
    if (action2.package !== void 0 && action2.package !== plugin.package) {
      throw new Error(`${named4} with the package ${JSON.stringify(action2.package)}, where core sets the package of its class, ${plugin.package}.`);
    }
    if (ids2.has(id2)) {
      throw new Error(`${named4}, which has the id of another board action of ${plugin.package}.`);
    }
    ids2.add(id2);
    if (typeof action2.label !== "string" || action2.label === "") {
      throw new Error(`${named4} without a label.`);
    }
    if (action2.icon !== void 0 && typeof action2.icon !== "string") {
      throw new Error(`${named4}, whose icon is no string of SVG markup.`);
    }
    const kinds = kindsFailure(action2.on, "is empty, so that no menu would offer it");
    if (kinds !== void 0) {
      throw new Error(`${named4}, whose on ${kinds}.`);
    }
    if (typeof action2.category !== "string" || action2.category === "") {
      throw new Error(`${named4} without a category.`);
    }
    for (const member of ["detail", "offers", "run", "quick"]) {
      if (action2[member] !== void 0 && typeof action2[member] !== "function") {
        throw new Error(`${named4}, whose ${member} is no function.`);
      }
    }
    const { advanced } = action2;
    if (advanced !== void 0 && (!isObject(advanced) || typeof advanced.render !== "function")) {
      throw new Error(`${named4}, whose advanced has no render() function.`);
    }
    const asks = ["quick", "advanced"].filter((member) => action2[member] !== void 0);
    if (action2.run !== void 0 && asks.length > 0) {
      throw new Error(`${named4}, which has run beside ${asks.join(" and ")}, while run is for a board action that asks the user nothing.`);
    }
    if (action2.run === void 0 && asks.length === 0) {
      throw new Error(`${named4}, which has none of run, quick and advanced.`);
    }
    const { role } = action2;
    if (role !== void 0 && (typeof role !== "string" || role === "")) {
      throw new Error(`${named4}, whose role ${JSON.stringify(role)} is no role's id, as "append_block_role".`);
    }
    return Object.freeze({ ...action2, package: plugin.package });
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
  function applies(action2, board, target2) {
    if (!action2.on.includes(kindOf(target2))) return false;
    if (action2.offers === void 0) return true;
    try {
      return action2.offers(board, target2, lock);
    } catch (error) {
      log.error(new Error(`The offers of the board action "${idText(action2)}" failed: ${errorMessage(error)}`, { cause: error }));
      return false;
    }
  }
  function on(target2) {
    if (!store.hasBoard()) return [];
    const board = store.board();
    return actions.offered().filter((action2) => applies(action2, board, target2));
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
    const action2 = actions.registered().find((each) => each.package === id2.package && each.id === id2.id);
    if (action2 === void 0) {
      throw new Error(`No board action "${idText(id2)}" is registered.`);
    }
    return action2.role === void 0 || actions.player(action2.role) === action2 ? action2 : void 0;
  }
  async function batchOf(action2, target2, notifier) {
    let batch2;
    try {
      batch2 = await action2.run?.(store.board(), target2, parts.core());
    } catch (error) {
      throw failed2(action2, new Error(`The board action "${idText(action2)}" failed: ${errorMessage(error)}`, { cause: error }), notifier);
    }
    if (batch2 !== void 0 && !isBatch2(batch2)) {
      throw failed2(
        action2,
        new TypeError(
          `The run of the board action "${idText(action2)}" returned no batch of commands, as [{ id: core.id("blockr.core", "remove_block"), args: { id: "a" } }].`
        ),
        notifier
      );
    }
    return batch2;
  }
  function failed2(action2, failure, notifier) {
    log.error(failure);
    const plugin = actions.classOf(action2);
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
  function notifierOf(given, action2) {
    const { notifier } = given;
    return notifier === void 0 ? void 0 : (notifications) => {
      notifier(notifications, action2);
    };
  }
  async function runBatch(batch2, batching2, planned = false) {
    if (batch2.length === 0) return [];
    const core = parts.core();
    const { extend, notifier } = batching2;
    let deltas = [];
    let added = [];
    if (extend !== void 0 || planned) {
      try {
        deltas = await core.commands.plan(batch2);
      } catch (error) {
        refused2(error, void 0, notifier);
        throw error;
      }
    }
    if (extend !== void 0) {
      const extra = extend(deltas);
      if (!isBatch2(extra)) {
        throw new TypeError(
          `The \`extend\` of ${batching2.call ?? "the call"} returned no batch of commands, as [{ id: core.id("blockr.core", "remove_block"), args: { id: "a" } }].`
        );
      }
      added = extra;
    }
    await core.commands.run([...batch2, ...added], "user", notifier === void 0 ? void 0 : { notifier });
    return deltas;
  }
  function batching(given, action2) {
    return { call: given.call, extend: given.extend, notifier: notifierOf(given, action2) };
  }
  async function runOf(action2, target2, given) {
    const batch2 = await batchOf(action2, target2, notifierOf(given, action2));
    if (batch2 !== void 0) await runBatch(batch2, batching(given, action2));
  }
  const advanced = createAdvanced({
    store,
    core: parts.core,
    applies: (action2, target2) => store.hasBoard() && applies(action2, store.board(), target2),
    run: (batch2, how) => runBatch(batch2, how, true),
    frontend: () => parts.frontend?.(),
    dialog: parts.dialog,
    raise: (notification) => {
      raiseAgain(notification);
    },
    classOf: (action2) => actions.classOf(action2),
    ...signal5 === void 0 ? {} : { signal: signal5 }
  });
  function openingOf(given, action2, opened = {}) {
    return { ...batching(given, action2), el: given.el, place: given.advanced, ...opened };
  }
  function open(start2, target2, given, closed) {
    void shown2?.close().catch(() => void 0);
    let hide;
    const menu = openMenu(start2, {
      board: () => store.board(),
      target: target2,
      core: parts.core,
      applies: (action2) => store.hasBoard() && applies(action2, store.board(), target2),
      run: async (batch2, action2) => {
        await runBatch(batch2, batching(given, action2));
      },
      trigger: (action2) => runOf(action2, target2, given),
      advanced: (action2, opened) => advanced.open(action2, target2, openingOf(given, action2, opened)),
      failed(action2, failure) {
        failed2(action2, failure, notifierOf(given, action2));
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
      const checked3 = targetGiven(target2);
      const given = optionsGiven(opts, "menu()");
      if (signal5?.aborted === true) return;
      const offered = on(checked3);
      if (offered.length > 0) open({ actions: offered }, checked3, given);
    },
    async trigger(id2, target2, opts) {
      const checked3 = targetGiven(target2);
      const given = optionsGiven(opts, "trigger()");
      const action2 = registered(id2);
      if (action2 === void 0 || signal5?.aborted === true || !store.hasBoard() || !applies(action2, store.board(), checked3)) return;
      if (action2.run !== void 0) {
        await runOf(action2, checked3, given);
        return;
      }
      if (action2.quick === void 0) {
        await advanced.open(action2, checked3, openingOf(given, action2));
        return;
      }
      await new Promise((resolve, reject) => {
        open({ action: action2 }, checked3, given, (ran) => {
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
      const checked3 = targetGiven(target2);
      const action2 = registered(id2);
      if (action2 === void 0) return () => void 0;
      if (action2.advanced === void 0) {
        const playing = typeof id2 === "string" ? `, which plays the role "${id2}",` : "";
        throw new Error(`The board action "${idText(action2)}"${playing} has no advanced action to mount.`);
      }
      return advanced.mount(given, action2, checked3, picked);
    }
  };
}
function optionsGiven(opts, call) {
  const given = isObject(opts) ? opts : {};
  const { el, anchor, extend, notifier, advanced } = given;
  if (!isElement(el)) {
    throw new TypeError(`The \`el\` of ${call} is the element that the user triggered from, to which the keyboard's focus returns.`);
  }
  if (anchor === void 0 ? call === "menu()" : !isRect(anchor)) {
    throw new TypeError(`The \`anchor\` of ${call} is the box at which the menu opens, a DOMRect.`);
  }
  if (extend !== void 0 && typeof extend !== "function") {
    throw new TypeError(`The \`extend\` of ${call} is a function.`);
  }
  if (notifier !== void 0 && typeof notifier !== "function") {
    throw new TypeError(`The \`notifier\` of ${call} is a function.`);
  }
  if (advanced !== void 0 && typeof advanced !== "function") {
    throw new TypeError(`The \`advanced\` of ${call} is a function, which shows an advanced action in a place of the caller's.`);
  }
  return {
    call,
    el,
    anchor,
    // Each is called as a method of the options, as a caller may write it.
    extend: extend === void 0 ? void 0 : (deltas) => extend.call(given, deltas),
    notifier: notifier === void 0 ? void 0 : (notifications, action2) => {
      notifier.call(given, notifications, action2);
    },
    advanced: advanced === void 0 ? void 0 : { show: (args) => advanced.call(given, args), key: advanced }
  };
}
function isRect(value2) {
  return isObject(value2) && ["x", "y", "width", "height"].every((key2) => typeof value2[key2] === "number");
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

// srcts/actions/dialog.tsx
import { flushSync as flushSync5 } from "react-dom";
import { createRoot as createRoot2 } from "react-dom/client";
import { Button as Button7, Dialog, Heading, Modal } from "@blockr/ui";
import { jsx as jsx11, jsxs as jsxs9 } from "react/jsx-runtime";
var showDialog = (args, at) => {
  const doc = at.el.ownerDocument;
  const host = doc.createElement("div");
  doc.body.append(host);
  const root = createRoot2(host);
  let open = true;
  const offAbort = at.signal === void 0 ? () => void 0 : onAbort(at.signal, hide);
  function hide() {
    if (!open) return;
    open = false;
    offAbort();
    root.unmount();
    host.remove();
    args.close();
    const active = doc.activeElement;
    if ((active === null || active === doc.body) && at.el.isConnected) at.el.focus({ preventScroll: true });
  }
  flushSync5(() => {
    root.render(/* @__PURE__ */ jsx11(CoreDialog, { args, onClose: hide }));
  });
  return () => {
    hide();
  };
};
function CoreDialog({ args, onClose }) {
  const { mount } = args;
  return /* @__PURE__ */ jsx11(
    Modal,
    {
      isOpen: true,
      onOpenChange: (isOpen) => {
        if (!isOpen) onClose();
      },
      className: WIDTH,
      children: /* @__PURE__ */ jsx11(Dialog, { children: /* @__PURE__ */ jsxs9("div", { className: "bc:grid bc:gap-3", children: [
        /* @__PURE__ */ jsxs9("div", { className: "bc:flex bc:items-center bc:justify-between bc:gap-2", children: [
          /* @__PURE__ */ jsx11(Heading, { slot: "title", className: "bc:m-0 bc:font-sans bc:text-base bc:font-semibold", children: args.title }),
          /* @__PURE__ */ jsx11(Button7, { variant: "secondary", onPress: onClose, children: "Close" })
        ] }),
        /* @__PURE__ */ jsx11(Mounted, { mount, deferred: true, className: "bc:min-w-0" })
      ] }) })
    }
  );
}
var WIDTH = "bc:min-w-[min(420px,100%)]";

// srcts/actions/module.ts
var MENU_OPTION = "board_action_menu";
var CORE_MENU = interned("blockr.core", "board_action_menu");
async function menuModule(loader, value2) {
  const named4 = value2 === void 0 ? CORE_MENU : menuOf(value2);
  if (named4 === void 0) {
    throw new Error(
      `Core opens no board, since the blockr option ${MENU_OPTION} names no module by its package and id, as ${JSON.stringify(CORE_MENU)}, but holds ${JSON.stringify(value2)}.`
    );
  }
  const id2 = interned(named4.package, named4.id);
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
  const named4 = id2 === void 0 ? "The module" : `The module "${id2}"`;
  return (menu, at) => {
    const doc = at.el.ownerDocument;
    let cleanup;
    try {
      cleanup = module.render({ menu: forModule(menu), el: at.el, anchor: at.anchor });
    } catch (error) {
      throw new Error(`${named4} failed to draw a menu of board actions: ${errorMessage(error)}`, { cause: error });
    }
    return () => {
      try {
        if (typeof cleanup === "function") cleanup();
      } catch (error) {
        log.error(new Error(`${named4} failed as a menu of board actions closed: ${errorMessage(error)}`, { cause: error }));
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

// srcts/core/plugins.ts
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
  const running2 = new Map(
    [...deps.plugins].map(([id2, { name: name3 }]) => [id2, Object.freeze({ name: name3 })])
  );
  function appPlugins2() {
    return store.hasBoard() ? running2 : NONE;
  }
  function pluginClass(given) {
    const plugin = givenPluginClassId(given, "pluginClass()");
    const def = appPlugins2().has(plugin) ? registeredClass(plugin) : void 0;
    if (def === void 0) throw new Error(`The app runs no plugin "${idText(plugin)}" on the open board.`);
    return def;
  }
  function storage() {
    const [id2] = inRole(appPlugins2().keys(), registeredClass, "storage");
    return id2 === void 0 ? void 0 : pluginClass(id2).storage;
  }
  function frontend() {
    const [id2] = inRole(appPlugins2().keys(), registeredClass, "frontend");
    const drawn2 = id2 === void 0 ? void 0 : pluginClass(id2).frontend;
    if (id2 === void 0 || drawn2 === void 0) return void 0;
    return { frontend: drawn2, plugin: id2, added: added.get(id2) ?? NOTHING_FAILED };
  }
  let started = false;
  async function start2() {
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
      const named4 = optionsOf(plugin);
      const kept = keepOptions(named4, `the plugin class "${idText(plugin)}"`, () => {
        if (ended()) return;
        end();
        lacking(named4);
      });
      stopKeeping = kept.stop;
      const failures = await kept.added;
      if (ended()) return;
      if (failures.length > 0) {
        kept.stop();
        lacking(named4);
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
  return { appPlugins: appPlugins2, pluginClass, storage, mountPlugin, frontend, start: start2 };
}

// srcts/core/requests.ts
var ATTEMPTS3 = 3;
async function pluginRequest(deps, named4, name3, args, opts) {
  const plugin = givenPluginClassId(named4, "A plugin's request");
  if (!deps.plugins.appPlugins().has(plugin)) {
    throw new Error(`The app runs no plugin "${idText(plugin)}" on the open board, so its request did not go to R.`);
  }
  if (typeof name3 !== "string" || name3 === "") {
    throw new TypeError(`A request of the plugin "${idText(plugin)}" is named by a non-empty string.`);
  }
  if (!isObject(args)) {
    throw new TypeError(`The args of the request "${name3}" of the plugin "${idText(plugin)}" are an object.`);
  }
  const reads = opts.reads ?? [];
  if (!Array.isArray(reads) || !reads.every((block) => typeof block === "string")) {
    throw new TypeError(`The blocks that the request "${name3}" of the plugin "${idText(plugin)}" reads are an array of their ids.`);
  }
  const notifier = givenNotifier(opts, `the request "${name3}" of the plugin "${idText(plugin)}"`);
  const what = `The request "${name3}" of the plugin "${idText(plugin)}"`;
  const module = sourceModule({ plugin }, plugin.package);
  const inCaller = keepContext();
  const handOn = (conditions) => {
    deps.replied(module, { type: "plugin", name: name3 }, conditions, notifier);
  };
  for (let attempt3 = 1; ; attempt3++) {
    const revisions = await evaluateReads2(deps, what, reads, opts.signal);
    const { reply, body } = await inCaller(
      () => deps.scheduler.request(
        { kind: "request", type: "plugin", plugin, name: name3, args: { ...args }, reads: revisions },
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
        throw new RequestError(`R cancelled the request "${name3}" of the plugin "${idText(plugin)}".`, { status: "cancelled" });
      default:
        handOn(conditions);
        throw new RequestError(`R replied ${reply.status} to the request "${name3}" of the plugin "${idText(plugin)}".`, {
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
    keepOptions: (ids2, by, failed2) => mounts.keepOptions(ids2, by, failed2),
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
    request: (plugin, name3, args = {}, opts = {}) => pluginRequest({ plugins: plugins2, scheduler, replied: notifications.replied }, plugin, name3, args, opts),
    id: interned,
    module: (id2) => loader.module(givenModuleId(id2)),
    blockrOption: (name3) => blockrOptions.read(name3),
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
  function edit(opts, call, fn) {
    const notifier = givenNotifier(opts, call);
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
    const entries = Object.entries(given);
    const [entry] = entries;
    if (entries.length === 1 && entry !== void 0) {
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
  const holds = (object2, board) => holdsObject(board, object2, plugins2.appPlugins());
  const offStore = store.subscribe((_change, board) => {
    const kept = selected.filter((object2) => holds(object2, board));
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
      const lacking = given.find((object2) => !store.hasBoard() || !holds(object2, store.board()));
      if (lacking !== void 0) throw new Error(unheld(lacking));
      if (sameIds(selected.map(objectKey), given.map(objectKey))) return;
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
  const copies = /* @__PURE__ */ new Map();
  for (const object2 of given) {
    const copy = Object.freeze(internedObject({ ...object2 }));
    const key2 = objectKey(copy);
    if (!copies.has(key2)) copies.set(key2, copy);
  }
  return Object.freeze([...copies.values()]);
}
function objectKey(object2) {
  return JSON.stringify(object2);
}
function unheld(object2) {
  if ("block" in object2) return `The board holds no block ${JSON.stringify(object2.block)} to select.`;
  if ("link" in object2) return `The board holds no link ${JSON.stringify(object2.link)} to select.`;
  if ("stack" in object2) return `The board holds no stack ${JSON.stringify(object2.stack)} to select.`;
  if ("option" in object2) return `The board holds no board option "${idText(object2.option)}" to select.`;
  return `The app runs no plugin "${idText(object2.plugin)}" to select.`;
}

// srcts/core/frontends.ts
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
  let drawn2;
  let next;
  function end() {
    const current2 = drawn2;
    if (current2 === void 0) return;
    drawn2 = void 0;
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
        if (drawn2 === current2) end();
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
      drawn2 = current2;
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
      const current2 = drawn2;
      if (current2?.board !== signal5 || current2.frontend.advanced === void 0) return void 0;
      const { frontend } = current2;
      return (args) => frontend.advanced?.(args) ?? (() => void 0);
    },
    async show(object2, signal5) {
      const current2 = drawn2;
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

// srcts/core/migrations.ts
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
  const held3 = /* @__PURE__ */ new Map();
  const raised = /* @__PURE__ */ new Map();
  const again = /* @__PURE__ */ new Map();
  const replacing = /* @__PURE__ */ new Map();
  const left2 = /* @__PURE__ */ new Set();
  const listeners = /* @__PURE__ */ new Set();
  let all = NONE2;
  let count2 = 0;
  let ended = false;
  const stops = [];
  function publish() {
    all = Object.freeze([...held3.values()]);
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
    const gone = /* @__PURE__ */ new Set([
      ...(change.delta.blocks?.rm ?? []).map((block) => key({ block })),
      ...(change.delta.links?.rm ?? []).map((link) => key({ link })),
      ...(change.delta.stacks?.rm ?? []).map((stack) => key({ stack }))
    ]);
    if (gone.size === 0) return;
    for (const object2 of gone) left2.add(object2);
    const goes = (object2) => object2 !== void 0 && gone.has(key(object2));
    let moved = false;
    for (const [id2, notification] of held3) {
      if (!goes(notification.about) && !goes(notification.source.module?.object)) continue;
      held3.delete(id2);
      raised.delete(id2);
      moved = true;
    }
    for (const [what, holding] of replacing) {
      if (goes(holding.object)) replacing.delete(what);
    }
    if (moved) publish();
  });
  stops.push(offStore);
  function end() {
    if (ended) return;
    ended = true;
    for (const stop of stops) stop();
    const had = held3.size > 0;
    held3.clear();
    raised.clear();
    again.clear();
    replacing.clear();
    left2.clear();
    if (had) publish();
    listeners.clear();
  }
  if (signal5?.aborted === true) end();
  else if (signal5 !== void 0) onAbort(signal5, end);
  function replace(what, object2, next) {
    let moved = false;
    for (const id2 of replacing.get(what)?.ids ?? []) {
      if (!next.has(id2) && held3.delete(id2)) moved = true;
    }
    for (const [id2, notification] of next) {
      const had = held3.get(id2);
      if (had !== void 0 && jsonEqual(had, notification)) continue;
      held3.set(id2, notification);
      moved = true;
    }
    if (next.size === 0) replacing.delete(what);
    else replacing.set(what, { object: object2, ids: [...next.keys()] });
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
    return replace(JSON.stringify(["status", block]), about, next);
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
    if (replace(JSON.stringify(["request", by, request]), about, next)) publish();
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
    if (!held3.has(id2)) {
      held3.set(id2, frozen(id2, given));
      publish();
    }
    return () => {
      const holding = raised.get(id2);
      if (holding?.delete(token) !== true || holding.size > 0) return;
      raised.delete(id2);
      if (held3.delete(id2)) publish();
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
      if (left2.has(key(about))) {
        log.debug(`Core drops a notification that ${raiser(module.object)} raised about ${named3(about)}, which has left the board.`);
      } else {
        log.error(`Core drops a notification that ${raiser(module.object)} raised about ${named3(about)}, ${unknown(about)}.`);
      }
      return nothing;
    }
    const id2 = `module-${String(++count2)}`;
    held3.set(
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
      if (held3.delete(id2)) publish();
    };
  };
  return {
    api: {
      notify(named4, notification) {
        const plugin = givenPluginClassId(named4, "A plugin's notification");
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
function key(object2) {
  return JSON.stringify(object2);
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
function start(options) {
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
  let running2;
  const holdsBoard = () => running2?.store.hasBoard() === true;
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
    askReload(running2?.notifications.raise);
    if (changed.length === 0) adopt(hello);
    if (restarting !== void 0) {
      const waiting2 = restarting;
      restarting = void 0;
      waiting2.resolve(latest ?? first);
      return;
    }
    running2?.scheduler.session();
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
    const drawing = options.showMenu === void 0 ? menuModule(loader, boardActionMenu) : Promise.resolve(options.showMenu);
    drawing.catch(() => void 0);
    const store = createStore({ hello: reply, signal: signal5, migration: (id2) => migrations.get(id2) });
    const notifications = createNotifications(store, { signal: signal5, plugins: appPlugins(reply) });
    const { raise } = notifications;
    askReload(raise);
    const commands = createCommands(store, {
      signal: signal5,
      lock: reply.lock,
      randId,
      blockrOption: (name3) => blockrOptions.read(name3)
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
    const bound = later === void 0 ? reply.bound : void 0;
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
        open: (given, opts) => reopen(given, controller, opts),
        check: (text) => afterMigrations(text, store, () => store.check(text)),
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
    running2 = { store, scheduler, core, notifications, controller };
    let dropped = [];
    let failure;
    if (later === void 0) {
      const instead = alone ? void 0 : await named4(reply, store, core, signal5, raise, opening2);
      await migrations.prepare(instead?.text ?? reply.board, blockRegistry(reply));
      if (instead === void 0) {
        dropped = await opening2.step("store.open", () => store.open(reply));
      } else {
        try {
          dropped = await opening2.step("store.open", () => store.open(instead.text));
        } catch (error) {
          log.error(asError(error));
          raise(
            coreNotification(
              "board_open_failed",
              "error",
              `The board that the storage plugin "${idText(instead.plugin)}" named did not open, so core opens the board that R sent: ${errorMessage(error)}`,
              { module: sourceModule({ plugin: instead.plugin }, instead.plugin.package) }
            )
          );
          await migrations.prepare(reply.board, blockRegistry(reply));
          dropped = await opening2.step("store.open", () => store.open(reply));
        }
      }
    } else {
      try {
        await migrations.prepare(later.text, blockRegistry(reply));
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
        options.frontEnds?.card?.(core, signal5);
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
      const refused2 = (cls.commands ?? []).flatMap((command2) => {
        try {
          commands.register(id2.package, command2);
          return [];
        } catch (error) {
          return [errorMessage(error)];
        }
      });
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
  async function named4(reply, store, core, signal5, raise, opening2) {
    if (reply.lock.load) return void 0;
    const classes2 = store.plugins.registered();
    const plugin = [...appPlugins(reply).keys()].find((id2) => classes2.get(id2)?.storage !== void 0);
    const storage = plugin === void 0 ? void 0 : classes2.get(plugin)?.storage;
    if (plugin === void 0 || storage?.load === void 0) return void 0;
    const refuse2 = (error) => {
      log.error(error);
      raise(coreNotification("board_open_failed", "error", error.message, { module: sourceModule({ plugin }, plugin.package) }));
    };
    let text;
    try {
      text = await opening2.step("storage.load", async () => storage.load?.({ core, plugin, signal: signal5 }));
    } catch (error) {
      refuse2(
        new Error(`The load() of the storage plugin "${idText(plugin)}" failed, so core opens the board that R sent: ${errorMessage(error)}`, {
          cause: error
        })
      );
      return void 0;
    }
    if (text === void 0) return void 0;
    if (typeof text !== "string") {
      refuse2(
        new Error(
          `The load() of the storage plugin "${idText(plugin)}" resolved with something other than the text of a JSON board, so core opens the board that R sent.`
        )
      );
      return void 0;
    }
    try {
      JSON.parse(text);
    } catch (error) {
      refuse2(
        new Error(`The storage plugin "${idText(plugin)}" named a board that holds no JSON, so core opens the board that R sent: ${errorMessage(error)}`)
      );
      return void 0;
    }
    return { text, plugin };
  }
  async function afterMigrations(text, store, run) {
    await migrations.prepare(text, store.blockRegistry());
    return run();
  }
  async function readBoard(text, store, notifications, opts) {
    const notifier = givenNotifier(opts, "read()");
    const read = await afterMigrations(text, store, () => store.read(text));
    if (read.dropped.length > 0) notifications.raiseAgain(droppedNotification(read.dropped, "read"), notifier);
    return read;
  }
  let queue = Promise.resolve();
  function reopen(given, of, opts) {
    let notifier;
    try {
      notifier = givenNotifier(opts, "open()");
    } catch (error) {
      return Promise.reject(asError(error));
    }
    const opening2 = steps("open");
    const run = queue.then(() => reopening(given, of, opening2, notifier));
    queue = run.catch(() => void 0);
    return run;
  }
  async function reopening(given, of, opening2, notifier) {
    const refused2 = "The store refused to open the board";
    const current2 = running2;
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
    const text = typeof given === "string" ? given : JSON.stringify(given.board);
    let before;
    try {
      try {
        await afterMigrations(text, current2.store, () => current2.store.check(text));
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
    running2 = void 0;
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
    core: () => running2?.core,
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
function noBoard(failed2) {
  return failed2 === 1 ? "Core opens no board without this module, since saving the board would lose what it holds for the module's plugin or board option." : "Core opens no board without these modules, since saving the board would lose what it holds for their plugins and board options.";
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
  const versions = (items) => items.map((item) => `${item.package} ${item.version}`);
  const forBlocks = packages.filter((item) => blocks.some((block) => block.package === item.package));
  const forOptions = packages.filter((item) => options.some((option) => option.package === item.package));
  const others = packages.filter((item) => !forBlocks.includes(item) && !forOptions.includes(item));
  const classes2 = blocks.filter((block) => !forBlocks.some((item) => item.package === block.package)).map((block) => idText(block.registry_id));
  const lacked = listing([...withNoun(versions(forBlocks), "package", "packages"), ...withNoun([...new Set(classes2)], "class", "classes")]);
  const userOptions = options.filter((option) => option.scope === "user");
  const lackedOptions = options.filter(
    (option) => !userOptions.includes(option) && forOptions.some((item) => item.package === option.package)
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

// srcts/page/card.tsx
import { useCallback as useCallback3, useSyncExternalStore as useSyncExternalStore2 } from "react";
import { flushSync as flushSync6 } from "react-dom";
import { createRoot as createRoot3 } from "react-dom/client";
import { useNotified, useStatus } from "@blockr/core/react";
import { jsx as jsx12, jsxs as jsxs10 } from "react/jsx-runtime";
var OWNER = "blockr.core";
function drawCard(el, core, signal5) {
  if (signal5.aborted) return;
  const ids2 = Object.keys(core.store.board().blocks);
  const [id2] = ids2;
  if (id2 === void 0 || ids2.length > 1) {
    showError(el, `A block that serve() serves alone comes as a board of one block, and this board holds ${String(ids2.length)}.`);
    return;
  }
  const demand = core.scheduler.demand(OWNER, [id2]);
  el.replaceChildren();
  const root = createRoot3(el);
  flushSync6(() => {
    root.render(/* @__PURE__ */ jsx12(AloneCard, { core, id: id2 }));
  });
  signal5.addEventListener(
    "abort",
    () => {
      demand.release();
      root.unmount();
      el.replaceChildren(loadingNote());
    },
    { once: true }
  );
}
function AloneCard({ core, id: id2 }) {
  const name3 = useBlockName(core, id2);
  const status = useStatus(core, id2);
  const notified = useNotified(core, null);
  const footer = useFooter(status, notified);
  const sized = useSized(status);
  const mountUi = useCallback3((el) => core.mountBlock(el, id2), [core, id2]);
  const mountOutput2 = useCallback3((el) => core.mountOutput(el, id2), [core, id2]);
  const inputs = !core.store.locked(id2);
  const current2 = status?.status === "ready" && !status.running;
  return /* @__PURE__ */ jsxs10(
    "article",
    {
      "aria-label": name3,
      className: "bc:mx-auto bc:my-4 bc:grid bc:max-w-5xl bc:min-w-0 bc:gap-3 bc:rounded-lg bc:border bc:border-border bc:bg-card bc:p-3 bc:font-sans bc:text-card-foreground",
      children: [
        /* @__PURE__ */ jsx12("header", { children: /* @__PURE__ */ jsx12("h1", { className: "bc:m-0 bc:font-sans bc:text-base bc:font-semibold", children: name3 }) }),
        inputs ? /* @__PURE__ */ jsx12(Mounted, { mount: mountUi, label: "Inputs", className: "bc:min-w-0" }) : null,
        /* @__PURE__ */ jsxs10(
          "div",
          {
            className: `bc:min-w-0 ${sized ? "bc:flex bc:h-104 bc:min-h-24 bc:resize-y bc:flex-col bc:gap-2 bc:overflow-hidden" : ""}`,
            children: [
              /* @__PURE__ */ jsx12(
                Mounted,
                {
                  mount: mountOutput2,
                  label: "Output",
                  data: { "data-current": String(current2) },
                  className: `bc:min-w-0 bc:transition-opacity ${current2 ? "" : "bc:opacity-50 bc:grayscale"} ${sized ? "bc:min-h-0 bc:flex-1 bc:overflow-auto" : "bc:h-0 bc:overflow-hidden"}`
                }
              ),
              sized ? /* @__PURE__ */ jsx12(Footer, { ...footer }) : null
            ]
          }
        ),
        /* @__PURE__ */ jsx12(Pills, { ...footer }),
        /* @__PURE__ */ jsx12(Banners, { ...footer })
      ]
    }
  );
}
function useBlockName(core, id2) {
  const subscribe = useCallback3(
    (notify) => core.store.subscribe(() => {
      notify();
    }),
    [core]
  );
  return useSyncExternalStore2(subscribe, () => own(core.store.board().blocks, id2)?.name ?? id2);
}

// srcts/page/page.ts
function startPage(options) {
  const { el } = options;
  if (el.firstElementChild === null) el.replaceChildren(loadingNote());
  return start({
    transport: options.transport ?? shinyTransport(),
    ...options.loader === void 0 ? {} : { loader: options.loader },
    ...options.measure === void 0 ? {} : { measure: options.measure },
    frontEnds: {
      ...pageFrontEnds(el),
      card(core, signal5) {
        drawCard(el, core, signal5);
      }
    },
    ...options.alone === true ? { alone: true } : {},
    // The build leaves this import an import, which the page's import map
    // resolves, so that a page loads the module only where it imports it.
    otel: () => import("@blockr/core/otel"),
    fail(error) {
      showError(el, error.message);
      log.error(error);
    }
  });
}
export {
  SessionEndedError,
  createClient,
  shinyTransport,
  startPage
};
