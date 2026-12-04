# Logging and tracing

This guide covers how core’s client logs and traces. [The overview of
core’s
client](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/client.md)
maps the rest of the client and lists core’s other guides. Code on the
page writes log lines, and a logger writes them out: to the browser’s
console, or as log records to an OpenTelemetry collector. Core also
records spans, which time what the client does, and sends them to the
collector. R logs and traces on its own side, through
[`write_log()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
and spans of its own. This guide leaves R out. The article [Send log
records and spans to an OpenTelemetry
collector](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/opentelemetry.md)
shows how a deployment sends the records of both sides to one collector.
This guide shows how the client does its part.

The design page [Notifications, logging and
tracing](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14)
gives the behavior in its sections
[Logging](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#logging),
[Tracing](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#tracing)
and [Where the records
go](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#where-the-records-go).
The source is in
[`srcts/log`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/log),
[`srcts/trace`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/trace)
and
[`srcts/otel`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/otel),
and the tests sit beside it.

## Writing a log line

Code on the page writes each log line through a
[`Log`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#log).
A `Log` has a method for each level:
[`error()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#logerror),
[`warn()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#logwarn),
[`info()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#loginfo),
[`debug()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#logdebug)
and
[`trace()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#logtrace).
The levels are R’s, but for fatal, which stops R and has nothing to stop
in the client. Each method takes a message and attributes, such as the
id of a block as `blockr.block.id`. A log record that goes to a
collector holds the attributes beside the message. Core names the
package and the session in the record itself, so the record leaves out
an attribute named `blockr.package.name` or `session.id` ([Core’s
OpenTelemetry module](#cores-opentelemetry-module)). The method
[`error()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#logerror)
also takes an `Error` in place of a message, and the line keeps the
`Error` with its stack.

Each log names the package whose lines it writes:

- Core writes through its own log, `log` of
  [`log.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/log/log.ts),
  which names blockr.core.
- A plugin writes through the log that
  [`CoreApi.log()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapilog)
  gives for the package that it names, as `core.log("blockr.dock")`. The
  call throws for a package that is no string, or an empty one.
- A module that core mounts writes through the `log` of its host, which
  names the module’s package already ([Core API and the
  hosts](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#the-hosts)).
  That is the package of the block’s class in
  [`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#property-blockhostlog),
  of the board option in
  [`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#property-optionhostlog),
  and of the renderer in
  [`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#property-outputhostlog).
  The log of a block class that an app script defines outside a package
  names no package.

The function `writingLog()` of
[`line.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/log/line.ts)
makes each of these logs. It turns each call into a
[`LogLine`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#logline):
the level, the message, the package, the `Error` of an error, a copy of
the attributes, and the time when the code logged the line. A module in
plain JS may pass a message that is no string, which the line holds as
text. It may also pass attributes that are no object, which the line
drops.

Each log hands its lines to the page’s logging in
[`log.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/log/log.ts).
The page runs one copy of that file, in core’s runtime,
`blockr-core.js`. Some of core’s code goes into files of its own, such
as core’s React SDK and its binding. That code never imports `log.ts`.
It logs through the log of its host instead, so that its lines reach the
one copy too. A test in
[`log.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/log/log.test.ts)
checks that no other file in `inst/js` holds `log.ts`.

Core logs every failure that it catches at error, with the failure’s
stack. It does so whether or not it also tells the user through a
notification. Where the store or the command registry refuses an edit
made through `CoreApi` or a host, core logs why at debug alone, since
the call that made the edit hands the refusal to its caller ([Edits that
the store or the command registry
refuses](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#edits-that-the-store-or-the-command-registry-refuses)).

## The page’s logger

A logger writes log lines out: to the browser’s console, to an
OpenTelemetry collector, or, in a test, to the test’s own list. Core
holds one logger for the page, with the lowest level that the page
writes. It sets both up once, in step 4 of [the steps of the page’s
start](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-steps),
as the first board opens:

1.  Until then, the page’s logging holds every line logged, in the order
    the lines came.
2.  Core reads the blockr options `log_level`, `logger`,
    `otel_client_endpoint` and `otel_client_service_name` with the other
    blockr options that it reads as it starts, in one request ([The
    blockr options that core reads as it
    starts](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-blockr-options-that-core-reads-as-it-starts)).
3.  The function `logSettings()` of
    [`srcts/log/settings.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/log/settings.ts)
    works out from those values the lowest level and where the lines go.
4.  The function `setUpLogging()` sets the logger up: the console’s at
    once, or OpenTelemetry’s once core’s OpenTelemetry module has
    loaded.
5.  The logger writes the lines that the page’s logging held and that
    reach the level, each with the time when the code logged it.

So what fails as the page starts reaches the logger too. A board that
opens later keeps the page’s logger, and core asks R for none of those
blockr options again.

``` mermaid
sequenceDiagram
    participant W as Code on the page
    participant L as The page's logging
    participant C as Core
    participant R
    participant O as OpenTelemetry module
    participant Col as Collector
    W->>L: A line, through a log
    L->>L: Holds the line
    C->>R: blockr_options
    R->>C: The blockr options' values
    C->>L: setUpLogging()
    L->>O: Imports the module, and calls otelLogger()
    O->>L: The logger
    L->>O: The held lines that reach the level
    W->>L: A later line
    L->>O: The line, where it reaches the level
    O->>Col: Log records, in batches, to v1/logs
```

### What the blockr options pick

R reads the blockr options `log_level` and `logger` too, and takes the
same values
([`write_log()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)).
The blockr option `log_level` names the lowest level that the page
writes, and is info where nothing sets it. A line reaches that level
where its level is at least as severe. The client takes a level by its
name or by the start of its name, as R’s
[`as_log_level()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
does, so `"w"` names warn.

The blockr option `logger` names the logger, and the blockr option
`otel_client_endpoint` gives the URL of a collector:

| The blockr option `logger` | Where `otel_client_endpoint` names a collector | Where it names none |
|----|----|----|
| Not set | Log records to the collector | The console |
| The string `"console"` or `"condition"` | The console | The console |
| The string `"otel"` | Log records to the collector | None, since the page does not start |

With `"condition"`, R signals each line as a condition. The browser has
no conditions, so the client writes to the console. Core sends the
records to the path `v1/logs` below the collector’s URL. Core reads a
relative URL against the page’s URL. Every user’s browser must reach the
collector. The blockr option `otel_client_service_name` names the page’s
service in the records and the spans, and is `blockr` where nothing sets
it.

A value that none of these blockr options takes stops the page, as a bad
value of the scheduler’s blockr options does ([What the page shows where
core cannot
start](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#what-the-page-shows-where-core-cannot-start)):

- A `log_level` that names no level.
- A `logger` that names none of the three loggers, or `"otel"` where
  `otel_client_endpoint` names no collector.
- An `otel_client_endpoint` that is no URL over HTTP or HTTPS.
- An `otel_client_service_name` that is no string, or an empty one.

### The console’s logger

The console’s logger, `consoleLogger` of
[`log.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/log/log.ts),
writes each line with the console’s function of its level. That is
`console.error()`, `console.warn()`, `console.info()` or
`console.debug()`, which writes a line at trace too. It puts the name of
the line’s package in front of the message, as `[blockr.dock]`. It hands
the console the `Error` of an error, whose stack the console shows. It
leaves the attributes out, as R’s console logger does. It hands the
console the text through `"%s"`, so that the console reads no directive,
such as `%o`, in a message.

### OpenTelemetry’s logger

Where the lines go to a collector, `setUpLogging()` takes these steps:

1.  It tells the page’s logging that a logger is coming, so that the
    lines wait for it.
2.  It imports core’s OpenTelemetry module, through the function that
    [`start()`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
    was given. On the page, `startPage()` of
    [`srcts/page/page.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/page/page.ts)
    gives one that imports `@blockr/core/otel`.
3.  It calls the module’s `otelLogger()` with the URL, the name of the
    page’s service and a function that gives the id of the session.
4.  It makes what `otelLogger()` returns the page’s logger, which then
    writes the lines that the page’s logging held.

Where the module fails to load, core writes to the console instead, and
logs why there, at error. Core does the same where
[`start()`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
was given no import of the module, as in a test.

### Where core fails before it has a logger

Core may fail before it has set the logger up, as where R cannot give a
blockr option that core reads as it starts. Core then has the console
write each line that reaches info, those that it holds and every later
one, with `fallBack()` of
[`log.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/log/log.ts).
It does not do so while core’s OpenTelemetry module loads. The lines
then wait for the module’s logger, though the page has failed.

## Tracing

### How core records spans

Core records spans through OpenTelemetry’s API, `@opentelemetry/api`.
The page’s import map resolves the API to one file of core’s,
`opentelemetry-api.js`
([`srcts/import-map`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/import-map/index.ts)).
So core and the modules of packages record spans through one copy of the
API. A package’s module may record spans of its own through it. Those
spans go into the same traces as core’s.

Until core’s OpenTelemetry module has set the page’s tracing up, the API
records nothing. A span that starts before then records nothing either,
and its request carries no `traceparent`.

Core sets the page’s tracing up together with the logger, with
`setUpTracing()` of
[`srcts/trace/settings.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/trace/settings.ts).
It does so wherever the blockr option `otel_client_endpoint` names a
collector, whatever the blockr option `logger` says. It imports core’s
OpenTelemetry module, and calls the module’s `otelTracing()` with the
URL of the collector’s path `v1/traces`, the name of the page’s service
and the function that gives the id of the session. From then on, every
span that starts records, and goes to the collector once it ends. Where
the module fails to load, core logs why, and the page records no spans.
Where `otel_client_endpoint` names no collector, the page loads none of
the module and records no spans.

### The spans that core records

Each span that core records holds ids and revisions, never a block’s
state or data. Core records these spans:

- **A command or a batch.** The command registry, in
  [`srcts/commands/commands.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/commands/commands.ts),
  records a span of each command and of each batch that it runs, as
  [Spans](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html#spans)
  of the guide to the command registry follows.
- **An evaluation, an output or a request.** The protocol’s client, in
  [`srcts/protocol/client.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/protocol/client.ts),
  records a span of each `evaluate`, `output` and `request` message that
  it sends, as
  [Spans](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html#spans)
  of the guide to evaluating a block follows.
- **The page’s start and each opening.** Core records the span `start`
  of the page’s start and the span `open` of each board that opens
  later, with a span inside each for each step, as
  [Spans](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#spans)
  of the guide to starting the page lists them.

### Where a span goes in a trace

A command’s span and a request’s span go under the span that is active
as `run()` or `request()` is called. So a plugin that runs a command or
sends a request inside a span of its own holds them in its trace, as the
assistant’s tools do. The span of an evaluation is the exception: it
starts a trace of its own, with a link to the span of the edit that
caused it, as [From an edit to its
evaluations](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html#from-an-edit-to-its-evaluations)
follows.

The page’s tracing keeps a span active through synchronous calls alone,
with OpenTelemetry’s `StackContextManager`. After an `await`, the span
that was active before is no longer active. So code that goes on after
an `await` keeps the context that was active before it, with
`keepContext()` of
[`trace.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/trace/trace.ts),
and goes on in that context. These do so:

- The request of `CoreApi`, in
  [`srcts/core/requests.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/requests.ts),
  which may first wait until the blocks that it reads are evaluated.
- The request of a host, in
  [`srcts/mount/requests.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/requests.ts),
  which may first wait until the block’s inputs are evaluated.
- The request of a renderer, in
  [`srcts/mount/output.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/output.ts),
  which goes only once the block’s output is there.
- The scheduler’s `request()`, in
  [`srcts/scheduler/scheduler.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/scheduler.ts),
  which may send a request again in a new session.
- The command registry, which has the store apply a command’s deltas in
  the command’s span, after the command has prepared them.

### The `traceparent` of a request

While a request’s span records, the protocol’s client sends the span’s
context with the request, in its `traceparent`
([Messages](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md#messages)).
The function `traceparent()` of
[`trace.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/trace/trace.ts)
writes the context as W3C’s [Trace
Context](https://www.w3.org/TR/trace-context/) writes its header of that
name, as `00-<trace id>-<span id>-01`. R then records its own span of
the request as a child of the client’s span. So one trace runs from the
client’s span, through R’s spans, to the reply. The client sends no
`traceparent` while the page records no spans. R ignores it while R
records no spans.

## Core’s OpenTelemetry module

Core’s OpenTelemetry module,
[`srcts/otel/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/otel/index.ts),
sends the page’s log records and spans to the collector. The build
bundles it on its own, into `blockr-core-otel.js`, which the page’s
import map names `@blockr/core/otel`. The build bundles the parts of
OpenTelemetry’s SDK that
[`sdk.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/otel/sdk.ts)
names into a file of their own, `opentelemetry-<hash>.js`, minified.
Core imports the module only where the page sends its log records or its
spans to a collector. So a page that sends none loads none of it.

The module exports two functions, `otelLogger()` and `otelTracing()`,
which core calls as it sets the page’s logger and its tracing up. Each
gets the URL of its path on the collector, the name of the page’s
service, and a function that gives the id of the session that runs.

The function `otelLogger()` returns a logger that sends each line as a
log record, over OTLP’s HTTP protocol in its JSON encoding, in batches.
A record holds:

- The line’s level as its severity, and its message as its body.
- The time when the code logged the line, rather than when the logger
  got it, since core may hand a held line over later.
- The line’s attributes, with the package as `blockr.package.name` and
  the session as `session.id`, as R’s records name them. The module
  drops the line’s own attributes of those two names, so that a record
  names only the package and the session that the module knows. So a
  line of no package names no package, and a line that the module writes
  while no session runs names no session.
- For an `Error`, the attributes `exception.type`, `exception.message`
  and `exception.stacktrace`, as OpenTelemetry’s conventions for
  exceptions name them. The stack trace also holds the stacks of the
  errors that caused the `Error`, each after `Caused by:`, for up to
  eight errors in all. Core wraps most errors that it catches, and the
  stack of such a wrapper points at core’s own catch. The stacks of the
  causes show where the failure began.

The function `otelTracing()` sets the page’s tracing up. It registers a
tracer provider and the `StackContextManager` as the globals of
OpenTelemetry’s API, so that every span that starts from then on
records. It sends each span once the span ends, in batches, over the
same protocol. Each span names the session in which it started by
`session.id`. The module sets that attribute as the span starts, and
again as it ends, so that the session wins over a `session.id` that the
span is given, as it starts or later. A span that starts while no
session runs keeps a `session.id` that it is given, though, since the
SDK has no way to remove an attribute.

The records and the spans name the page’s service by `service.name`,
beside what the SDK names of itself. The SDK’s batch processors also
send what they hold as the page is hidden, as when the user switches to
another tab or closes the page. The id of the session is Shiny’s token
of the session, which the Shiny transport of
[`srcts/transport/shiny.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/transport/shiny.ts)
gives core. R’s records and Shiny’s own name the session by the same
token, so a collector joins the records of one session from both sides.

## The modules

### The log

- **Entry point:**
  [`srcts/log/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/log),
  which core’s code imports. A module of a package never imports it, and
  logs through the log that `CoreApi` or its host gives it.
- **Data:** the page’s logging, in variables of
  [`log.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/log/log.ts):
  its logger and the lowest level that it writes, the lines that it
  holds until core sets those, whether core awaits a logger, and the
  loggers of tests.
- **Calls:** core’s OpenTelemetry module, only through the function that
  core’s start hands `setUpLogging()`, so that the log never imports the
  module. Its types come from
  [`srcts/types/log.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/types/log.ts).
  Core’s start, in
  [`srcts/core/start.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts),
  calls it to set the logger up, and `CoreApi` and the hosts make their
  logs with its `createLog()`.
- **Tests:** the tests in
  [`log.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/log/log.test.ts)
  sit under `a log`, `the page's logger`, `the console's logger`,
  `a test's logger` and `the page's logging`. Those in
  [`settings.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/log/settings.test.ts)
  sit under `the settings of the page's logger`,
  `the name of the page's service` and `setting the page's logger up`.
  The tests under `starting the page` in
  [`start.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.test.ts)
  show core setting the logger up as the page starts, and refusing to
  start on a bad value of one of its blockr options.
- **Reference:**
  [Log](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.md),
  with `Log`, `LogLine` and `LogLevel`, and
  [`CoreApi.log()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapilog).
  The pages of the hosts give the `log` of each host.

### The tracing

- **Entry point:**
  [`srcts/trace/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/trace),
  which core’s code imports.
- **Data:** none of its own for the page. OpenTelemetry’s API holds the
  tracer provider and the context manager as its globals. The steps of
  an opening, which `steps()` of
  [`steps.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/trace/steps.ts)
  makes, hold when each step started and ended until core records them.
- **Calls:** OpenTelemetry’s API, and `collectorUrl()` and core’s own
  log from
  [`srcts/log`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/log).
  It reaches core’s OpenTelemetry module only through the function that
  core’s start hands `setUpTracing()`. The protocol’s client, the
  command registry, the scheduler, the requests of `CoreApi`, of hosts
  and of renderers, and core’s start call it.
- **Tests:** the tests in
  [`trace.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/trace/trace.test.ts)
  sit under `where the page sends its spans`,
  `setting the page's tracing up`, `a span's traceparent`,
  `a kept context` and `the spans of an opening`. The spans that core
  records are tested where core records them. Their tests sit under
  `spans` in
  [`commands.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/commands/commands.test.ts),
  [`client.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/protocol/client.test.ts)
  and
  [`scheduler.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/scheduler.test.ts),
  and under `a plugin's request's span` in
  [`requests.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/requests.test.ts).
  Those of the page’s start sit under
  `the spans of the page's start and of each opening` in
  [`start.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.test.ts).
- **Reference:** none. No entry point of the reference exports core’s
  tracing. A module of a package records spans through
  `@opentelemetry/api`, which the page’s import map resolves.

### Core’s OpenTelemetry module

- **Entry point:**
  [`srcts/otel/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/otel/index.ts),
  which the build writes into `blockr-core-otel.js`, and which
  `startPage()` hands core as an import.
- **Data:** the logger provider and the tracer provider that it makes,
  each with its batch processor and its exporter, and the session in
  which each span started, which it names again as the span ends.
- **Calls:** OpenTelemetry’s API, and the parts of OpenTelemetry’s SDK
  that
  [`sdk.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/otel/sdk.ts)
  names: the exporters over OTLP’s HTTP protocol, the batch processors,
  the providers and the `StackContextManager`.
- **Tests:** the tests in
  [`index.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/otel/index.test.ts)
  sit under `the OpenTelemetry logger` and `the OpenTelemetry tracing`.
  They hand the module exporters that hold the records and the spans, in
  place of sending them.
- **Reference:** none. Only core’s runtime imports the module.
