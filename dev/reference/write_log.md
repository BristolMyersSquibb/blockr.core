# Logging

Internally used infrastructure for emitting log messages is exported,
hoping that other packages which depend on this, use it and thereby
logging is carried out consistently both in terms of presentation and
output device. All log messages are associated with an (ordered) level
("fatal", "error", "warn", "info", "debug" or "trace") which is compared
against the currently set value (available as `get_log_level()`) and
output is only generated if the message level is greater or equal to the
currently set value.

## Usage

``` r
write_log(
  ...,
  level = "info",
  envir = parent.frame(),
  asis = FALSE,
  use_glue = TRUE,
  pkg = pkg_name(envir),
  attributes = list()
)

log_fatal(..., envir = parent.frame())

log_error(..., envir = parent.frame())

log_warn(..., envir = parent.frame())

log_info(..., envir = parent.frame())

log_debug(..., envir = parent.frame())

log_trace(..., envir = parent.frame())

as_log_level(level)

fatal_log_level

error_log_level

warn_log_level

info_log_level

debug_log_level

trace_log_level

get_log_level()

reset_logging()
```

## Arguments

- ...:

  Concatenated as `paste0(..., "\n")`

- level:

  Logging level (possible values are "fatal", "error", "warn", "info",
  "debug" and "trace"

- envir:

  Environment where the logging call originated from

- asis:

  Flag to disable re-wrapping of text to terminal width

- use_glue:

  Flag to disable use of glue

- pkg:

  Package name

- attributes:

  Attributes of the line's record, as a named list, such as
  `blockr.block.id`, which only OpenTelemetry's logger writes

## Value

Logging function `write_log()` and wrappers `log_*()` all return `NULL`
invisibly and are called for their side effect of emitting a message, as
does `reset_logging()` for its side effect. Helpers `as_log_level()` and
`get_log_level()` return a scalar-valued ordered factor.

## Details

The blockr option `logger` names the logger, what writes each line out,
by a string that core's client reads as well:

- With `"console"`, R writes an error to standard error and any other
  line to standard output. The client writes each line to the browser's
  console.

- With `"otel"`, R writes each line as a record through
  [`otel::log()`](https://otel.r-lib.org/reference/log.html), with its
  level as the record's severity. The record's attributes are the
  package, as `blockr.package.name`, the session whose message R handles
  as it writes the line, if any, as `session.id`, Shiny's token of the
  session, and `attributes`. R drops an element of `attributes` that is
  named `blockr.package.name` or `session.id`, so that a record names no
  package but `pkg`, and no session but the one whose message R handles.
  The client sends its lines as records to the OpenTelemetry collector
  whose URL the blockr option `otel_client_endpoint` gives, at its path
  `v1/logs`, as an SDK sends to `OTEL_EXPORTER_OTLP_ENDPOINT`. Every
  user's browser must reach that URL.

- With `"condition"`, R signals an error or a warning as a warning and
  any other line as a message, which a test catches as such. The client
  writes to the browser's console, since the browser has no conditions.

For `"console"` and `"condition"`, R puts the level, the time and the
package in front of the message, as the blockr options `log_time` and
`log_mem` set. It wraps the message to the console's width unless `asis`
is `TRUE`. Where `logger` is not set, R writes through OpenTelemetry
where it has set up an exporter of logs, as the environment variable
`OTEL_LOGS_EXPORTER` does, and to the console otherwise. The client then
sends its records to the collector where `otel_client_endpoint` names
one, and writes to the console otherwise. Where `logger` is `"otel"` and
OpenTelemetry has set up no exporter, writing a line fails. Where it is
`"otel"` and `otel_client_endpoint` names no collector,
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
stops before the app's first session. Any other value of `logger` is an
error, a function among them. Only the level that `get_log_level()`
returns drops a line: OpenTelemetry's own level, as the environment
variable `OTEL_LOG_LEVEL` sets it, drops none of these records. The
client reads the blockr option `log_level` as well, and drops a line
below it in the browser. Every logger stops with an error at the level
"fatal".

Beside log records, both sides record spans through OpenTelemetry. Where
OpenTelemetry exports traces, as the environment variable
`OTEL_TRACES_EXPORTER` sets it up, R records a span of each evaluation,
request and output that the client asks for, with a span inside it for
each phase of an evaluation. Where `otel_client_endpoint` names a
collector, whatever `logger` says, the client records its spans and
sends them to the collector's path `v1/traces`: a span of each command,
of each evaluation, request and output that it sends, and of the page's
start and each opening of a board. Each request carries the context of
the client's span in `traceparent`, so that R's span of it is a child of
the client's, in one trace. The span of an evaluation links to the span
of the command that changed the block's recipe. Spans name the session
by `session.id` and hold ids and revisions, never a block's state or
data.

The client names its service in its log records and its spans, as their
`service.name`, by the blockr option `otel_client_service_name`, and as
`"blockr"` where that option is not set. R's records name the service
that the environment variable `OTEL_SERVICE_NAME` gives, as Shiny's do.

Core works out the logger, the level and the blockr options `log_time`
and `log_mem` each when it first needs them, and keeps them for the
process. As it starts an app,
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
drops what core keeps and works out the logger afresh. After a change to
one of these blockr options, as in a test, call `reset_logging()`, so
that core works them out again for the next line.
