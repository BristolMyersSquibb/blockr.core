// Core's spans: the tracer that core records them with, the traceparent that a
// request carries, the spans of starting the page and of each opening of a
// board, and setting the page's tracing up as the page starts.
// The guide Logging and tracing lists the spans that core records, and where
// each goes in its trace
// (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/logging-and-tracing.html).

export { activeSpanContext, failSpan, keepContext, traceparent, tracer } from "./trace.ts";
export { steps } from "./steps.ts";
export type { Steps } from "./steps.ts";
export { setUpTracing, tracesUrl } from "./settings.ts";
