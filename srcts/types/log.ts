// The log through which the client's code writes log lines, as Logging has it
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#logging):
// a plugin logs through CoreApi's log(), which names the package given, and a
// module that core mounts logs through its host's `log`, which names the
// package of the module's block class, renderer or board option already. Each
// line goes to the logger that the page writes lines out with: the browser's
// console, or an OpenTelemetry collector, as the blockr option `logger` picks.

import type { Json } from "./json.ts";

/**
 * The levels of a log line, from the most severe. They are R's but for fatal,
 * which stops R and has nothing to stop in the client.
 */
export type LogLevel = "error" | "warn" | "info" | "debug" | "trace";

/**
 * A log whose lines name a package, as CoreApi's log() and the `log` of each
 * host give one.
 * Each method writes a line at its level, with the attributes given, which the
 * line's record holds beside its message, such as the id of a block, as
 * `blockr.block.id`.
 * Core names the package and the session in the record itself.
 * So it drops an attribute named `blockr.package.name` or `session.id`.
 * The guide Logging and tracing shows how the page writes the lines out, to
 * the console or to a collector, and what it does with the lines logged before
 * it has set its logger up
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/logging-and-tracing.html).
 */
export interface Log {
  /** An error, which an Error gives with its stack. */
  error(message: string | Error, attributes?: Readonly<Record<string, Json>>): void;
  /** A warning: something went wrong, but what was asked goes on. */
  warn(message: string, attributes?: Readonly<Record<string, Json>>): void;
  /** Something that happened that is worth knowing as the app runs. */
  info(message: string, attributes?: Readonly<Record<string, Json>>): void;
  /** A detail that helps find the cause of a problem. */
  debug(message: string, attributes?: Readonly<Record<string, Json>>): void;
  /** A step of what the code does, finer than debug. */
  trace(message: string, attributes?: Readonly<Record<string, Json>>): void;
}

/**
 * A log line as a logger writes it out, and as the stubs of the hosts hold
 * what a module logs.
 */
export interface LogLine {
  /** The line's level. */
  readonly level: LogLevel;
  /** The line's message. */
  readonly message: string;
  /**
   * The package that wrote it, or null for a module of a block class that is
   * defined outside a package.
   */
  readonly package: string | null;
  /** The Error that an error was logged with, whose stack goes with it. */
  readonly error?: Error;
  /**
   * What the line's record holds beside its message, such as the id of a
   * block, as `blockr.block.id`.
   */
  readonly attributes: Readonly<Record<string, Json>>;
  /**
   * When it was logged, in milliseconds since the epoch, since the page may
   * write it out later, once it knows its logger.
   */
  readonly time: number;
}
