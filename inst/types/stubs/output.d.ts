import type { Condition } from "../protocol/index.ts";
import type { BlockId, Board } from "../types/board.ts";
import type { CoreApi, CoreFailure, Raised } from "../types/core-api.ts";
import type { OutputHost } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import type { OutputFixtures } from "../types/outputs.ts";
import type { LogLine } from "../types/log.ts";
import type { Answered } from "./option.ts";
/** What stubOutputHost() takes. */
export interface StubOutputHostOptions {
    /** The output that the host holds, the first of the fixtures unless given. */
    readonly output?: Json;
    /** The output's body, that of the first of the fixtures unless given. */
    readonly body?: Blob | null;
    /**
     * The parameters that the output was asked with, those of the first of the
     * fixtures unless given.
     */
    readonly params?: Json;
    /** The block's id, "block" unless given. */
    readonly block?: BlockId;
    /**
     * The output class's fixtures, from which setParams() takes the output asked
     * with those parameters.
     */
    readonly fixtures?: OutputFixtures;
    /**
     * The values of the board options, which option() gives, throwing for any
     * other id, by the package of each and then by its id: those given, or else
     * those of the first of the fixtures where the host holds it.
     */
    readonly options?: Board["options"];
    /**
     * What the output class's requests answer, and with the scope "renderer"
     * the renderer's own.
     */
    readonly requests?: readonly (Answered & {
        /**
         * Whether the request is of the output class, as unless given, or of the
         * renderer.
         */
        readonly scope?: "class" | "renderer";
    })[];
    /**
     * The CoreApi that the host carries as `core`, such as the `core` of
     * stubCore(). Where the test gives none, reading `core` throws.
     */
    readonly core?: CoreApi;
}
/**
 * The stub of an output's host that stubOutputHost() returns: an `OutputHost`
 * that keeps a record of what the renderer did, and through which a test
 * hands the renderer another output.
 */
export interface StubOutputHost extends OutputHost {
    /** Each event the renderer emitted. */
    readonly emitted: readonly {
        /** The event's name. */
        readonly name: string;
        /** What the renderer emitted with it. */
        readonly payload: Json;
    }[];
    /** The parameters of each setParams(). */
    readonly asked: readonly Json[];
    /** Each request that the renderer made, with its args and its scope. */
    readonly requested: readonly {
        /** The request's name. */
        readonly name: string;
        /** The args that the renderer passed. */
        readonly args: Readonly<Record<string, Json>>;
        /** Whether the request is of the output class or of the renderer. */
        readonly scope: "class" | "renderer";
    }[];
    /**
     * Each notification that the renderer raised and that holds, in the order
     * they came.
     */
    readonly notified: readonly Raised[];
    /**
     * Each line that the renderer logged through `log`, at every level, in the
     * order they came, naming no package.
     */
    readonly logged: readonly LogLine[];
    /**
     * Hands the renderer another output, as core does once R sends one, and
     * announces it.
     */
    setOutput(output: Json, body?: Blob | null, params?: Json): void;
    /** Says whether core is asking R for a newer output, and announces it. */
    setLoading(loading: boolean): void;
    /**
     * Says why the latest ask failed, or with null that none failed, and
     * announces it.
     */
    setError(error: Condition | CoreFailure | null): void;
}
/**
 * A stub of the host of an output's renderer, which holds an output, answers
 * the renderer's change of parameters from its output class's fixtures, those
 * that R's constructor writes, and keeps a record of what the renderer
 * emitted and asked for.
 */
export declare function stubOutputHost(options?: StubOutputHostOptions): StubOutputHost;
