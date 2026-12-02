import type { BlockStatus } from "../scheduler/index.ts";
import type { BlockId, Board } from "../types/board.ts";
import type { CoreApi, Raised } from "../types/core-api.ts";
import type { BlockHost, State } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import type { LogLine } from "../types/log.ts";
import type { StubContext } from "./util.ts";
/**
 * A block class's fixture file, which the class's R tests write with
 * expect_block_fixture().
 */
export interface BlockFixture {
    /**
     * The states that a block of the class may hold, each as the block holds it.
     */
    readonly states: readonly State[];
    /** What the class's requests answered in R. */
    readonly requests: readonly {
        /** The request's name. */
        readonly name: string;
        /** The args that it was called with. */
        readonly args: Readonly<Record<string, Json>>;
        /**
         * The values of the board options that it was called with, by the package
         * of each and then by its id.
         */
        readonly options: Board["options"];
        /**
         * The file it was sent, where it was sent one, as Shiny's fileInput()
         * gives a file.
         */
        readonly file?: Json;
        /** What R answered. */
        readonly answer: Json;
    }[];
}
/** What stubBlockHost() takes beside the fixture. */
export interface StubBlockHostOptions<S extends State = State> {
    /** The block's state, the first that the fixture lists unless given. */
    readonly state?: S;
    /** The block's id, "block" unless given. */
    readonly block?: BlockId;
    /** The block's class, `{ package: null, id: "stub" }` unless given. */
    readonly class?: {
        /**
         * The package of the class, or null for a class that an app script defines.
         */
        readonly package: string | null;
        /** The class's id within its package. */
        readonly id: string;
    };
    /**
     * What the context holds, a ready block with no linked inputs and no board
     * options unless given.
     */
    readonly context?: StubContext;
    /**
     * What evaluate() resolves with, the status that the context holds unless
     * given.
     */
    readonly evaluate?: (params: Record<string, Json>) => BlockStatus | Promise<BlockStatus>;
    /**
     * The modules that other packages offer, by package and then by id, as
     * `{ "blockr.core": { controls: … } }`.
     */
    readonly modules?: Readonly<Record<string, Readonly<Record<string, unknown>>>>;
    /**
     * The CoreApi that the host carries as `core`, such as the `core` of
     * stubCore(). Where the test gives none, reading `core` throws.
     */
    readonly core?: CoreApi;
}
/**
 * The stub of a block's host that stubBlockHost() returns: a `BlockHost` that
 * keeps a record of what the module did, and through which a test changes the
 * block from outside the module.
 */
export interface StubBlockHost<S extends State = State> extends BlockHost<S> {
    /**
     * Each state that the module submitted, as the block would hold it once
     * the submit applied, whether the fixture lists it or not.
     */
    readonly submitted: readonly S[];
    /** Each request that the module made, with the args it passed. */
    readonly requested: readonly {
        /** The request's name. */
        readonly name: string;
        /** The args that the module passed. */
        readonly args: Readonly<Record<string, Json>>;
        /** The file that the module sent, where it sent one. */
        readonly file?: File;
    }[];
    /** The parameters of each one-time evaluation that the module asked for. */
    readonly evaluated: readonly Record<string, Json>[];
    /**
     * Each notification that the module raised and that holds, in the order
     * they came.
     */
    readonly notified: readonly Raised[];
    /**
     * Each line that the module logged through `log`, at every level, in the
     * order they came, naming the package of the block's class.
     */
    readonly logged: readonly LogLine[];
    /**
     * Sets the block's state from outside the module, as undo, the assistant or
     * a plugin does, and announces it.
     */
    setState(state: S): void;
    /**
     * Changes what the context holds, as a new status or a new revision of an
     * input does, and announces it.
     */
    setContext(context: StubContext): void;
}
/**
 * A stub of the host of a block's UI module, which answers the module's
 * requests from its class's fixture file, the one that the class's R tests
 * write with expect_block_fixture(), and keeps a record of what the module
 * submitted.
 * It refuses a submit that would leave the block in a state the file does not
 * list, so that the module tests check that the module submits only states
 * that R has checked to run, the pattern of consumer-driven contract tests
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.5#testing).
 * A file that the module sends, such as an upload, answers a request that R
 * recorded with that file.
 */
export declare function stubBlockHost<S extends State = State>(fixture: BlockFixture, options?: StubBlockHostOptions<S>): StubBlockHost<S>;
