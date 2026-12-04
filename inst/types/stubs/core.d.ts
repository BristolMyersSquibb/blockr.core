import type { Target } from "../actions/index.ts";
import type { Measure } from "../mount/index.ts";
import type { Condition, EvaluateReply, EvaluateRequest, HelloReply, OutputInfo, OutputRequest, Request } from "../protocol/index.ts";
import type { CoreApi, MenuOpts } from "../types/core-api.ts";
import type { Json } from "../types/json.ts";
import type { LogLine } from "../types/log.ts";
import type { BlockOutput } from "../types/outputs.ts";
import type { StubAdvanced } from "./advanced.ts";
import type { StubMenu } from "./menu.ts";
/**
 * R's reply to hello in the fixture hello: the board of a core app, with the
 * block registry of core's block classes.
 */
export declare const HELLO: HelloReply;
/**
 * What an element measures for an output's info: a panel of 640 by 400 CSS
 * pixels on a display of pixel ratio 1, in a light theme.
 */
export declare const INFO: OutputInfo;
/**
 * What R answers to a request, given the request and the file it sends, if
 * any: a value or a file, or undefined for no answer, which R replies to with
 * an error. A function that throws has R reply error with what it threw.
 */
export type Answer = (request: Request, body: Blob | undefined) => Json | Blob | undefined | Promise<Json | Blob | undefined>;
/** What stubCore() takes. */
export interface StubCoreOptions {
    /**
     * R's reply to hello, that of the fixture hello unless given.
     * A reply that the test writes says in the entry of each of the app's
     * plugins whether R runs it as the frontend, in `frontend`, or as the
     * storage plugin, in `storage`, as R's reply does. Core refuses a class
     * whose `frontend` or `storage` disagrees.
     */
    readonly hello?: HelloReply;
    /**
     * The values that R holds of blockr options, by name. R holds none unless
     * given, so that the code that reads them takes its fallbacks.
     */
    readonly blockrOptions?: Readonly<Record<string, Json>>;
    /**
     * What each module that core imports exports, by the URL that R serves it
     * at.
     * The stub gives the modules of core's own plugin classes and board options,
     * as the page imports them, unless the test gives its own. A module that the
     * test leaves out fails to load, so that stubCore() rejects with why core
     * opens no board.
     */
    readonly modules?: Readonly<Record<string, unknown>>;
    /**
     * What each module exports that R's reply names by a package and an id, by
     * the package and then by the id: the module of the class of one of the
     * app's plugins, the module of a board option, and a module that packages
     * offer each other's UIs, as
     * { "blockr.test": { notes_plugin: { api: 1, default: … }, compact: …, menu: … } }.
     * R serves a module that the test gives here and that R's reply names
     * neither for a plugin nor for a board option nor as one that packages offer
     * each other, which it then names so.
     */
    readonly offered?: Readonly<Record<string, Readonly<Record<string, unknown>>>>;
    /**
     * What R replies to an evaluation, beside its id, block and revision, ok
     * with no conditions unless given.
     */
    readonly evaluate?: (request: EvaluateRequest) => Partial<Omit<EvaluateReply, "id" | "block" | "revision">> | undefined;
    /**
     * The output that R makes, and the messages and warnings that R's reply
     * carries with it, as the output's coercion raised them.
     * R makes the first sample output of the renderer that the block's class
     * names unless given, and its reply carries no conditions unless given.
     */
    readonly output?: (request: OutputRequest) => {
        /** The output. */
        output: BlockOutput & Record<string, Json>;
        /** Its binary body, such as a plot's PNG. */
        body?: Blob;
        /** The messages and warnings that R's reply carries with it. */
        conditions?: readonly Condition[];
    } | undefined;
    /**
     * What R answers to a request of a block class, an output class, a
     * renderer, a board option or a plugin.
     */
    readonly answer?: Answer;
    /**
     * The messages and warnings that R's reply to such a request carries, as
     * the request's function raised them, and none unless given.
     * The reply carries them whether `answer` answers or throws.
     * In a reply of error, they come before what `answer` threw, as R records
     * each condition in the order it is raised.
     * A reply to a request that `answer` gives no answer to carries none,
     * since R then runs no function.
     */
    readonly conditions?: (request: Request) => readonly Condition[] | undefined;
    /**
     * The element in which core draws the board with its frontend. Without
     * one, core draws no frontend and lets the scheduler send once the board is
     * open.
     */
    readonly el?: HTMLElement;
    /** Measures an output's element, as INFO for every element unless given. */
    readonly measure?: Measure;
    /**
     * The kinds of request that the transport refuses to send, with an error, as
     * a closed transport does. It sends every kind unless given.
     */
    readonly refuse?: readonly Request["kind"][];
}
/**
 * What stubCore() resolves with: the CoreApi of the board that is open, what
 * core sent R, and the means to drive the menus and the advanced actions that
 * core runs.
 */
export interface StubCore {
    /**
     * The CoreApi of the board that is open, which core makes anew for each
     * board that opens.
     */
    readonly core: CoreApi;
    /** Each message that core sent R, in order, each session's hello included. */
    readonly sent: readonly Request[];
    /**
     * Resolves once R has replied to every request that core sent, and core has
     * sent nothing more for a few turns of the event loop, as the scheduler
     * sends what it plans with a timer. It needs real timers.
     * Where the test runs in React's act() environment, as blockr.ui's stubs set
     * it up, each turn runs inside act(), so that React draws what R's replies
     * change without warning of an update outside act().
     */
    readonly settled: () => Promise<void>;
    /**
     * Each line that core and the modules on the page logged while the stub ran,
     * at every level, in the order they came. Each goes on to the logger that
     * the page would write it with too, the console unless a test put another
     * in its place.
     */
    readonly logged: readonly LogLine[];
    /**
     * Opens the menu of the target, as core.boardActions.menu() does, at the top
     * left corner of the page's body, to which the keyboard's focus returns as
     * the menu closes, and returns the menu, which the test drives as a user
     * would, picking rows by their labels. It throws where on() gives the target
     * no board action, so that no menu opens.
     */
    menu(target: Target, opts?: Omit<MenuOpts, "el" | "anchor">): StubMenu;
    /**
     * The menu that is open, as trigger() or a frontend opened it, or undefined
     * where none is.
     */
    menu(): StubMenu | undefined;
    /**
     * The advanced action that core's dialog shows, as a menu, trigger() or a
     * frontend opened it, or undefined where the dialog shows none.
     */
    advanced(): StubAdvanced | undefined;
    /** Ends what core started, and what the stub logged with it. */
    readonly stop: () => void;
}
/**
 * A CoreApi for tests, whose store, command registry and scheduler are core's
 * own and whose replies from R come from the fixtures of the wire protocol,
 * those that both test suites round-trip, so that a frontend or a plugin runs
 * in a test runner on a board, needing neither R nor a browser
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#testing).
 *
 * Core starts as it does on the page: it imports the module of the class of
 * each of the app's plugins and of each board option that R's reply names,
 * those that the test gives and core's own, registers them, opens the board of
 * R's reply to hello, draws it with the app's frontend where the test gives an
 * element to draw in, and runs the app's plugins, which the reply names, their
 * start, update and migrate included. The frontend is the app's plugin whose
 * class has `frontend`, core's basic frontend for the reply of the fixture
 * hello. A board that the test opens later through the store's open() starts
 * core again, as on the page.
 * Where one of those modules fails to load, or core refuses what it defines,
 * core opens no board, as on the page, and stubCore() rejects with why, so
 * that a package's test fails at once where one of its modules breaks a rule.
 * R, played from the fixtures, replies to the client's hello with the
 * reply of the fixture hello unless given, and drops what it holds at a later
 * hello, as R does. It evaluates every block as ok, makes a block's output
 * from the sample outputs of its class's renderer, and answers a request with
 * what the test gives.
 * Core keeps the user's picks of the board options that keep their value with
 * the user, such as dark_mode, in a local storage of the stub's own, which
 * holds none as the stub starts. So each such board option starts at its
 * default, whatever another test picked.
 * Core runs each menu of board actions as on the page, and draws none: the
 * test opens the menu of a target, or takes the menu that is open, and picks
 * its rows by their labels, as `StubMenu` has it.
 * Core shows each advanced action in its dialog, as on the page, where
 * neither the caller nor the frontend shows it, and draws no modal: the test
 * takes the advanced action that the dialog shows, and reads the element in
 * which core renders it, as `StubAdvanced` has it.
 */
export declare function stubCore(options?: StubCoreOptions): Promise<StubCore>;
