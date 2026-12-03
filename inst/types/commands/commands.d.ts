import type { Lock } from "../protocol/index.ts";
import type { Delta, Origin, Store } from "../store/index.ts";
import type { Board, CommandId } from "../types/board.ts";
import type { Notification } from "../types/core-api.ts";
import type { Json, JsonSchema } from "../types/json.ts";
/**
 * What the command registry hands every command beside the board and its
 * args: what the app fixes for the page, and what the command refuses with.
 * A plugin class's commands read it to refuse what its plugins lock, and to
 * mint ids as core's commands do.
 */
export interface CommandContext {
    /**
     * The locks that R's reply to `hello` gives: whether the board lock and the
     * load lock are on.
     */
    readonly lock: Lock;
    /**
     * A new id, such as "calm_heron", that `taken` does not hold, in the shape
     * that the blockr option rand_id names.
     */
    readonly mintId: (taken: (id: string) => boolean) => string;
    /**
     * A blockr option as R sent it, or undefined where nothing sets it, as
     * CoreApi.blockrOption() reads it. It returns a promise, so a command reads
     * a blockr option in its prepare().
     */
    readonly blockrOption: (name: string) => Promise<Json | undefined>;
    /**
     * A refusal of the command, with each failure in a sentence, which the
     * command throws to refuse from its preflight(), prepare() or run(), as
     * where its args place a block that the board does not hold. The command
     * registry rejects with the refusal as it is, and logs no line of it, as
     * for its own refusals. It logs at error whatever else the command's own
     * code throws.
     */
    readonly refusal: (failures: readonly string[]) => CommandError;
}
/**
 * A command: an edit that a package registers, which reads the board and
 * returns deltas, and which menus, shortcuts, plugins and the assistant's
 * tools run alike, through the command registry.
 * The guide to the command registry follows how the registry runs a command
 * alone or in a batch
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html).
 */
export interface Command<A extends Json = Json, P = A> {
    /**
     * Its id within the package that registers it, unique there, such as
     * "remove_block". The command registry holds it under the package and the
     * id, as core.id("blockr.core", "remove_block") names it, so that two
     * packages may give commands of one id.
     */
    readonly id: string;
    /** What menus and a command palette show. */
    readonly label: string;
    /** What it does and when to use it, for the assistant's model. */
    readonly description?: string;
    /**
     * The JSON Schema of its args, for forms and the assistant's tools, against
     * which the command registry checks the args it is given.
     */
    readonly args?: JsonSchema;
    /** Such as "Mod+Backspace", which a frontend binds. */
    readonly shortcut?: string;
    /**
     * Its preflight: whether the command has what it needs on the board as it
     * is, with these args, such as the block that the args name. The command
     * registry runs it before the command's prepare() and again before its
     * run(), and refuses a command that fails it. A menu leaves out what would
     * run such a command, rather than greying it out. A pass promises nothing
     * beyond itself, since run() and the store can still refuse.
     */
    preflight?(board: Board, args: A, context: CommandContext): boolean;
    /**
     * False where undo never takes back its deltas, as for a command that
     * changes only what the user looks at, such as the dock's active view. The
     * command registry sets `undo: false` on each of its deltas, whether it runs
     * alone or in a batch. The store keeps no inverse of them, but still applies
     * and announces them as any others.
     */
    readonly undo?: false;
    /** What has to wait, such as a layout that elkjs returns as a promise. */
    prepare?(board: Board, args: A, context: CommandContext): Promise<P>;
    /**
     * Reads the board and returns the deltas of the edit, changing nothing
     * itself.
     */
    run(board: Board, args: P, context: CommandContext): Delta | readonly Delta[];
}
/**
 * The command registry, through which every edit runs, whoever makes it.
 * It applies the deltas of a command through the store as one step of the
 * origin that it is given, so that every edit passes the store's checks.
 * A batch runs as one step too, as the assistant's edit tool runs one.
 * The command registry plans each command of a batch on the board that the
 * deltas of the commands before it leave, which a dry run of the store gives.
 * Then it applies the deltas of every command, or none where one command
 * refuses.
 * It sets `undo: false` on each delta of a command that has `undo: false`,
 * whether the command runs alone or in a batch.
 * Beside the board and its args, it hands every command its context: what the
 * app fixes for the page.
 * Core creates a command registry for each store, and hands it to plugins, a
 * frontend among them, through `CoreApi`.
 * It ends with the store, as another board opens.
 * The guide to the command registry follows how the registry runs a command
 * alone or in a batch, and what stops it
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html).
 */
export interface Commands {
    /**
     * Adds a command of the package, which fails where the package has given a
     * command of its id already. Core registers its own under blockr.core, and
     * those that a plugin class lists under the class's package.
     */
    register<A extends Json, P = A>(pkg: string, command: Command<A, P>): () => void;
    /**
     * The registered commands by id, for menus, a command palette and the
     * assistant's tools, in the order registered.
     */
    registered(): ReadonlyMap<CommandId, Command<Json, unknown>>;
    /**
     * Whether the command passes its preflight on the current board with these
     * args, which fit the schema of its args.
     */
    preflight(id: CommandId, args?: Json): boolean;
    /**
     * Runs the command and applies its deltas as one step of the origin, "user"
     * unless given, or rejects with a CommandError that says what stopped it,
     * having changed nothing. It resolves with whether the step took an undo
     * step, as the store's apply() returns it: none where the command has
     * `undo: false` or changes nothing besides board options. A command that
     * does not prepare is applied before run() returns.
     * Through `CoreApi`, core tells the user why the command was refused, or
     * hands that notification to the notifier in `opts`, before run() rejects.
     * The command registry itself ignores the notifier.
     */
    run(id: CommandId, args?: Json, origin?: Origin, opts?: {
        notifier?(notifications: readonly Notification[]): void;
    }): Promise<boolean>;
    /**
     * Runs the commands of the batch in order, each planned on the board that the
     * deltas of the commands before it leave, and applies the deltas of every
     * command as one step of the origin, "user" unless given. Where a command
     * refuses, it applies none and rejects with a CommandError that gives the
     * command's index. It resolves with whether the step took an undo step, as
     * for a command alone: one where a command without `undo: false` changes
     * something besides board options. Its undo takes back only what those
     * commands changed. A batch whose commands do not prepare is applied before
     * run() returns. Its notifier is as for a command alone.
     */
    run(batch: readonly CommandCall[], origin?: Origin, opts?: {
        notifier?(notifications: readonly Notification[]): void;
    }): Promise<boolean>;
    /**
     * The deltas the command returns on the current board, not applied, with
     * the edit ids of the board they were built on, so that the store refuses
     * them once another edit has come first, and with `undo: false` where the
     * command has it.
     */
    plan(id: CommandId, args?: Json): Promise<Delta[]>;
    /**
     * The deltas of the commands of the batch in order, each built on the board
     * that the deltas of the commands before it leave, not applied. It rejects
     * where run() would reject for the batch. The deltas name the edit ids of the
     * board that the batch was planned on.
     */
    plan(batch: readonly CommandCall[]): Promise<Delta[]>;
}
/**
 * A command of any package, by its id, with its args: one entry of a batch, as
 * { id: core.id("blockr.core", "remove_block"), args: { id: "a" } }.
 */
export interface CommandCall {
    /** The command's id. */
    readonly id: CommandId;
    /** The command's args, which its schema checks. */
    readonly args?: Json;
}
/**
 * What the command registry rejects with, whatever stopped a command that it
 * runs or plans, alone or as one of a batch. It names the command by its id,
 * says in `by` what stopped it, and gives each failure in a sentence. Its
 * message says the same: a first line that names the command and what stopped
 * it, then a line for each failure.
 */
export declare class CommandError extends Error {
    /**
     * The id of the command that was stopped, such as
     * { package: "blockr.core", id: "remove_block" }. It is left out only where
     * the store refused a batch as a whole, after the dry run of each command's
     * deltas had passed, which the first line says. There, a plugin class's
     * afterStep failed, or returned what the store refuses, and the failures name
     * the class.
     */
    readonly command?: CommandId;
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
    readonly by: "registry" | "preflight" | "command" | "code" | "store";
    /** Each failure, in a sentence. */
    readonly failures: readonly string[];
    /**
     * The command's place in the batch that run() or plan() was given, counted
     * from 0, where it was stopped as one of a batch.
     */
    readonly index?: number;
    constructor(fields: Pick<CommandError, "command" | "by" | "failures" | "index"> & {
        readonly cause?: unknown;
    });
}
export declare function refusal(id: CommandId, failures: readonly string[], by?: "registry" | "preflight" | "command"): CommandError;
export interface CommandsOptions {
    readonly signal?: AbortSignal;
    readonly lock?: Lock;
    readonly randId?: Json | undefined;
    readonly blockrOption?: (name: string) => Promise<Json | undefined>;
}
export declare function createCommands(store: Store, options?: CommandsOptions): Commands;
export declare function isLogged(error: unknown): boolean;
