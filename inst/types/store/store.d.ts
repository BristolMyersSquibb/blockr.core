import type { HelloReply } from "../protocol/index.ts";
import type { BlockId, Board, JsonBoard, PluginClassId, RegistryId } from "../types/board.ts";
import type { Notification } from "../types/core-api.ts";
import type { RegistryEntry } from "../types/registry.ts";
import type { Delta, Origin } from "./delta.ts";
import type { Dropped } from "./open.ts";
import type { Migration, Options, Plugins } from "./registrations.ts";
/**
 * What subscribe() announces: a delta that the store committed, with its
 * origin, or a board that the store opened, with what it dropped.
 */
export type Change = {
    /** The delta, as expanded. */
    readonly delta: Delta;
    /** Who made the step that the delta is of. */
    readonly origin: Origin;
} | {
    /** The board that the store opened. */
    readonly opened: Board;
    /** What the store dropped as it opened the board. */
    readonly dropped: readonly Dropped[];
};
/**
 * The store, which holds a board, and through which every change to it passes,
 * as a delta, whoever makes it.
 * There is one per board, which core creates and hands to plugins, a frontend
 * among them, and to modules through `CoreApi` and their hosts.
 * Its getters return the same object until the change that replaces it is
 * announced, as React's `useSyncExternalStore` needs.
 * The guide to the store, deltas and steps explains how the store applies,
 * checks and undoes a step, and how it opens and saves a board
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html).
 */
export interface Store {
    /**
     * The current board, whose changes subscribe() announces. The store holds
     * none until it opens one, and throws until then.
     */
    board(): Board;
    /** Whether the store holds a board. It holds one once it has opened one. */
    hasBoard(): boolean;
    /**
     * Whether a lock fixes the block's state: the board lock is on and the
     * block's `locked` is not false, so that a block whose `locked` is null
     * follows the board lock. A frontend reads it, rather than the block's
     * `locked`, to know which blocks a reader may still change.
     */
    locked(block: BlockId): boolean;
    /**
     * Calls `fn` after every commit, once for each delta as expanded, and after
     * every opening of a board, with the board as it then is.
     */
    subscribe(fn: (change: Change, board: Board) => void): () => void;
    /**
     * Expands, checks, commits and announces the deltas as one step of the
     * origin, "user" unless given, or throws a StoreError naming what rejected
     * them, having changed nothing. What changes nothing makes no step: a delta
     * that changes nothing is no delta, and a step keeps of the others only what
     * they change.
     * The step goes onto the end of the undo list with its origin, and empties
     * the redo list, whoever took the steps there. Once the undo list holds
     * more steps than it keeps, the store drops the oldest (undo()).
     * The store keeps no inverse of board option values, nor of a delta with
     * `undo: false`, which the command registry sets on each delta of a command
     * with `undo: false`. It applies and announces such a delta as any other.
     * A step of which it keeps no inverse is no undo step: it leaves the undo
     * and redo lists as they are.
     * It returns whether the step took an undo step: false for no deltas, or
     * where they change nothing. A subscriber cannot tell that from the deltas
     * it hears, since an inverse holds only what a delta changed.
     * Given `{ undo: false }`, the store sets `undo: false` on every delta of
     * the step, and announces each delta with it.
     * Once the last delta is in, the store calls the afterStep of each plugin's
     * class that has one. It applies what they return as one more delta of the
     * step, which it announces last, with the step's origin. That delta takes
     * `undo: false` where the step's own deltas take no undo step. So what
     * afterStep returns never makes an undo step of a step that takes none.
     * Under the board lock, it refuses every delta but one that changes the
     * state of a block that the board lock leaves open, a board option's value
     * or what sits inside a plugin's state, which the plugin locks itself.
     * Through `CoreApi`, core tells the user why the store refused the deltas,
     * or hands that notification to the notifier in `opts`, before apply()
     * throws. The store itself ignores the notifier, as it
     * does for undo(), redo() and open().
     */
    apply(delta: Delta | readonly Delta[], origin?: Origin, opts?: {
        readonly undo?: false;
        notifier?(notifications: readonly Notification[]): void;
    }): boolean;
    /**
     * The board that the deltas leave as apply() applies them: it expands and
     * checks them as apply() does, or throws the StoreError that apply() would
     * throw for them, but commits nothing, announces nothing and keeps no undo
     * step. So it may run while the store applies or announces a change.
     * It calls no plugin class's afterStep, which apply() calls once the last
     * delta is in. The command registry plans each command of a batch on the
     * board that a dry run of the deltas of the commands before it gives.
     * That is the board between the deltas of the step, where
     * no afterStep has run yet.
     */
    dryRun(delta: Delta | readonly Delta[]): Board;
    /**
     * Opens a JSON board given as its text, or where no text is given, the
     * opening board that R sent with the reply to `hello` that the store was
     * created with. It opens either with that reply's block registry, and
     * resolves with what it dropped.
     * Under the load lock, it opens no JSON board's text, so that the app shows
     * its opening board alone, and it still opens the opening board.
     * A store opens one board, and refuses another once it holds one. Through
     * `CoreApi`, open() starts core again in place with the board given, or with
     * the opening board of R's reply to the hello with which core starts again,
     * in a new store, once the store on the page has checked the board
     * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#opening-a-board).
     * Where that check refuses the board, core tells the user why, or hands
     * that notification to the notifier in `opts`, before open() rejects.
     */
    open(text?: string, opts?: {
        notifier?(notifications: readonly Notification[]): void;
    }): Promise<Dropped[]>;
    /**
     * Opens a JSON board given as its text, or where no text is given, the
     * opening board, as open() would, with what is registered and the store's
     * reply to `hello`, without holding it: it resolves with what opening the
     * board would drop, or rejects with the StoreError that would refuse it,
     * having changed nothing. It runs nothing that has to run before an opening,
     * so that core checks a board this way before it stops the core on the page
     * for it.
     */
    check(text?: string): Promise<Dropped[]>;
    /**
     * The board that opening a JSON board given as its text would give, and
     * what opening it would drop, as the DAG's Paste reads a copied board.
     * It opens the text as check() does, and holds nothing.
     * The board it resolves with is migrated by the versions that the text
     * records, and lacks what opening would drop.
     * It rejects with the StoreError that would refuse the board, having
     * changed nothing.
     * Unlike check(), it reads a text under the load lock as well.
     * The load lock fixes only which board the app shows, and reading a board
     * replaces none.
     * So the DAG pastes in an app with the load lock alone, whose board a user
     * may still edit.
     * Through `CoreApi`, core tells the user what the board lacks, as it does as
     * a board opens, or hands that notification to the notifier in `opts`,
     * before read() resolves. So no caller words a
     * notification of its own. The store itself ignores the notifier, as it
     * does for open().
     */
    read(text: string, opts?: {
        notifier?(notifications: readonly Notification[]): void;
    }): Promise<{
        /**
         * The board, migrated by the versions that the text records, without what
         * opening drops.
         */
        board: Board;
        /** What opening the board would drop. */
        dropped: Dropped[];
    }>;
    /**
     * The board as a JSON board, as a file holds it.
     * It records the version of each package that the board's content comes
     * from, as the reply to `hello` gives it: the package of the class of each
     * plugin whose state it holds, which the class's id names, the package of
     * each block's class, which its registry id names, and the package of each
     * board option whose value it holds, which the board option's id names.
     * It records the version of each shape beside what the board holds in that
     * shape as well: of each plugin's state, as the app's plugin of the class
     * carries it in the reply to `hello`, of each block's state, as the class's
     * entry in the block registry gives it, and of each board option's value, as
     * the reply gives it in `options`, each 1 where none is given.
     * It leaves out the value of each board option that keeps its value with
     * the user, which the board holds while the page runs but no file saves, as
     * Board options that stay with the user has it
     * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.13#board-options-that-stay-with-the-user).
     */
    jsonBoard(): JsonBoard;
    /**
     * The text of the board's file: its JSON board, written with
     * JSON.stringify(), indented by two spaces and ending in a newline, as R
     * writes the fixtures of boards.
     * The store opens the text to the same board.
     * It saves nothing itself: core's storage plugin downloads the text, and
     * the storage plugin of blockr.storage saves it where it decides.
     * It asks R for nothing, so a board saves while R is busy or gone.
     */
    save(): string;
    /**
     * Takes back a step.
     * The store keeps one undo list and one redo list for the steps of every
     * origin, in the order the board took them, so that the user's Undo takes
     * back the assistant's edits as it takes back the user's own
     * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.2#undo).
     * The undo list keeps the board's last 1,000 undo steps: once it holds that
     * many, the store drops the oldest step whenever the board takes a new one.
     * With no origin, undo() takes back the undo list's last step,
     * whoever took it.
     * Given an origin, it takes back that origin's last step instead, past the
     * steps of others after it, as the assistant's tool `undo_edit` does.
     * Either way, the step goes onto the end of the redo list.
     * An undo is a change of the origin that asks for it, "user" where none is
     * given, so that the assistant hears the user's undo of its edit as the
     * user's.
     * It is a new edit on the board as it is: it applies over what another
     * origin has changed since, the last writer winning, and does nothing where
     * what the step changed is gone.
     * It is a step of its own, which ends as a step of apply() does: the store
     * calls the afterStep of each plugin's class, and applies what they return
     * as one more delta of the undo. The redo list keeps the inverse of that
     * delta with the rest.
     * It throws a StoreError, having changed nothing, where the board it would
     * make fails a check, such as a fixed input that takes two links. Through
     * `CoreApi`, core tells the user why, or hands that notification to the
     * notifier in `opts`, as for apply().
     * It changes no board option's value, since a board option never changes
     * what the board computes.
     */
    undo(origin?: Origin, opts?: {
        notifier?(notifications: readonly Notification[]): void;
    }): void;
    /**
     * Applies again the redo list's last step, the one that the last undo took
     * back, and puts it back onto the end of the undo list.
     * A step keeps its origin through undo and redo, so that once redo() has
     * applied the assistant's step again, undo("assistant") still takes it back.
     * It gets its number back as well, which lastUndoStep() gives, if the undo
     * list is as it was when undo() took the step back.
     * A redo is a change of the origin that asks for it, a new edit on the board
     * as it is and a step of its own, and it throws as undo() does.
     */
    redo(opts?: {
        notifier?(notifications: readonly Notification[]): void;
    }): void;
    /** Whether the undo list holds a step, of the origin given if any. */
    canUndo(origin?: Origin): boolean;
    /** Whether the redo list holds a step. */
    canRedo(): boolean;
    /**
     * The number of the undo list's last step, the one that undo() takes back
     * first.
     * Equal numbers mean that the undo list holds the same steps, in the same
     * order, apart from the oldest steps that the store dropped (below).
     * So a plugin that keeps drafts of unsaved work can record the number when
     * the board opens and when a save lands, and find unsaved work if the number
     * differs later.
     *
     * A step's number is the one that the store's count gave it when the board
     * took the step, and the edit id that the step gave each block and plugin
     * that it added or changed.
     * When undo() takes back the last step, the number goes back to what it was
     * before that step, and when redo() applies the step again, the step gets
     * its number back, although the undo and the redo each take a number of
     * their own.
     * A step that does not take an undo step, such as one that switches views,
     * leaves the number as it is.
     * Given an origin, undo() can take a step out of the middle of the list.
     * A step's number stands for the list up to that step. Each step above the
     * one taken out then has other steps below it, so the store gives each of
     * them a new number from its count.
     * A redo puts a step back onto the end of the list. The step gets its own
     * number back if the list is as it was when undo() took the step back, and
     * the number of the redo otherwise.
     * While every undo that takes a step out of the middle names the same
     * origin, the same steps always have the same number. After undos of two
     * different origins have taken steps out of the middle, the list can hold
     * the same steps that it held at an earlier time, but under another number.
     * A plugin that compares the numbers then finds unsaved work that is not
     * there, which errs toward keeping work.
     *
     * It returns 0 while the list is empty, unless the store has dropped steps
     * from it: the list keeps the last 1,000 steps, and once it holds that many,
     * the store drops the oldest step whenever the board takes a new one.
     * Dropping a step leaves the number of the last step as it is.
     * If undo() then empties the list, it returns the number of the newest step
     * that the store dropped, since the board still holds what that step
     * changed.
     */
    lastUndoStep(): number;
    /** The plugin classes packages define, by id. */
    readonly plugins: Plugins;
    /** The board options packages define, by id. */
    readonly options: Options;
    /**
     * The block registry's entries that the store opened the board with, from
     * the reply to `hello`.
     */
    blockRegistry(): ReadonlyMap<RegistryId, RegistryEntry>;
    /**
     * The versions of the packages that R loaded, by name, from the reply to
     * `hello`.
     */
    packages(): Readonly<Record<string, string>>;
    /**
     * The edit id of a block or of a plugin, by the id of its class, which only
     * their own edits change and which a delta names to be refused where another
     * edit came first.
     */
    editId(of: {
        readonly block: BlockId;
    } | {
        readonly plugin: PluginClassId;
    }): number | undefined;
}
export interface StoreOptions {
    readonly hello?: HelloReply;
    readonly signal?: AbortSignal;
    readonly migration?: (registryId: RegistryId) => Migration | undefined;
}
export declare function createStore(options?: StoreOptions): Store;
