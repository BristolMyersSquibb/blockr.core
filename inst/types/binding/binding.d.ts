import type { OptionId } from "../types/board.ts";
import type { Notifier } from "../types/core-api.ts";
import type { BlockHost, OptionHost, State } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
/**
 * How long a binding waits after the last keystroke before it submits,
 * in milliseconds.
 */
export declare const PAUSE = 500;
/**
 * The binding of a control to one value that the host holds:
 * a state arg of a block, by its name,
 * the value of a board option, by the board option's id,
 * or a value that a function reads from a block's state,
 * for a control that sets several state args or edits part of one,
 * such as the join that two state args make, or one condition of a list.
 * It needs neither the DOM nor React,
 * so that any widget meets the contract of a block's UI once it is bound
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract),
 * whether core's React inputs, a module's own or blockr.ui's:
 * - A binding shows the value as the host holds it,
 *   and shows it again whenever it changes,
 *   since undo, the assistant and plugins change it too,
 *   but not while the user is typing in the control.
 * - A binding submits only when the user acts,
 *   never to fill in a value once data arrives.
 *   A pick, such as in a select, it submits at once, and so it unsets a state
 *   arg that the user clears.
 *   Typing, which changes the control with every keystroke,
 *   it submits once the user pauses, presses Enter or leaves the control,
 *   so that a burst of typing is one edit and one undo step,
 *   and typing still pending as the binding ends it submits then.
 *   That suits a control whose text is the start of what the user means
 *   while the user types, such as a text field.
 *   A control whose value passes through wrong values as the user types,
 *   as a number passes through 15 on the way to 150, hands the binding
 *   nothing until the user ends the edit by pressing Enter or leaving the
 *   control, so that no pause submits a wrong value.
 *   Such a control drops an edit that the user has not ended as its binding
 *   ends.
 * - A binding builds each change that it submits from the state as the host
 *   holds it then, after the pause for typing too,
 *   so that a control that edits part of a state arg, such as one condition
 *   of a list, keeps an edit made in the meantime, such as a condition that
 *   the assistant added.
 *   It submits nothing that the host holds already.
 * - Where the host refuses a submit, core tells the user why through a
 *   notification about the block or the board option, unless the binding
 *   passes the host a notifier, as one does for a control that shows why
 *   itself, as core's inputs do below themselves.
 *   Where the second of two functions fails to build a change, which no host
 *   then sees, the binding tells the user why itself in the same way, and
 *   logs what the function threw.
 */
export interface Binding {
    /** The value as the host holds it now. */
    get(): Json | undefined;
    /**
     * Submits a value that the user picked, at once,
     * unless the host holds it already,
     * and resolves with whether the host took it.
     * Where the host refused it, the control is shown the value the host holds
     * again.
     */
    commit(value: Json): Promise<boolean>;
    /**
     * Unsets the state arg, as the user clears an arg without a default, at
     * once, unless the host holds no value under it already, and resolves with
     * whether the host took it, as commit() does.
     * A binding made with two functions submits the change that the second
     * builds from undefined.
     * A board option always holds a value, so that of a board option refuses.
     */
    unset(): Promise<boolean>;
    /**
     * Takes what the user typed, which it submits once the user pauses,
     * unless the user types on.
     * Until then, the control is shown nothing the host announces.
     * Given undefined, as for a number out of range, it submits nothing.
     */
    type(value: Json | undefined): void;
    /**
     * Submits what the user typed at once,
     * as on Enter or as the user leaves the control.
     */
    flush(): void;
    /**
     * Submits what the user typed, and stops following the host,
     * as the control goes.
     */
    release(): void;
}
/** What bind() takes beside the host, the value that it binds and `show`. */
export interface BindOptions {
    /**
     * Hears how each submit ended: null where the host took it,
     * and otherwise what refused it, or what the second of two functions threw.
     */
    readonly settled?: (error: unknown) => void;
    /**
     * Takes the notification of each submit that the host refuses, which core
     * then does not raise, for a control that shows why itself, through
     * `settled`. The binding passes it to the host's submit().
     * Given one, the binding raises no notification either where the second of
     * two functions fails to build a change.
     */
    readonly notifier?: Notifier;
}
/** What follow() takes beside the host and the request's name. */
export interface FollowOptions {
    /**
     * The args that the request passes.
     * The request is asked again whenever they change, or what `reads` gives,
     * or the revisions of a block's linked data inputs.
     */
    readonly args?: () => Readonly<Record<string, Json>>;
    /**
     * What else the request reads, such as a state arg that its function names.
     */
    readonly reads?: () => Json;
    /**
     * What it does each time it asks, until that ask answers or fails,
     * such as keep a module's inputs from marking the state
     * against the last answer, which is for older data meanwhile.
     */
    readonly loading?: () => void;
    /** What it does with an answer. */
    readonly answer: (answer: Json | Blob) => void;
    /**
     * What it does with why a request failed, where it does more than keep the
     * last answer it had.
     */
    readonly failed?: (error: unknown) => void;
}
/**
 * The first of the two functions that bind(), the controls and useValue()
 * take in place of a state arg's name: it reads the value that the control
 * shows from the block's state, such as the join that two state args make.
 */
export type Read<S extends State = State> = (state: S) => Json | undefined;
/**
 * The second of the two functions that bind(), the controls and useValue()
 * take in place of a state arg's name: it builds the change of the state that
 * the control submits, from the value and from the state as the host holds it
 * then, such as both state args of the join.
 */
export type Change<S extends State = State> = (value: Json | undefined, state: S) => Partial<S>;
/**
 * What draws the value in a control, which the binding calls with the value as
 * the host holds it now, and again whenever it changes, but while the user is
 * typing in the control.
 */
export type Show = (value: Json | undefined) => void;
/**
 * A request that follow() follows.
 * A followed request is asked again whenever what it reads changes,
 * the revisions of a block's linked data inputs among them,
 * and hands on only the answer of the latest request asked.
 * It says each time that it asks,
 * so that a module can tell that the last answer it got is for older data
 * until that ask answers or fails.
 */
export interface Followed {
    /** Asks again, as after the user acted, such as by opening a directory. */
    refresh(): void;
    /** Gives up the request in flight, and stops following the host. */
    release(): void;
}
/**
 * Binds a control to the value under the key,
 * calling `show` with the value now and whenever it changes,
 * but while the user is typing in the control.
 */
export declare function bind<S extends State>(host: BlockHost<S>, key: Extract<keyof S, string>, show: Show, options?: BindOptions): Binding;
/**
 * Binds a control to the value that `read` reads from the block's state,
 * such as the join that two state args make, or one condition of a list.
 * The binding calls `change` only as it submits a value,
 * with the state as the host holds it then,
 * for the change of the state that it submits,
 * such as both state args of the join, or the list with that condition
 * replaced.
 */
export declare function bind<S extends State>(host: BlockHost<S>, read: Read<S>, change: Change<S>, show: Show, options?: BindOptions): Binding;
/**
 * A board option's host holds one value, under the board option's id, as the
 * host gives it in `option`.
 */
export declare function bind<V extends Json>(host: OptionHost<V>, key: OptionId, show: Show, options?: BindOptions): Binding;
/**
 * Follows a request of the block's class or of the board option,
 * asked now and again whenever what it reads changes,
 * giving the last one asked up,
 * and calls `loading` each time it asks.
 * A block's request waits while no demand keeps the block evaluated, as its
 * context's `demanded` says, and asks once one does.
 */
export declare function follow(host: BlockHost | OptionHost, name: string, options: FollowOptions): Followed;
/**
 * The strings in an array, such as the answer of a request that R writes from
 * a character vector, or none where it is no array.
 */
export declare function strings(value: unknown): readonly string[];
