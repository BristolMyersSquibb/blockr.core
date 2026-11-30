import type { Binding, Followed, FollowOptions } from "../binding/index.ts";
import type { BlockHost, OptionHost, State } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
/**
 * What a number field of the controls gives the module, which changes the field
 * after it is made.
 */
export interface NumberField {
    /** Sets the largest number the field takes, or none. */
    setMaxValue(maxValue: number | undefined): void;
    /**
     * Says whether the largest number may be for older data,
     * as from the option `loading` of follow() until the request answers.
     * Meanwhile the field submits a number above it, and marks none.
     */
    setOutdated(outdated: boolean): void;
}
/**
 * What a select of the controls gives the module, which changes the select
 * after it is made.
 */
export interface ComboBox {
    /** Gives the select its items, in place of those that it held. */
    setItems(items: readonly Item[]): void;
    /**
     * Says whether the items may be for older data,
     * as from the option `loading` of follow() until the request answers.
     * Meanwhile the select keeps them, and shows a value that they lack as it
     * is.
     */
    setOutdated(outdated: boolean): void;
}
/**
 * An item of a select of the controls: the value it sets by its id, and how
 * it reads by its name, the id where it has none, as React Aria's docs write
 * items.
 */
export interface Item {
    /** The value that the item sets. */
    readonly id: string;
    /** How the item reads, the id where it has none. */
    readonly name?: string;
}
/**
 * What a text field of the controls takes besides its key, by the names of the
 * props of blockr.ui's TextField.
 */
export interface TextFieldOptions {
    /** The field's label. */
    readonly label: string;
    /** What the field shows while it is empty. */
    readonly placeholder?: string;
    /** What the field says below itself about what it takes. */
    readonly description?: string;
    /** The rows of a text area, for text of several lines, where above 1. */
    readonly lines?: number;
}
/**
 * What a number field of the controls takes besides its key, by the names of
 * the props of blockr.ui's NumberField.
 */
export interface NumberFieldOptions {
    /** The field's label. */
    readonly label: string;
    /** What the field says below itself about what it takes. */
    readonly description?: string;
    /** The smallest number that the field takes. */
    readonly minValue?: number;
    /**
     * The largest number that the field takes, until setMaxValue() gives another.
     */
    readonly maxValue?: number;
    /**
     * The step of the number, which the field's buttons and arrow keys move it
     * by, and which the number must be on, counting from minValue: 1 for a
     * whole number.
     */
    readonly step?: number;
}
/**
 * What a select of the controls takes besides its key, by the names of the
 * props of blockr.ui's ComboBox.
 */
export interface ComboBoxOptions {
    /** The select's label. */
    readonly label: string;
    /** What the field shows while nothing is picked. */
    readonly placeholder?: string;
    /** The items, which the select filters by what the user types. */
    readonly items?: readonly Item[];
    /** Whether it picks one string, or an array of strings. */
    readonly selectionMode?: "single" | "multiple";
    /**
     * Where it picks several, whether it submits them in the order of the
     * items, rather than in the order the user picked them.
     */
    readonly ordered?: boolean;
    /**
     * Whether it always holds a pick, so that its field offers no button that
     * clears it.
     */
    readonly isRequired?: boolean;
    /** What its list says once its items are known and there are none. */
    readonly renderEmptyState?: () => string;
}
/**
 * The controls of a module, by the keys of the values they bind:
 * a block's state args, or the board option's id.
 */
export interface Controls<K extends string = string> {
    /**
     * The element that holds the controls in the order they were made,
     * each of which says below itself why the host refused what it submitted,
     * and below them the line that alert() fills.
     */
    readonly el: HTMLElement;
    /** Puts an element that a module draws itself among the controls. */
    add(node: Node): void;
    /** The value under the key as the host holds it now. */
    get(key: K): Json | undefined;
    /**
     * Binds a control of the module's own to the value under the key,
     * calling `show` with the value now and whenever it changes,
     * but while the user is typing in the control.
     * Why the host refused what it submitted shows in the line below the
     * controls.
     */
    bind(key: K, show: (value: Json | undefined) => void): Binding;
    /**
     * A text field for a string, blockr.ui's TextField, a text area where it
     * spans lines, whose spelling the browser does not check, as of code.
     */
    text(key: K, options: TextFieldOptions): void;
    /**
     * A number field for a number, blockr.ui's NumberField, no smaller than
     * `minValue`, and no larger than `maxValue` or the number that
     * setMaxValue() gives, but while setOutdated() says that it may be for
     * older data.
     */
    number(key: K, options: NumberFieldOptions): NumberField;
    /**
     * A select, blockr.ui's ComboBox, of one string, or of an array of strings
     * where its selectionMode is "multiple", which shows `placeholder` while
     * nothing is picked.
     * It takes no items until they are given, here or through setItems(),
     * and shows a value meanwhile as it is.
     * Once they are, it shows a value that they lack as missing,
     * and marks itself invalid,
     * but not while setOutdated() says that they may be for older data.
     * So its items must hold every value it takes, not a part of them.
     * It submits one string as the user picks it, and several once, as its list
     * closes, after those the value holds, or where `ordered`, in the order of
     * the items.
     */
    comboBox(key: K, options: ComboBoxOptions): ComboBox;
    /**
     * A checkbox for a logical, blockr.ui's Checkbox, with its label beside it.
     */
    checkbox(key: K, options: {
        label: string;
    }): void;
    /**
     * A request of the block's class or of the board option,
     * asked as the module mounts and again whenever what it reads changes.
     */
    follow(name: string, options: FollowOptions): Followed;
    /**
     * Says why something the user did failed, such as an upload,
     * or clears the line given null.
     */
    alert(error: unknown): void;
    /**
     * Submits all typing still pending, gives up the requests in flight,
     * stops following the host and empties `el`.
     * The module returns it from its render(), for core to call as it unmounts
     * the module, and the controls call it themselves as core aborts the signal.
     */
    readonly cleanup: () => void;
}
/**
 * The controls of a block's UI, each of which takes two functions in place
 * of its key, as bind() does: the first reads the value that the control
 * shows from the block's state, and the second builds the change that it
 * submits from a value and from the state as the host holds it then,
 * as for a select of the join that two state args make, or a text field of
 * one condition of a list.
 */
export interface BlockControls<S extends State = State> extends Controls<Extract<keyof S, string>> {
    bind(key: Extract<keyof S, string>, show: Show): Binding;
    bind(read: Read<S>, change: Change<S>, show: Show): Binding;
    text(key: Extract<keyof S, string>, options: TextFieldOptions): void;
    text(read: Read<S>, change: Change<S>, options: TextFieldOptions): void;
    number(key: Extract<keyof S, string>, options: NumberFieldOptions): NumberField;
    number(read: Read<S>, change: Change<S>, options: NumberFieldOptions): NumberField;
    comboBox(key: Extract<keyof S, string>, options: ComboBoxOptions): ComboBox;
    comboBox(read: Read<S>, change: Change<S>, options: ComboBoxOptions): ComboBox;
    checkbox(key: Extract<keyof S, string>, options: {
        label: string;
    }): void;
    checkbox(read: Read<S>, change: Change<S>, options: {
        label: string;
    }): void;
}
type Read<S extends State = State> = (state: S) => Json | undefined;
type Change<S extends State = State> = (value: Json | undefined, state: S) => Partial<S>;
type Show = (value: Json | undefined) => void;
/**
 * The controls of a block's UI, bound to the block's state args,
 * or of a board option's UI, bound to the board option's value under its id.
 * The module puts `el` in its element and returns `cleanup` from its render().
 */
export declare function controls<S extends State>(host: BlockHost<S>, signal: AbortSignal): BlockControls<S>;
/** A board option's controls take its id as their key. */
export declare function controls<V extends Json>(host: OptionHost<V>, signal: AbortSignal): Controls;
export {};
