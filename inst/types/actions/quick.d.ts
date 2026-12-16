import type { Board } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";
import type { Json } from "../types/json.ts";
import type { BoardAction, CommandCall, Target } from "./actions.ts";
/** A level of a quick action: its rows, under a title. */
export interface QuickLevel {
    /** The level's title. */
    readonly title?: string;
    /** Whether a field narrows the rows as the user types, false unless given. */
    readonly filter?: boolean;
    /**
     * What was picked so far, which the level's open icon hands the advanced
     * action.
     */
    readonly picked?: Json;
    /** The level's rows. */
    readonly rows: readonly QuickRow[];
}
/**
 * A row of a level of a quick action: an item, which the user picks, a multi,
 * whose choices the user ticks, or a text row, a field, as for a name.
 */
export type QuickRow = {
    /** That the row is an item, which the user picks. */
    readonly kind: "item";
    /** What the row says. */
    readonly label: string;
    /**
     * The heading that the row goes under, as a block class under its
     * category.
     */
    readonly heading?: string;
    /** Its icon, as SVG markup. */
    readonly icon?: string;
    /** What the row shows at its end. */
    readonly detail?: string;
    /**
     * Texts by which the filter finds the row besides its label and its
     * detail, as a block class's description and keywords.
     * The row does not show them.
     */
    readonly search?: readonly string[];
    /**
     * Its category, which is that of its board action in the menu of a
     * target.
     */
    readonly category?: BoardAction["category"];
    /**
     * Whether a tick shows at the item's start, for an item that offers a
     * pick or a toggle: true for the current pick and for a toggle that is
     * on, and false for another pick and for a toggle that is off.
     * Picking the item runs its pick, as for any item, since the tick only
     * shows what holds.
     */
    readonly checked?: boolean;
    /**
     * Returns the batch to run, or the next level, either of which may wait.
     */
    pick(): readonly CommandCall[] | QuickLevel | Promise<readonly CommandCall[] | QuickLevel>;
    /** What the item's open icon hands the advanced action. */
    readonly advanced?: Json;
} | {
    /** That the row is a multi, whose choices the user ticks. */
    readonly kind: "multi";
    /** What the row says. */
    readonly label: string;
    /** The choices. */
    readonly choices: readonly {
        /** The choice's id, which apply() gets. */
        readonly id: string;
        /** What the choice says. */
        readonly label: string;
        /** Whether the choice is ticked as the level opens. */
        readonly picked: boolean;
    }[];
    /**
     * Returns the batch that applies the ticks, which core runs as the menu
     * closes, with the ids of the choices ticked then, in their order.
     */
    apply(picked: readonly string[]): readonly CommandCall[];
} | {
    /** That the row is a field, as for a name. */
    readonly kind: "text";
    /** What the field's label says. */
    readonly label: string;
    /** What the field holds as the level opens. */
    readonly value?: string;
    /**
     * Says why it refuses a value, or returns undefined for one that it
     * takes.
     */
    check?(value: string): string | undefined;
    /** Returns the batch that the value runs. */
    submit(value: string): readonly CommandCall[];
};
/**
 * A level as the menu shows it now, which the module that draws the menu
 * draws.
 */
export interface ShownLevel {
    /**
     * A number of its own, which another level that shows in its place does not
     * have, so that a view draws that level afresh.
     */
    readonly id: number;
    /**
     * What names the level to assistive technology: its title, or else the label
     * of the board action whose quick action it is, or "Board actions" for the
     * menu of a target.
     */
    readonly label: string;
    /** The level's title. */
    readonly title?: string;
    /** The filter's text, where the level has a filter. */
    readonly filter?: string;
    /**
     * Whether the level shows the open icon, as it does where the board action
     * has an advanced action.
     */
    readonly advanced: boolean;
    /** Whether Escape goes back a level, rather than closing the menu. */
    readonly back: boolean;
    /** Whether a promise of quick, pick or run is pending. */
    readonly loading: boolean;
    /**
     * The message that such a promise rejected with, or that a fault of the
     * board action's package gave.
     */
    readonly error?: string;
    /**
     * The rows that the filter leaves, without their functions, and a multi
     * with the choices that it leaves.
     */
    readonly rows: readonly ShownRow[];
}
/**
 * A row as the menu shows it now: an item without its functions, a multi
 * whose choices say whether each is ticked now, and a text row with its value
 * now.
 */
export type ShownRow = (Omit<Extract<QuickRow, Record<"kind", "item">>, "pick" | "advanced"> & {
    /**
     * Whether the item shows the open icon, as it does where it gives
     * `advanced` and the board action has an advanced action.
     */
    readonly advanced?: true;
}) | Omit<Extract<QuickRow, Record<"kind", "multi">>, "apply"> | {
    /** That the row is a field, as for a name. */
    readonly kind: "text";
    /** What the field's label says. */
    readonly label: string;
    /** What the field holds now. */
    readonly value: string;
    /**
     * Why its check refuses the value, once the user has tried to submit it.
     */
    readonly refusal?: string;
};
/**
 * A menu that core runs by the rules of a quick action, and that draws
 * nothing, as the module that draws the menu, a `MenuModule`, gets it.
 * Each member stands for what the user does in the menu, and does nothing once
 * the menu has closed.
 * The rows are those of the level shown, by their index in its rows, whatever
 * the order in which the module shows them.
 * Core runs the batch that a pick, a text row or the ticks of a multi give, as
 * one step of the user, and tells the user why the store or the command
 * registry refused it.
 * No member relies on `this`, and get() returns the same object until the menu
 * changes, so that a module in React reads the menu with
 * `useSyncExternalStore(menu.subscribe, menu.get)`.
 */
export interface OpenMenu {
    /** The level that the menu shows now, the same object until it changes. */
    readonly get: () => ShownLevel;
    /** Calls fn whenever that changes, and once more as the menu closes. */
    readonly subscribe: (fn: () => void) => () => void;
    /**
     * A click or Enter on a row: it picks an item and submits a text row.
     * Without a row, it is Enter in the filter, which picks the first row left.
     */
    readonly pick: (row?: number) => void;
    /**
     * A click on the open icon of an item, by the item's index, or without
     * one, on the level's, which closes the menu and opens the advanced action.
     * It does nothing where the item or the level shows no open icon.
     */
    readonly openAdvanced: (row?: number) => void;
    /**
     * A click on a choice of a multi, by the choice's id, which ticks or unticks
     * it.
     */
    readonly tick: (row: number, choice: string) => void;
    /**
     * The filter's text, or with a row, a text row's value, as the user types.
     */
    readonly type: (value: string, row?: number) => void;
    /** Escape. */
    readonly escape: () => void;
    /** A click outside the menu, or Tab, which applies the ticks of a multi. */
    readonly close: () => void;
}
export interface DrivenMenu extends Omit<OpenMenu, "pick" | "openAdvanced" | "close"> {
    readonly closed: () => boolean;
    readonly pick: (row?: number) => Promise<void>;
    readonly openAdvanced: (row?: number) => Promise<void>;
    readonly close: () => Promise<void>;
    readonly drop: () => void;
}
export type MenuStart = {
    readonly actions: readonly BoardAction[];
} | {
    readonly action: BoardAction;
};
export interface MenuParts {
    readonly board: () => Board;
    readonly target: Target;
    readonly core: () => CoreApi;
    readonly applies: (action: BoardAction) => boolean;
    readonly run: (batch: readonly CommandCall[], action: BoardAction) => Promise<void>;
    readonly trigger: (action: BoardAction) => Promise<void>;
    readonly advanced: (action: BoardAction, opened: {
        readonly picked?: Json;
        readonly filter?: string;
    }) => Promise<void>;
    readonly failed: (action: BoardAction, failure: Error) => void;
    readonly closed: (ran: Promise<void> | undefined) => void;
}
export declare function inMenuOrder(actions: readonly BoardAction[]): BoardAction[];
export declare function openMenu(start: MenuStart, parts: MenuParts): DrivenMenu;
export declare function levelItem(label: string, level: QuickLevel): QuickRow;
export declare function nameRow(value: string, submit: (name: string) => readonly CommandCall[]): QuickRow;
export declare function isBatch(value: unknown): value is readonly CommandCall[];
