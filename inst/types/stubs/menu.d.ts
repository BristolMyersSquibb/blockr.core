import type { ShowMenu, ShownLevel } from "../actions/index.ts";
/**
 * A menu of board actions, which a test drives as a user would. Each member
 * does nothing once the menu has closed.
 */
export interface StubMenu {
    /**
     * The level that the menu shows now: its title, the filter's text where it
     * has a filter, whether Escape goes back a level, whether it loads, the
     * message in place of its rows where a promise rejected, and the rows that
     * the filter leaves, without their functions. It is undefined once the
     * menu has closed.
     */
    level(): Omit<ShownLevel, "id"> | undefined;
    /** Whether the menu has closed. */
    closed(): boolean;
    /**
     * Picks the first row with the label given, as a click on it does: an item
     * runs its batch or opens the next level, and a text row submits its value,
     * as Enter in it does. Without a label, it is Enter in the filter, which
     * picks the first row left. It resolves once what the pick started has
     * settled: the next level shows, or the menu has closed and its batch has
     * run. It rejects with the refusal where the store or the command registry
     * refuses the batch, and throws where the level shows no row with the label.
     */
    pick(label?: string): Promise<void>;
    /**
     * Clicks the open icon of the item with the label given, or without a
     * label, the level's, which closes the menu and opens the board action's
     * advanced action. It resolves once the advanced action ends, and throws
     * where the item or the level shows no open icon.
     */
    openAdvanced(label?: string): Promise<void>;
    /**
     * Ticks the choice with the label given of the multi with the label given,
     * or unticks it, as a click on it does. It throws where the level shows no
     * such choice.
     */
    tick(row: string, choice: string): void;
    /**
     * Types the value into the text row with the label given, in place of what
     * it holds, or into the filter without a label. It throws where the level
     * shows no such text row.
     */
    type(value: string, row?: string): void;
    /**
     * Escape, which goes back a level, or closes the menu from its first level.
     */
    escape(): void;
    /**
     * A click outside the menu, which applies the ticks of a multi. It resolves
     * once the batch that they apply has run, and rejects with the refusal.
     */
    close(): Promise<void>;
}
export declare function stubMenus(): {
    readonly show: ShowMenu;
    readonly open: () => StubMenu | undefined;
};
