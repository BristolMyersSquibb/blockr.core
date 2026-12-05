import type { ShowDialog, Target } from "../actions/index.ts";
/**
 * An advanced action that core shows in its dialog. Each member does nothing
 * once the dialog has closed.
 */
export interface StubAdvanced {
    /** The dialog's title, the board action's label. */
    readonly title: string;
    /** The target that the advanced action opened on. */
    readonly target: Target;
    /**
     * The element in which core renders the advanced action, at the end of the
     * page's body until the dialog closes.
     */
    readonly el: HTMLElement;
    /**
     * Whether the dialog has closed, as it does once done() ends the advanced
     * action.
     */
    closed(): boolean;
    /** Closes the dialog, as Escape or its Close button does. */
    close(): void;
}
export declare function stubDialogs(): {
    readonly show: ShowDialog;
    readonly open: () => StubAdvanced | undefined;
};
