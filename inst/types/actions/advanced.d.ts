import type { Delta, Store } from "../store/index.ts";
import type { BoardActionId, PluginClassId } from "../types/board.ts";
import type { CoreApi, FrontendModule, Notification, Notifier } from "../types/core-api.ts";
import type { Rendered } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import type { BoardAction, CommandCall, Target } from "./actions.ts";
/**
 * What the module of an advanced action exports as its default, beside the
 * major of core's JS API that it was built against, as `export const api = 1`:
 * a module that holds every option of its board action, as the block picker
 * holds a new block's class, id, name and input, and that core shows in a
 * place with enough room
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#the-advanced-action).
 * It meets the contract of a UI module, with CoreApi in place of a host
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract).
 * The guide to board actions shows where core shows an advanced action, and
 * what done() does
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html#advanced-actions).
 */
export interface AdvancedModule {
    /**
     * Draws the advanced action in `el`, and returns its cleanup, at once or
     * once it resolves.
     * Core calls it with the element, CoreApi, the target, a signal, which
     * aborts as core unmounts the module, and done().
     * Opened from the open icon of a quick action, it gets `picked` and
     * `filter` too.
     */
    render(args: {
        el: HTMLElement;
        core: CoreApi;
        target: Target;
        /**
         * What the open icon handed it: the level's `picked` or the item's
         * `advanced`, and the text in the level's filter.
         */
        picked?: Json;
        filter?: string;
        signal: AbortSignal;
        /**
         * Runs the batch as one step of the user and ends the advanced action, or
         * with no batch only ends it, and rejects where the batch is refused. It
         * needs no `this`, so that a module may take it out of its args.
         */
        done: (calls?: readonly CommandCall[], opts?: {
            notifier?(notifications: readonly Notification[]): void;
        }) => Promise<void>;
    }): Rendered;
}
export type Place = NonNullable<FrontendModule["advanced"]>;
export type PlaceArgs = Parameters<Place>[0];
export type ShowDialog = (args: PlaceArgs, at: {
    readonly el: HTMLElement;
    readonly id: BoardActionId;
    readonly signal?: AbortSignal;
}) => () => void;
export interface Batching {
    readonly call?: string;
    readonly extend?: ((deltas: readonly Delta[]) => unknown) | undefined;
    readonly notifier?: Notifier | undefined;
}
export interface AdvancedParts {
    readonly store: Pick<Store, "board" | "hasBoard" | "subscribe">;
    readonly core: () => CoreApi;
    readonly applies: (action: BoardAction, target: Target) => boolean;
    readonly run: (batch: readonly CommandCall[], batching: Batching) => Promise<void>;
    readonly frontend: () => Place | undefined;
    readonly dialog: ShowDialog;
    readonly raise: (notification: Omit<Notification, "id">) => void;
    readonly classOf: (action: BoardAction) => PluginClassId | undefined;
    readonly signal?: AbortSignal;
}
export interface Opening {
    readonly el: HTMLElement;
    readonly place?: {
        readonly show: Place;
        readonly key: unknown;
    } | undefined;
    readonly extend?: ((deltas: readonly Delta[]) => unknown) | undefined;
    readonly call?: string;
    readonly notifier?: Notifier | undefined;
    readonly picked?: Json;
    readonly filter?: string;
}
export interface Advanced {
    open(action: BoardAction, target: Target, opening: Opening): Promise<void>;
    mount(el: HTMLElement, action: BoardAction, target: Target, picked: Json | undefined): () => void;
}
export declare function createAdvanced(parts: AdvancedParts): Advanced;
export declare const showDialog: ShowDialog;
