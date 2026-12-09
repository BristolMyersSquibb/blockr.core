import { ToastQueue } from "@blockr/ui";
import type { Board } from "../types/board.ts";
import type { BoardObject, CoreApi, Notification } from "../types/core-api.ts";
/**
 * How long a message's toast shows before it goes, in milliseconds, its fade
 * included.
 */
export declare const SHOWN_FOR = 5000;
/** The toasts of a frontend, which createToasts() gives. */
export interface Toasts {
    /**
     * The queue of the toasts, which blockr.ui's ToastRegion draws, each holding
     * its notification.
     */
    readonly queue: ToastQueue<Notification>;
    /**
     * Applies the rule again to the notifications that hold, as after a change
     * to what the rule reads, such as the view that the page shows.
     */
    readonly update: () => void;
    /** Stops following the notifications. */
    readonly stop: () => void;
}
/**
 * The toasts of the notifications for which `toasted` holds, the frontend's
 * rule for which notifications show as toasts, as a queue that blockr.ui's
 * ToastRegion draws.
 * It follows the notifications that CoreApi holds, and applies the rule as one
 * comes or goes.
 * A rule that reads more than the notification, such as the view that the
 * page shows, has the frontend call update() as what it reads changes.
 * - A message's toast fades after SHOWN_FOR milliseconds, while a warning's or
 *   an error's toast stays until the user closes it.
 * - A toast goes as soon as core withdraws its notification, or the rule no
 *   longer holds for it, and comes back, as the latest toast, where the rule
 *   holds for it again.
 * - A toast that faded or that the user closed does not come back while its
 *   notification holds.
 */
export declare function createToasts(notifications: Pick<CoreApi["notifications"], "get" | "subscribe">, toasted: (notification: Notification) => boolean): Toasts;
/**
 * What the first line of a toast names: the board object that its
 * notification concerns, by the name that the page shows for it, or the board
 * for none.
 * A board object that core no longer knows goes by its id, as core's messages
 * name an id.
 * Beside it, a toast names the package of the module that the notification's
 * source names, `notification.source.module?.package`, where it names one.
 */
export declare function concerned(about: BoardObject | undefined, core: {
    readonly options: Pick<CoreApi["options"], "registered">;
    readonly plugins: Pick<CoreApi["plugins"], "appPlugins">;
}, board: Board): string;
/**
 * Whether the notification is core's request to reload the page, whose toast
 * offers a button that reloads it.
 * Core raises it where R runs other versions of packages than the page loaded.
 * A module's notification is never one, whatever its code.
 */
export declare function isReload(notification: Notification): boolean;
