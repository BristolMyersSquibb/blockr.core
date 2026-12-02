import type { ReactElement } from "react";
import type { Notification } from "../types/core-api.ts";
/** What NotificationList takes. */
export interface NotificationListProps {
    /** The notifications, in the order to show them in. */
    readonly notifications: readonly Notification[];
    /** The name by which a screen reader reads the list. */
    readonly "aria-label"?: string;
}
/**
 * The list of notifications that core offers a UI, in the message style of
 * blockr.ui's design system
 * (https://github.com/BristolMyersSquibb/blockr.ui/blob/e14e8310481e98b156871bf96669b41cb88c8435/vignettes/articles/design-system.Rmd#L1374-L1377).
 * A UI hands it the notifications as useNotified() gives them.
 * The UI places the list, and wraps it in what it needs, such as a live
 * region or a fold.
 * - The list holds an item for each notification, in the order given.
 *   Each item holds the notification's severity in `data-severity`, and its
 *   message as text.
 * - An error takes the colour of an error, `destructive`: its text,
 *   `destructive-text`, on a tint of the colour at 10%, with an edge of the
 *   colour at 35%.
 *   A warning takes the colour of a warning, `warning`, in the same way, with
 *   an edge at 45%.
 *   The design system gives a message no colour, so a message takes neutral
 *   colours: the text around it on the quiet fill `muted`, with an edge of
 *   `border`.
 * - Each item is 13px, with a radius of 6px.
 *   It keeps the message's line breaks, and wraps a long word, such as a path.
 * - The caller names the list, as "Errors".
 * - Where no notification is given, the list draws nothing.
 */
export declare function NotificationList({ notifications, "aria-label": label }: NotificationListProps): ReactElement | null;
