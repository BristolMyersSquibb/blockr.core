// The toasts of a frontend, which core ships to packages in
// `@blockr/core/components` (./index.ts), so that every frontend follows the
// notifications of the board in one way
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#cores-basic-frontend).
// The frontend gives its rule for which notifications show as toasts, and
// draws the toasts with blockr.ui's ToastRegion, React Aria's:
// - A toast shows for each notification for which the rule holds, whatever
//   its severity and whoever raised it, in the order in which the
//   notifications came.
// - A message's toast fades after five seconds, while a warning's or an
//   error's toast stays until the user closes it. React Aria pauses the five
//   seconds of every message's toast while the pointer rests on the toasts or
//   the keyboard's focus is in them.
// - A toast goes as soon as core withdraws its notification, or the rule no
//   longer holds for it, and comes back, as the latest toast, where the rule
//   holds for it again.
// - A toast that faded or that the user closed does not come back while its
//   notification holds. The store keeps the ids of those notifications, and
//   forgets each id once core withdraws its notification.
// - React Aria leaves the toasts within reach while a modal makes the rest of
//   the page inert, so the user can still close them, and F6 moves the focus
//   to them.
// Core's basic frontend toasts each notification that concerns neither a
// block nor a plugin that it shows in a section (../modules/basic/index.tsx),
// and the dock each one that no card and no panel of the active view shows.
// The queue is blockr.ui's, so this file sits in the entry that may import
// blockr.ui, rather than in the React SDK, which imports nothing of it.

import { ToastQueue } from "@blockr/ui";
import type { Board } from "../types/board.ts";
import type { BoardObject, CoreApi, Notification } from "../types/core-api.ts";
import { idText, own } from "../internal/index.ts";

/**
 * How long a message's toast shows before it goes, in milliseconds, its fade
 * included.
 */
export const SHOWN_FOR = 5000;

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
export function createToasts(
  notifications: Pick<CoreApi["notifications"], "get" | "subscribe">,
  toasted: (notification: Notification) => boolean,
): Toasts {
  const queue = new ToastQueue<Notification>();
  // The key of the toast of each notification that shows, by the
  // notification's id.
  const keys = new Map<string, string>();
  // The ids of the notifications whose toasts faded or that the user closed,
  // while the notifications hold.
  const gone = new Set<string>();

  function update(): void {
    const heard = notifications.get();
    const shown = new Set(heard.filter(toasted).map((notification) => notification.id));
    for (const [id, key] of keys) {
      if (shown.has(id)) continue;
      keys.delete(id);
      queue.close(key);
    }
    const holding = new Set(heard.map((notification) => notification.id));
    for (const id of gone) {
      if (!holding.has(id)) gone.delete(id);
    }
    for (const notification of heard) {
      const { id } = notification;
      if (!shown.has(id) || gone.has(id) || keys.has(id)) continue;
      const key = queue.add(notification, {
        timeout: notification.severity === "message" ? SHOWN_FOR : undefined,
        // A toast that faded or that the user closed, rather than one that the
        // store closed, which no longer has its key.
        onClose: () => {
          if (keys.get(id) !== key) return;
          keys.delete(id);
          gone.add(id);
        },
      });
      keys.set(id, key);
    }
  }

  const off = notifications.subscribe(() => {
    update();
  });
  update();

  return {
    queue,
    update,
    stop() {
      off();
    },
  };
}

/**
 * What the first line of a toast names: the board object that its
 * notification concerns, by the name that the page shows for it, or the board
 * for none.
 * A board object that core no longer knows goes by its id, as core's messages
 * name an id.
 * Beside it, a toast names the package of the module that the notification's
 * source names, `notification.source.module?.package`, where it names one.
 */
export function concerned(
  about: BoardObject | undefined,
  core: {
    readonly options: Pick<CoreApi["options"], "registered">;
    readonly plugins: Pick<CoreApi["plugins"], "appPlugins">;
  },
  board: Board,
): string {
  if (about === undefined) return "Board";
  if ("option" in about) return `Board option "${core.options.registered().get(about.option)?.label ?? idText(about.option)}"`;
  if ("plugin" in about) return `Plugin "${core.plugins.appPlugins().get(about.plugin)?.name ?? idText(about.plugin)}"`;
  if ("stack" in about) return `Stack "${own(board.stacks, about.stack)?.name ?? about.stack}"`;
  const block = (id: string): string => `"${own(board.blocks, id)?.name ?? id}"`;
  if ("block" in about) return `Block ${block(about.block)}`;
  const link = own(board.links, about.link);
  return link === undefined ? `Link "${about.link}"` : `Link from ${block(link.from)} to ${block(link.to)}`;
}

/**
 * Whether the notification is core's request to reload the page, whose toast
 * offers a button that reloads it.
 * Core raises it where R runs other versions of packages than the page loaded.
 * A module's notification is never one, whatever its code.
 */
export function isReload(notification: Notification): boolean {
  return notification.source.kind === "core" && notification.source.code === "page_reload_needed";
}
