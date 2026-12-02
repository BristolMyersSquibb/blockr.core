/**
 * Core's Edit board plugin, the module of the plugin class
 * edit_board_plugin of blockr.core, whose default export is the class without its
 * id, with the plugin's `ui`, as The Edit board plugin has it
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.15).
 * An app runs it unless its rows leave it out, and every frontend places it as
 * it places any plugin whose class has a `ui`, where core mounts it with
 * mountPlugin().
 * @module
 */

// It adds the board's blocks, links and stacks through its forms, which are
// the advanced actions of the board actions that play core's roles
// add_block_role, add_link_role and add_stack_role on the board. Those are
// core's Add block, Create link and Create stack, unless the app picks others.
// The plugin mounts each form by its role's id through mountAdvanced(), so that
// the menus offer the same forms. Each row of its tables opens the menu of its
// block, link or stack through core.boardActions.menu(), so that it offers
// every board action that applies to the object, a package's among them, and
// the bar of the selection opens the menu of the selection. Each edit runs
// commands as one step of the user, as the user submits a form or picks a row
// of a menu, so that undo takes back each one, and the plugin keeps nothing
// staged.
// Where the store or the command registry refuses an edit, the plugin says why
// close to the control that made it: below the buttons of a form, and below
// the table or the bar of the selection whose menu ran the board action,
// until the user opens one of those menus again. It takes the notifications
// through the notifier of done() or of menu(), so that core raises none.
// It keeps no state, so the board holds nothing for it.
// It works on the board through CoreApi alone, and is written in React, on the
// one copy of React that core puts on the page, in a root of its own.

import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import type { PluginClass } from "../../store/index.ts";
import type { CoreApi } from "../../types/core-api.ts";
import { EditBoard } from "./board.tsx";

/**
 * The major of core's JS API that the module was built against, which core
 * checks as it loads the module.
 */
export const api = 1;

/** The plugin class without its id, with its `ui`. */
export default {
  /**
   * The plugin's UI, which every frontend places as it places any plugin whose
   * class has a `ui`.
   */
  ui: {
    /** Draws the plugin in `el`, and returns the cleanup that unmounts it. */
    render({ el, core }: { el: HTMLElement; core: CoreApi; signal: AbortSignal }): () => void {
      const root = createRoot(el);
      flushSync(() => {
        root.render(<EditBoard core={core} />);
      });
      return () => {
        root.unmount();
      };
    },
  },
} satisfies Omit<PluginClass, "id">;
