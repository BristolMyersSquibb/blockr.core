// The dialog that sets the board options that the board holds.
// Core mounts the UI of each with mountOption(). The dialog groups them by the
// category that each definition gives, in the order in which core registered
// them, and draws a line between each two categories, so that the heading of a
// category reads as the start of its group rather than the end of the one
// above.
// It takes each board option's id from core's registrations, since the frontend
// bundles no table of ids of its own (../../util/interned.ts).
// The board holds a board option once something sets one, as where core's
// basic frontend requires it or a mounted module names it.

import { useCallback } from "react";
import type { ReactElement } from "react";
import { Mounted } from "../../card/index.ts";
import { useBoard } from "../../react/index.ts";
import type { OptionId } from "../../types/board.ts";
import { classes } from "../../ui/index.ts";
import { idNumber, nestedValue } from "../../util/index.ts";
import { useFrontEnd } from "./context.ts";
import { Dialog } from "./ui.tsx";

export function OptionsDialog({ onClose }: { onClose: () => void }): ReactElement {
  const { core } = useFrontEnd();
  const board = useBoard(core);
  const registered = core.options.registered();

  const categories = new Map<string, OptionId[]>();
  for (const [id, def] of registered) {
    if (nestedValue(board.options, id) === undefined) continue;
    categories.set(def.category, [...(categories.get(def.category) ?? []), id]);
  }

  return (
    <Dialog title="Board options" onClose={onClose}>
      {categories.size === 0 ? (
        <p className={classes.hint}>The board holds no board options.</p>
      ) : (
        <div className="bc:grid bc:divide-y bc:divide-border">
          {[...categories].map(([category, ids]) => (
            <section key={category} aria-label={category} className="bc:grid bc:gap-2 bc:py-4 bc:first:pt-0 bc:last:pb-0">
              <h3 className="bc:m-0 bc:text-xs bc:font-semibold bc:uppercase bc:tracking-wide bc:text-muted-foreground">{category}</h3>
              {ids.map((id) => (
                <OptionUi key={idNumber(id)} id={id} />
              ))}
            </section>
          ))}
        </div>
      )}
    </Dialog>
  );
}

function OptionUi({ id }: { id: OptionId }): ReactElement {
  const { core } = useFrontEnd();
  const mount = useCallback((el: HTMLElement) => core.mountOption(el, id), [core, id]);
  return <Mounted mount={mount} />;
}
