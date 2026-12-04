// A block's card and a stack's group, as core's basic frontend draws them
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#cores-basic-frontend).
//
// A card shows these, top to bottom:
// - The block icon, 32px, with the block's status dot on its lower right
//   corner, both of which core offers every plugin that draws a block
//   (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#the-block-icon-and-the-status-dot),
//   the block's name and its class, and a button that opens the block's menu
//   of board actions, which core draws
//   (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#the-menus-of-board-objects).
//   The class's name shows beside the block icon, so the block icon names
//   the class in no tooltip of its own.
//   The menu offers core's Append block, Prepend block, Rename, Copy block ID
//   and Remove block, and the board actions of other packages on a block.
//   Core shows an advanced action that the menu opens, such as the block
//   picker, in its dialog, since the frontend gives no place of its own.
// - The block's UI and its output, which core mounts, and in whose elements
//   core draws nothing of its own, not even where they fail.
// - The footer, the last line of the output's box, which shows a ready
//   block's summary.
// - Below the box, the pills: one for each severity of the notifications
//   about the block, whoever raised them, as the conditions of R's reply,
//   what failed of the block's UI module, its output and its requests, and
//   what its modules raise.
//   The pill of the messages also counts the reason of an invalid or a
//   waiting block.
// - The banners of the pills that are open.
// The footer, the pills and the banners are those of srcts/card, which the
// card of a block that serve() serves alone draws as well.
//
// Core keeps drawing a block's last output whatever the block's status. So
// the card greys the output out while the block is not ready.
// It greys out the output alone, and not the pills, so that they keep the
// colours of their severities.
// Core asks R for an output only once the block reads ready, the output's
// element measures more than 0 by 0 and the card is on screen, and R draws a
// plot at that size.
// So the card gives the output a height of its own from the first time the
// block reads ready on, which the user may drag to another.
// A card whose output waits until the card is on screen takes the same room,
// so that nothing on the page moves as the output draws.
// Before then there is nothing to draw, and the card of a block that fails or
// reads invalid at once shows the pills and the banners alone, as that of a
// waiting block does.
// The box then has no footer either, since a block that never read ready has
// no summary.
// The handle sits at the end of the footer, clear of the output's own
// controls.
// The card always shows the block's UI and its output, with no toggles to
// hide them, which a frontend built on core's may add.
// The card gives its block focus as the user moves into it, by a click or by
// moving the keyboard's focus into it, so that a plugin such as the assistant
// knows which block the user is looking at. Hovering over the card does not.
// Under the board lock, the card draws no control for what the lock fixes. Its
// menu offers only the board actions that the lock leaves, such as Copy block
// ID, and it mounts the UI only of a block that the board lock leaves open, as
// the store's locked() says. The card draws the menu's button only where a
// board action applies to the block.

import { memo, useCallback, useLayoutEffect, useRef, useSyncExternalStore } from "react";
import type { ReactElement, ReactNode } from "react";
import { Disclosure, DisclosureHeader, DisclosurePanel } from "@blockr/ui";
import { Banners, Footer, Mounted, Pills, useFooter, useSized } from "../../card/index.ts";
import { BlockIcon, StatusDot } from "../../components/index.ts";
import { useNotified, useStatus } from "../../react/index.ts";
import type { Block, BlockId, Stack, StackId } from "../../types/board.ts";
import { ActionsButton, classes } from "../../ui/index.ts";
import { idText } from "../../internal/index.ts";
import { useFrontEnd } from "./context.ts";

export interface CardProps {
  readonly id: BlockId;
  readonly block: Block;
}

export const BlockCard = memo(function BlockCard({ id, block }: CardProps): ReactElement {
  const front = useFrontEnd();
  const { core, inView } = front;
  const status = useStatus(core, id);
  const notified = useNotified(core, { block: id });
  const footer = useFooter(status, notified);
  const sized = useSized(status);
  const ref = useRef<HTMLElement>(null);
  const actions = useRef<HTMLButtonElement>(null);

  useLayoutEffect(() => {
    const el = ref.current;
    return el === null ? undefined : inView.watch({ block: id }, el);
  }, [inView, id]);

  const mountUi = useCallback((el: HTMLElement) => core.mountBlock(el, id), [core, id]);
  const mountOutput = useCallback((el: HTMLElement) => core.mountOutput(el, id), [core, id]);
  const focus = useCallback(() => {
    if (core.focus.get() !== id) core.focus.set(id);
  }, [core, id]);

  const inputs = !core.store.locked(id);
  const entry = core.blockRegistry().get(block.registry_id);
  const ready = status?.status === "ready";
  const offered = core.boardActions.on({ block: id }).length > 0;

  return (
    <article
      ref={ref}
      aria-label={block.name}
      className={`${classes.card} bc:grid bc:min-w-0 bc:gap-3 bc:rounded-lg bc:border bc:border-border bc:p-3`}
      onPointerDown={focus}
      onFocus={focus}
    >
      <header className="bc:flex bc:flex-wrap bc:items-center bc:gap-2">
        <span className="bc:relative bc:inline-flex bc:shrink-0">
          <BlockIcon core={core} registryId={block.registry_id} size={32} />
          <StatusDot core={core} block={id} className="bc:absolute bc:-bottom-[2px] bc:-right-[2px]" />
        </span>
        <h3 className={classes.heading}>{block.name}</h3>
        <span className="bc:text-xs bc:text-muted-foreground">{entry?.name ?? idText(block.registry_id)}</span>
        {offered ? (
          <div className="bc:ml-auto bc:flex bc:items-center bc:gap-1">
            <ActionsButton
              ref={actions}
              label={`Actions of ${block.name}`}
              onPress={() => {
                const el = actions.current;
                if (el !== null) core.boardActions.menu({ block: id }, { el, anchor: el.getBoundingClientRect() });
              }}
            />
          </div>
        ) : null}
      </header>
      {inputs ? <Mounted mount={mountUi} label="Inputs" className="bc:min-w-0" /> : null}
      {/* The output starts 416 pixels high, which fits a table output's page of
          10 rows, n_rows's default, with its pager and the footer below. */}
      <div
        className={`bc:min-w-0 ${sized ? "bc:flex bc:h-104 bc:min-h-24 bc:resize-y bc:flex-col bc:gap-2 bc:overflow-hidden" : ""}`}
      >
        <Mounted
          mount={mountOutput}
          label="Output"
          data={{ "data-ready": String(ready) }}
          className={`bc:min-w-0 bc:transition-opacity ${ready ? "" : "bc:opacity-50 bc:grayscale"} ${
            sized ? "bc:min-h-0 bc:flex-1 bc:overflow-auto" : "bc:h-0 bc:overflow-hidden"
          }`}
        />
        {sized ? <Footer {...footer} /> : null}
      </div>
      <Pills {...footer} />
      <Banners {...footer} />
    </article>
  );
});

// A stack's group, drawn in the stack's colour, or in the colour of a border
// where the stack has none. It is a Disclosure of blockr.ui, which the user
// collapses and expands by the stack's name, as a plugin's section, and it
// starts open. A collapsed group hides the cards of its blocks and leaves
// them mounted. The cards hide with the panel rather than only from sight,
// as the panel of blockr.ui's Disclosure hides what it holds, so that the
// browser counts them off screen.
export function StackGroup({ id, stack, children }: { id: StackId; stack: Stack; children: ReactNode }): ReactElement {
  const { groups } = useFrontEnd();
  const collapsed = useSyncExternalStore(groups.subscribe, () => groups.collapsed(id));
  const color = stack.color ?? undefined;
  return (
    <section
      aria-label={stack.name}
      className="bc:rounded-xl bc:border-2 bc:border-border bc:p-3"
      style={color === undefined ? undefined : { borderColor: color }}
    >
      <Disclosure
        isExpanded={!collapsed}
        onExpandedChange={(expanded) => {
          groups.collapse(id, !expanded);
        }}
      >
        <DisclosureHeader>{stack.name}</DisclosureHeader>
        <DisclosurePanel>
          <div hidden={collapsed}>
            <div className="bc:grid bc:gap-3 bc:pt-3">{children}</div>
          </div>
        </DisclosurePanel>
      </Disclosure>
    </section>
  );
}
