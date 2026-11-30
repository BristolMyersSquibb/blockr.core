// The mark of a block class, which core offers every plugin that draws a block
// or a list of block classes, so that each draws a class's mark alike, as core's
// basic frontend, the dock's cards and the DAG's nodes do
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#the-blocks-mark-and-the-status-dot).
// The plugin places the mark.
// - The mark is a square in the colour of the class's category, with the
//   class's icon in that colour on a tint of it at 18%.
//   The class's entry in the block registry holds the icon as SVG markup,
//   which R makes with bsicons, and which the mark draws as it is, since the
//   registry is the app's own.
//   The tint is translucent, so the mark sits at 18% on whatever is under it.
// - It comes in the sizes of the design system: 32px in a card's header, 24px
//   in a row of a list, 20px in a compact header and 16px in a tab.
//   The icon is half the mark plus 2px, and the corners round by a quarter of
//   the mark, as blockr.ui's block_mark() drew them on main
//   (https://github.com/BristolMyersSquibb/blockr.ui/blob/e14e8310481e98b156871bf96669b41cb88c8435/R/block-mark.R#L1-L7).
// - The colour of a category is core's, the same under every theme and in
//   both modes. R writes it into the page's head as a CSS variable, as
//   --bc-color-category-input, from the blockr option category_colors
//   (R/utils-serve.R).
//   A category that has no variable takes the colour of uncategorized, as one
//   outside suggested_categories() does unless category_colors names it.
// - A class that the registry lacks takes the colour of uncategorized, and no
//   icon.
// - With `tooltip`, a tooltip of blockr.ui names the class: the entry's name,
//   with the package of its registry id after it as a badge, as
//   "head/tail block · blockr.core", or the registry id's own id for a class
//   that the registry lacks. A screen reader reads the same as the mark's name.
//   The mark then takes the focus, as blockr.ui's Tooltip asks of the element
//   that it names, so that the user reaches the tooltip with the keyboard too.
//   Without it, the mark is hidden from a screen reader, as where the class's
//   name shows beside it.

import type { ReactElement } from "react";
import { Focusable, Tooltip, TooltipTrigger } from "@blockr/ui";
import type { RegistryId } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";

export interface BlockMarkProps {
  readonly core: Pick<CoreApi, "blockRegistry">;
  // The registry id of the class, as a block's registry_id gives it.
  readonly registryId: RegistryId;
  // The side of the mark, in pixels.
  readonly size: 16 | 20 | 24 | 32;
  // Whether the mark names the class in a tooltip.
  readonly tooltip?: boolean;
  // Classes of the plugin's, such as those that place the mark.
  readonly className?: string;
}

export function BlockMark({ core, registryId, size, tooltip = false, className = "" }: BlockMarkProps): ReactElement {
  const entry = core.blockRegistry().get(registryId);
  const category = entry === undefined || entry.category === "" ? UNCATEGORIZED : entry.category;
  const style = { color: `var(${categoryVariable(category)}, var(${categoryVariable(UNCATEGORIZED)}))` };
  const props = {
    "data-category": category,
    "data-size": size,
    style,
    dangerouslySetInnerHTML: { __html: entry?.icon ?? "" },
  };
  if (!tooltip) return <span {...props} aria-hidden="true" className={`${MARK} ${SIZES[size]} ${className}`} />;
  const name = entry?.name ?? registryId.id;
  const pkg = registryId.package;
  return (
    <TooltipTrigger>
      <Focusable>
        <span
          {...props}
          role="img"
          aria-label={pkg === null ? name : `${name}, ${pkg}`}
          className={`${MARK} ${FOCUS} ${SIZES[size]} ${className}`}
        />
      </Focusable>
      <Tooltip>
        {name}
        {pkg === null ? null : (
          <>
            {" "}
            <span className={BADGE}>{pkg}</span>
          </>
        )}
      </Tooltip>
    </TooltipTrigger>
  );
}

// The category of a class that gives none, as R's registry names it.
const UNCATEGORIZED = "uncategorized";

// The CSS variable that holds the colour of category `category`, as R writes it
// into the page's head: --bc-color-category- and the category, in which every
// character but an ASCII letter, a digit, "-" and "_" is escaped by its code
// point, as "\20 " for a space, since a category may hold any character.
// R escapes a category in the same way (category_variable() in
// R/utils-serve.R), so that both name one variable.
export function categoryVariable(category: string): string {
  let name = "";
  for (const char of category) {
    name += /^[A-Za-z0-9_-]$/.test(char) ? char : `\\${(char.codePointAt(0) ?? 0).toString(16)} `;
  }
  return `--bc-color-category-${name}`;
}

// What every mark takes: a square that centres its icon, at 1em, which the
// mark's size of text sizes, on the tint of the category's colour at 18%.
const MARK = "bc:inline-flex bc:shrink-0 bc:items-center bc:justify-center bc:bg-current/18 bc:*:size-[1em]";

// The outline of a mark that takes the focus, as it shows while the focus is
// on the mark from the keyboard.
const FOCUS = "bc:outline-none bc:focus-visible:outline-2 bc:focus-visible:outline-offset-2 bc:focus-visible:outline-ring";

// The side, the radius of the corners and the size of the icon of each size of
// mark: the radius a quarter of the side, and the icon half the side plus 2px.
const SIZES: Readonly<Record<BlockMarkProps["size"], string>> = {
  16: "bc:size-[16px] bc:rounded-[4px] bc:text-[10px]",
  20: "bc:size-[20px] bc:rounded-[5px] bc:text-[12px]",
  24: "bc:size-[24px] bc:rounded-[6px] bc:text-[14px]",
  32: "bc:size-[32px] bc:rounded-[8px] bc:text-[18px]",
};

// The badge of the package in the tooltip, in neutral colours, after a space,
// so that the tooltip's text reads as two words.
const BADGE = "bc:ml-1 bc:rounded-sm bc:bg-muted bc:px-1 bc:text-muted-foreground";
