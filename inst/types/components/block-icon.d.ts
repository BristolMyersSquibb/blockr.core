import type { ReactElement } from "react";
import type { RegistryId } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";
/** What BlockIcon takes. */
export interface BlockIconProps {
    /**
     * What the block icon reads of CoreApi: the block registry, which holds the
     * class.
     */
    readonly core: Pick<CoreApi, "blockRegistry">;
    /** The registry id of the class, as a block's registry_id gives it. */
    readonly registryId: RegistryId;
    /** The side of the block icon, in pixels. */
    readonly size: 16 | 20 | 24 | 32;
    /** Whether the block icon names the class in a tooltip. */
    readonly tooltip?: boolean;
    /** Classes of the plugin's, such as those that place the block icon. */
    readonly className?: string;
}
/**
 * The block icon, which core offers every plugin that draws a block or a list
 * of block classes, so that each draws a class's block icon alike, as core's
 * basic frontend, the dock's cards and the DAG's nodes do
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#the-block-icon-and-the-status-dot).
 * The plugin places the block icon.
 * - The block icon is a square in the colour of the class's category, with the
 *   class's icon in that colour on a tint of it at 18%.
 *   The class's entry in the block registry holds the icon as SVG markup,
 *   which R makes with bsicons, and which the block icon draws as it is, since
 *   the registry is the app's own.
 *   The tint is translucent, so the square sits at 18% on whatever is under
 *   it.
 * - It comes in the sizes of the design system: 32px in a card's header, 24px
 *   in a row of a list, 20px in a compact header and 16px in a tab.
 *   The class's icon is half the square plus 2px, and the corners round by a
 *   quarter of the square, as blockr.ui's block_mark() drew them on main
 *   (https://github.com/BristolMyersSquibb/blockr.ui/blob/e14e8310481e98b156871bf96669b41cb88c8435/R/block-mark.R#L1-L7).
 * - The colour of a category is core's, the same under every theme and in
 *   both modes. R writes it into the page's head as a CSS variable, as
 *   `--bc-color-category-input`, from the blockr option category_colors
 *   (R/utils-serve.R).
 *   A category that has no variable takes the colour of uncategorized, as one
 *   outside suggested_categories() does unless category_colors names it.
 * - A class that the registry lacks takes the colour of uncategorized, and no
 *   icon.
 * - With `tooltip`, a tooltip of blockr.ui names the class: the entry's name,
 *   with the package of its registry id after it as a badge, as
 *   "head/tail block · blockr.core", or the registry id's own id for a class
 *   that the registry lacks. A screen reader reads the same as the block
 *   icon's name.
 *   The block icon then takes the focus, as blockr.ui's Tooltip asks of the
 *   element that it names, so that the user reaches the tooltip with the
 *   keyboard too.
 *   Without it, the block icon is hidden from a screen reader, as where the
 *   class's name shows beside it.
 */
export declare function BlockIcon({ core, registryId, size, tooltip, className }: BlockIconProps): ReactElement;
export declare function categoryVariable(category: string): string;
