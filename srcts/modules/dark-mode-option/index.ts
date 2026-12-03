/**
 * The module of core's board option dark_mode, the board's light or dark
 * theme, which core lists in R with the board option's id.
 * Its default export is the board option without its id.
 * The guide to the UI modules of block classes and board options follows
 * core's board options from their definitions to the page
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html).
 * @module
 */

import { darkMode } from "../../options/index.ts";

/**
 * The major of core's JS API that the module was built against, which core
 * checks as it loads the module.
 */
export const api = 1;

/** The board option without its id, as `Option` has it. */
export default darkMode;
