/**
 * The module of core's board option n_rows, the rows of a table output's
 * page, which core lists in R with the board option's id.
 * Its default export is the board option without its id.
 * The guide to the UI modules of block classes and board options follows
 * core's board options from their definitions to the page
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html).
 * @module
 */

import { nRows } from "../../options/index.ts";

/**
 * The major of core's JS API that the module was built against, which core
 * checks as it loads the module.
 */
export const api = 1;

/** The board option without its id, as `Option` has it. */
export default nRows;
