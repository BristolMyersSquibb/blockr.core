/**
 * The UI of the row-bind block, which draws nothing,
 * since the block has no state args.
 * The guide to the UI modules of block classes and board options shows what
 * core's block UIs draw, what they ask R for and how core tests them
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html).
 * @module
 */

import type { BlockModule } from "../../types/hosts.ts";
import type { State } from "./state.ts";

/**
 * The major of core's JS API that the module was built against, which core
 * checks as it loads the module.
 */
export const api = 1;

/** The UI module, which core mounts for each row-bind block. */
const module: BlockModule<State> = {
  render: () => undefined,
};

export default module;
