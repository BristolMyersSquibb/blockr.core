/**
 * The UI of the fixed block, which draws nothing:
 * an app script gives the block the code it applies,
 * since no UI sets the code a block runs.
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

/** The UI module, which core mounts for each fixed block. */
const module: BlockModule<State> = {
  render: () => undefined,
};

export default module;
