/**
 * The UI of the static block, which draws nothing:
 * an app script gives the block its expression,
 * since no UI sets the code a block runs.
 * @module
 */

import type { BlockModule } from "../../types/hosts.ts";
import type { State } from "./state.ts";

/**
 * The major of core's JS API that the module was built against, which core
 * checks as it loads the module.
 */
export const api = 1;

/** The UI module, which core mounts for each static block. */
const module: BlockModule<State> = {
  render: () => undefined,
};

export default module;
