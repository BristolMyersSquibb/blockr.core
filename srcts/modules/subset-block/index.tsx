/**
 * The UI of the subset block: a text field for each of its R expressions,
 * one that selects rows and one that selects columns, which the browser does
 * not check the spelling of.
 * The guide to the UI modules of block classes and board options shows what
 * core's block UIs draw, what they ask R for and how core tests them
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html).
 * @module
 */

import type { ReactElement } from "react";
import { FormLayout, TextField } from "@blockr/ui";
import { reactModule, useValue } from "../../react/index.ts";
import type { ModuleProps } from "../../react/index.ts";
import type { BlockHost } from "../../types/hosts.ts";
import type { State } from "./state.ts";

/**
 * The major of core's JS API that the module was built against, which core
 * checks as it loads the module.
 */
export const api = 1;

function SubsetBlock({ host }: ModuleProps<BlockHost<State>>): ReactElement {
  return (
    <FormLayout>
      <TextField bound={useValue(host, "subset")} label="Subset" placeholder="Enter a row subsetting expression." spellCheck="false" />
      <TextField bound={useValue(host, "select")} label="Select" placeholder="Enter a column selection expression." spellCheck="false" />
    </FormLayout>
  );
}

/** The UI module, which core mounts for each subset block. */
export default reactModule(SubsetBlock);
