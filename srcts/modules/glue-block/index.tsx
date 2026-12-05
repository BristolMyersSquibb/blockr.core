/**
 * The UI of the glue block: a text area for the text that glue::glue() fills
 * in, which refers to each input by the name of its link.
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

function GlueBlock({ host }: ModuleProps<BlockHost<State>>): ReactElement {
  return (
    <FormLayout>
      <TextField bound={useValue(host, "text")} label="Text" placeholder="{nrow(data)} rows" lines={4} spellCheck="false" />
    </FormLayout>
  );
}

/** The UI module, which core mounts for each glue block. */
export default reactModule(GlueBlock);
