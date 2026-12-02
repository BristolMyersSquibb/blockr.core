/**
 * The UI of the CSV block: a text field for the field separator and one for
 * the quoting characters, which utils::read.table() takes.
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

function CsvBlock({ host }: ModuleProps<BlockHost<State>>): ReactElement {
  return (
    <FormLayout>
      <TextField bound={useValue(host, "sep")} label="Field separator" spellCheck="false" />
      <TextField bound={useValue(host, "quote")} label="Quoting characters" spellCheck="false" />
    </FormLayout>
  );
}

/** The UI module, which core mounts for each CSV block. */
export default reactModule(CsvBlock);
