/**
 * The UI of the dataset block: a select of the data frames that the block's
 * package ships, which the request datasets gives.
 * While the request asks again, as after the package changed,
 * and after an ask failed, the data frames may be those of another package,
 * so the select marks no dataset.
 * The guide to the UI modules of block classes and board options shows what
 * core's block UIs draw, what they ask R for and how core tests them
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html).
 * @module
 */

import type { ReactElement } from "react";
import { ComboBox, ComboBoxItem, FormLayout } from "@blockr/ui";
import { strings } from "../../binding/index.ts";
import { matchesSearch } from "../../internal/index.ts";
import { reactModule, useRequest, useValue } from "../../react/index.ts";
import type { ModuleProps } from "../../react/index.ts";
import type { BlockHost } from "../../types/hosts.ts";
import type { State } from "./state.ts";

/**
 * The major of core's JS API that the module was built against, which core
 * checks as it loads the module.
 */
export const api = 1;

function DatasetBlock({ host }: ModuleProps<BlockHost<State>>): ReactElement {
  // The request reads the state arg package, which the host sends from the
  // block's state, so it is asked again where package changes.
  const pkg = useValue(host, "package").value;
  const datasets = useRequest(host, "datasets", { reads: pkg ?? null });
  return (
    <FormLayout>
      <ComboBox
        bound={useValue(host, "dataset")}
        label="Dataset"
        placeholder="Choose a dataset"
        defaultItems={strings(datasets.answer).map((id) => ({ id }))}
        defaultFilter={(text, query) => matchesSearch(query, [text])}
        outdated={datasets.loading || datasets.error !== null}
      >
        {(item) => <ComboBoxItem id={item.id}>{item.id}</ComboBoxItem>}
      </ComboBox>
    </FormLayout>
  );
}

/** The UI module, which core mounts for each dataset block. */
export default reactModule(DatasetBlock);
