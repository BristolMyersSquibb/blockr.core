/**
 * The module of core's storage plugin, of the plugin class
 * file_storage_plugin of blockr.core, whose default export is the class without
 * its id: its buttons save a board as a download and open an upload, as
 * Storage has it
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#storage).
 * An app runs it unless another of its plugins is a storage plugin. It keeps
 * no state, so the board holds nothing for it, and it names no board to open as
 * the page starts.
 * The guide Storage follows its buttons Save and Open, from the click until
 * the download, or until the board has opened
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.html).
 * @module
 */

// Its buttons reach for the page's document only as they run.

import { coreStorage } from "../../storage/index.ts";
import type { PluginClass } from "../../store/index.ts";

/**
 * The major of core's JS API that the module was built against, which core
 * checks as it loads the module.
 */
export const api = 1;

/** The plugin class without its id, with its `storage`. */
export default {
  /** Its storage controls, Save and Open. */
  storage: coreStorage(),
} satisfies Omit<PluginClass, "id">;
