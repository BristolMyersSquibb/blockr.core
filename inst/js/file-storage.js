// srcts/internal/index.ts
import {
  asError,
  asLogical,
  asNumber,
  download,
  errorMessage,
  fileName,
  isObject,
  jsonEqual,
  listing,
  own,
  pickFile
} from "@blockr/core/util";

// srcts/storage/storage.ts
var nothing = () => void 0;
function coreStorage(doc) {
  let withdraw = nothing;
  return {
    controls({ core, plugin }) {
      const save = {
        kind: "button",
        id: "save",
        label: "Save",
        run: () => {
          withdraw();
          withdraw = saveBoard(core, plugin, doc ?? document);
          return Promise.resolve();
        }
      };
      const open = {
        kind: "button",
        id: "open",
        label: "Open",
        run: () => openBoard(core, plugin, doc ?? document)
      };
      return core.lock.load ? [save] : [save, open];
    }
  };
}
function saveBoard(core, plugin, doc) {
  try {
    download(core.store.save(), fileName(core.store.board()), doc);
    return nothing;
  } catch (error) {
    const failure = asError(error);
    core.log("blockr.core").error(failure);
    return core.notifications.notify(plugin, { severity: "error", code: "board_save_failed", message: failure.message });
  }
}
async function openBoard(core, plugin, doc) {
  let text;
  try {
    text = await pickFile(doc);
  } catch (error) {
    const failure = asError(error);
    core.log("blockr.core").error(failure);
    core.notifications.notify(plugin, { severity: "error", code: "board_open_failed", message: failure.message });
    return;
  }
  if (text !== null) await core.store.open(text);
}

// srcts/modules/file-storage/index.ts
var api = 1;
var file_storage_default = {
  /** Its storage controls, Save and Open. */
  storage: coreStorage()
};
export {
  api,
  file_storage_default as default
};
