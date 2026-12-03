// srcts/internal/index.ts
import { asError, asLogical, asNumber, errorMessage, isObject, jsonEqual, listing, own } from "@blockr/core/util";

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
    return core.notifications.notify(plugin, {
      severity: "error",
      code: "board_save_failed",
      message: `The board did not save: ${failure.message}`
    });
  }
}
async function openBoard(core, plugin, doc) {
  let text;
  try {
    text = await pickFile(doc);
  } catch (error) {
    core.notifications.notify(plugin, { severity: "error", code: "board_open_failed", message: errorMessage(error) });
    return;
  }
  if (text !== null) await core.store.open(text);
}
function fileName(board, now = /* @__PURE__ */ new Date()) {
  const two = (n) => String(n).padStart(2, "0");
  const date = `${String(now.getFullYear())}-${two(now.getMonth() + 1)}-${two(now.getDate())}`;
  const time = `${two(now.getHours())}-${two(now.getMinutes())}-${two(now.getSeconds())}`;
  return `${board.id}_${date}_${time}.json`;
}
function download(text, name, doc = document) {
  const url = URL.createObjectURL(new Blob([text], { type: "application/json" }));
  const link = doc.createElement("a");
  link.href = url;
  link.download = name;
  link.hidden = true;
  doc.body.append(link);
  link.click();
  link.remove();
  setTimeout(() => {
    URL.revokeObjectURL(url);
  }, 0);
}
function pickFile(doc = document) {
  return new Promise((resolve, reject) => {
    const input = doc.createElement("input");
    input.type = "file";
    input.accept = ".json,application/json";
    input.hidden = true;
    input.addEventListener(
      "change",
      () => {
        const file = input.files?.[0];
        input.remove();
        if (file === void 0) resolve(null);
        else file.text().then(resolve, reject);
      },
      { once: true }
    );
    input.addEventListener(
      "cancel",
      () => {
        input.remove();
        resolve(null);
      },
      { once: true }
    );
    doc.body.append(input);
    input.click();
  });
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
