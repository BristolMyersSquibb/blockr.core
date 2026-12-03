// The storage of core's own storage plugin, as Storage has it
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#storage):
// two buttons, as today's `preserve_board` plugin gives Import and Export.
// Save has the browser download the board's file. Open opens the board in a
// file that the user picks, and the storage leaves it out under the load lock,
// which fixes the app to its opening board.
// The plugin's class, file_storage_plugin of blockr.core, keeps no state and has
// no `ui`, since a frontend draws its controls, and an app runs it unless
// another of its plugins is a storage plugin.
// The store writes the text of the board's file and opens such a text, so core
// only moves the text between the page and the user's disk.
// Where Save fails, or Open cannot read the file, the plugin tells the user why
// through a notification of its own. Where the store refuses the board in the
// file, core tells the user why, and Open rejects, which a frontend logs.

import type { Storage, StorageControl } from "../store/index.ts";
import type { Board, PluginClassId } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";
import { asError, errorMessage } from "../internal/index.ts";

const nothing = (): void => undefined;

// The storage of core's own storage plugin. Its buttons reach for the document
// given, or else for the page's, only as they run.
export function coreStorage(doc?: Document): Storage {
  // Withdraws the notification of the last Save that failed. Each Save runs it
  // first, so that a Save that works leaves no notification, and a Save that
  // fails again raises it anew.
  let withdraw = nothing;
  return {
    controls({ core, plugin }) {
      const save: StorageControl = {
        kind: "button",
        id: "save",
        label: "Save",
        run: () => {
          withdraw();
          withdraw = saveBoard(core, plugin, doc ?? document);
          return Promise.resolve();
        },
      };
      const open: StorageControl = {
        kind: "button",
        id: "open",
        label: "Open",
        run: () => openBoard(core, plugin, doc ?? document),
      };
      return core.lock.load ? [save] : [save, open];
    },
  };
}

// Has the browser download the board's file, named by the board's id and the
// time.
// Where the store cannot write the board's text, or the browser cannot start
// the download, no file downloads. The plugin of the class `plugin` then tells
// the user why through a notification: an error of the code
// `board_save_failed`, which concerns the plugin. It also logs the failure at
// error, with its stack, as core logs every failure that it catches.
// It returns what withdraws the notification. Where the board saved, what it
// returns does nothing.
function saveBoard(core: Pick<CoreApi, "store" | "notifications" | "log">, plugin: PluginClassId, doc: Document): () => void {
  try {
    download(core.store.save(), fileName(core.store.board()), doc);
    return nothing;
  } catch (error) {
    const failure = asError(error);
    core.log("blockr.core").error(failure);
    return core.notifications.notify(plugin, {
      severity: "error",
      code: "board_save_failed",
      message: `The board did not save: ${failure.message}`,
    });
  }
}

// Asks the user for a file, and opens the board that it holds, while nothing
// opens where the user picks none. It asks before it awaits anything, since a
// browser shows its file picker only within the user's click or key press.
// Core starts again for the board that opens, so what the store's open()
// resolves with goes unread here: core names what the store dropped in a note
// to the frontend that draws the board.
// Where the file cannot be read, the board stays as it was, and the plugin of
// the class `plugin` tells the user why through a notification: an error of
// the code `board_open_failed`, the name core gives a board that fails to
// open, which concerns the plugin. Where the store refuses the board in the
// file, the board stays as it was too. Core then tells the user why itself,
// and Open rejects with the reason.
async function openBoard(core: Pick<CoreApi, "store" | "notifications">, plugin: PluginClassId, doc: Document): Promise<void> {
  let text: string | null;
  try {
    text = await pickFile(doc);
  } catch (error) {
    core.notifications.notify(plugin, { severity: "error", code: "board_open_failed", message: errorMessage(error) });
    return;
  }
  if (text !== null) await core.store.open(text);
}

// The name of the board's file, as today's: the board's id and the local time
// it was saved, as "brisk_otter_2026-11-06_14-03-09.json".
export function fileName(board: Pick<Board, "id">, now: Date = new Date()): string {
  const two = (n: number) => String(n).padStart(2, "0");
  const date = `${String(now.getFullYear())}-${two(now.getMonth() + 1)}-${two(now.getDate())}`;
  const time = `${two(now.getHours())}-${two(now.getMinutes())}-${two(now.getSeconds())}`;
  return `${board.id}_${date}_${time}.json`;
}

// Has the browser download the text as a JSON file of the name given.
export function download(text: string, name: string, doc: Document = document): void {
  const url = URL.createObjectURL(new Blob([text], { type: "application/json" }));
  const link = doc.createElement("a");
  link.href = url;
  link.download = name;
  link.hidden = true;
  doc.body.append(link);
  link.click();
  link.remove();
  // The download has started once click() returns.
  setTimeout(() => {
    URL.revokeObjectURL(url);
  }, 0);
}

// Asks the user for a JSON file, and resolves with its text, or with null
// where the user picks none. Open calls it as it runs, within the user's click
// or key press, since the browser shows the picker only then.
export function pickFile(doc: Document = document): Promise<string | null> {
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
        if (file === undefined) resolve(null);
        else file.text().then(resolve, reject);
      },
      { once: true },
    );
    input.addEventListener(
      "cancel",
      () => {
        input.remove();
        resolve(null);
      },
      { once: true },
    );
    doc.body.append(input);
    input.click();
  });
}
