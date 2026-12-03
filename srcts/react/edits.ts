// How a UI makes an edit of the user: it runs one of the commands that the
// command registry holds, or a batch of them, through CoreApi, as one step of
// the user, so that undo takes back each one.
// Where the store or the command registry refuses the edit, core tells the
// user why, as a notification of the code `board_edit_failed`, which the
// frontend draws as it draws every notification. So the UI only learns
// whether the edit ran, as a control that takes the focus back once it has.

import type { CommandCall } from "../actions/index.ts";
import type { CommandId } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";
import type { Json } from "../types/json.ts";

/**
 * Runs the command with the args as an edit of the user, through CoreApi, and
 * resolves whether it ran. Where the store or the command registry refuses it,
 * core tells the user why.
 */
export function runCommand(core: Pick<CoreApi, "commands">, id: CommandId, args?: Json): Promise<boolean>;
/**
 * Runs the commands of the batch in order, as one edit of the user, and
 * resolves whether they ran.
 */
export function runCommand(core: Pick<CoreApi, "commands">, batch: readonly CommandCall[]): Promise<boolean>;
export function runCommand(core: Pick<CoreApi, "commands">, target: CommandId | readonly CommandCall[], args?: Json): Promise<boolean> {
  const running = isBatch(target) ? core.commands.run(target) : core.commands.run(target, args);
  return running.then(
    () => true,
    () => false,
  );
}

// A batch, beside a command alone by its id, which Array.isArray() does not
// tell apart for TypeScript, since it does not narrow a readonly array.
function isBatch(target: CommandId | readonly CommandCall[]): target is readonly CommandCall[] {
  return Array.isArray(target);
}
