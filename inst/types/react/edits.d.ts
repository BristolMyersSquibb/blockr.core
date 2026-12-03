import type { CommandCall } from "../actions/index.ts";
import type { CommandId } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";
import type { Json } from "../types/json.ts";
/**
 * Runs the command with the args as an edit of the user, through CoreApi, and
 * resolves whether it ran. Where the store or the command registry refuses it,
 * core tells the user why.
 */
export declare function runCommand(core: Pick<CoreApi, "commands">, id: CommandId, args?: Json): Promise<boolean>;
/**
 * Runs the commands of the batch in order, as one edit of the user, and
 * resolves whether they ran.
 */
export declare function runCommand(core: Pick<CoreApi, "commands">, batch: readonly CommandCall[]): Promise<boolean>;
