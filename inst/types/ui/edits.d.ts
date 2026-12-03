import type { CommandCall } from "../actions/index.ts";
import type { CommandId } from "../types/board.ts";
import type { CoreApi, Notification } from "../types/core-api.ts";
import type { Json } from "../types/json.ts";
export type Done = (batch: readonly CommandCall[], opts: {
    notifier(): void;
}) => Promise<void>;
export interface Edits {
    readonly refusal: Refused | null;
    run(title: string, id: CommandId, args?: Json): Promise<boolean>;
    run(title: string, batch: readonly CommandCall[], done?: Done): Promise<boolean>;
    clear(): void;
}
export interface Refused {
    readonly title: string;
    readonly reasons: readonly string[];
}
export declare function useEdits(core: Pick<CoreApi, "commands">): Edits;
export declare function notifiedReasons(notifications: readonly Pick<Notification, "message">[]): readonly string[];
