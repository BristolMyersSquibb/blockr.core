import type { BoardActions, Place, ShowDialog, ShowMenu } from "../actions/index.ts";
import type { Commands } from "../commands/index.ts";
import type { Loader, Measure, UserPicks } from "../mount/index.ts";
import type { Lock, OptionEntry, PluginEntry } from "../protocol/index.ts";
import type { Scheduler } from "../scheduler/index.ts";
import type { Store } from "../store/index.ts";
import type { OptionId, PluginClassId } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";
import type { Json } from "../types/json.ts";
import type { BlockrOptions } from "./blockr-options.ts";
import type { Holder } from "./notifications.ts";
import type { RunningPlugins } from "./plugins.ts";
export interface CoreParts {
    readonly store: Store;
    readonly commands: Commands;
    readonly boardActions: BoardActions;
    readonly showMenu: ShowMenu;
    readonly showDialog: ShowDialog;
    readonly advanced?: () => Place | undefined;
    readonly scheduler: Scheduler;
    readonly loader: Loader;
    readonly blockrOptions: BlockrOptions;
    readonly randId?: Json | undefined;
    readonly lock: Lock;
    readonly plugins: ReadonlyMap<PluginClassId, PluginEntry>;
    readonly loading?: PluginClassId;
    readonly options: Readonly<Record<OptionId, OptionEntry>>;
    readonly notifications: Holder;
    readonly measure?: Measure;
    readonly page?: HTMLElement;
    readonly signal?: AbortSignal;
    readonly show: (object: ShownObject) => Promise<void>;
    readonly userPicks?: UserPicks;
}
type ShownObject = Parameters<CoreApi["show"]>[0];
export interface Core {
    readonly api: CoreApi;
    readonly plugins: Pick<RunningPlugins, "frontend" | "start">;
}
export declare function createCore(parts: CoreParts): Core;
export {};
