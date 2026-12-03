import type { Scheduler } from "../scheduler/index.ts";
import type { Store } from "../store/index.ts";
import type { PluginClassId } from "../types/board.ts";
import type { RequestOpts } from "../types/core-api.ts";
import type { Json } from "../types/json.ts";
import type { Replied } from "../internal/index.ts";
export interface PluginRequestDeps {
    readonly plugins: ReadonlyMap<PluginClassId, unknown>;
    readonly store: Pick<Store, "hasBoard">;
    readonly scheduler: Pick<Scheduler, "evaluate" | "request" | "status">;
    readonly replied: Replied;
}
export declare function pluginRequest(deps: PluginRequestDeps, named: PluginClassId, name: string, args: Readonly<Record<string, Json>>, opts: RequestOpts): Promise<Json | Blob>;
