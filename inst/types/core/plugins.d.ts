import type { Mounts } from "../mount/index.ts";
import type { PluginEntry } from "../protocol/index.ts";
import type { PluginClass, Store } from "../store/index.ts";
import type { PluginClassId } from "../types/board.ts";
import type { CoreApi, FrontendModule, Plugin, PluginModule } from "../types/core-api.ts";
import type { Raise } from "../internal/index.ts";
export type PluginArgs = Parameters<PluginModule["render"]>[0];
export interface Frontend {
    readonly frontend: FrontendModule;
    readonly plugin: PluginClassId;
    readonly added: Promise<readonly string[]>;
}
export interface RunningPlugins {
    appPlugins(): ReadonlyMap<PluginClassId, Plugin>;
    pluginClass(plugin: PluginClassId): PluginClass;
    storage(): ReturnType<CoreApi["plugins"]["storage"]>;
    mountPlugin(el: HTMLElement, plugin: PluginClassId): () => void;
    frontend(): Frontend | undefined;
    start(): Promise<void>;
}
export interface RunningDeps {
    readonly store: Store;
    readonly keepOptions: Mounts["keepOptions"];
    readonly core: () => CoreApi;
    readonly plugins: ReadonlyMap<PluginClassId, PluginEntry>;
    readonly raise: Raise;
    readonly uis: WeakMap<Element, PluginClassId>;
    readonly signal?: AbortSignal;
}
export declare function runPlugins(deps: RunningDeps): RunningPlugins;
export declare function disagreements(cls: PluginClass, entry: Pick<PluginEntry, "frontend" | "storage">): string[];
