import type { Place, ShowDialog, ShowMenu } from "../actions/index.ts";
import type { LoaderOptions, LocalStorage, Measure } from "../mount/index.ts";
import type { Transport } from "../protocol/index.ts";
import type { PluginClassId } from "../types/board.ts";
import type { CoreApi, FrontendModule } from "../types/core-api.ts";
import type { Json } from "../types/json.ts";
import type { OtelModule } from "../log/index.ts";
export type Front = {
    readonly frontend: FrontendModule;
    readonly plugin: PluginClassId;
    readonly args: Readonly<Record<string, Json>>;
} | {
    readonly none: string;
};
export interface FrontEnds {
    readonly el?: HTMLElement;
    prepare(front: Front, signal: AbortSignal): void;
    render(core: CoreApi, signal: AbortSignal, failures: readonly string[]): Promise<void>;
    show(object: Parameters<CoreApi["show"]>[0], signal: AbortSignal): Promise<void>;
    advanced?(signal: AbortSignal): Place | undefined;
    card?(core: CoreApi, signal: AbortSignal): Promise<void> | undefined;
}
export interface Changed {
    readonly package: string;
    readonly loaded: string;
    readonly now: string;
}
export interface StartOptions {
    readonly transport: Transport;
    readonly loader?: Omit<LoaderOptions, "modules" | "changed">;
    readonly frontEnds?: FrontEnds;
    readonly alone?: boolean;
    readonly measure?: Measure;
    readonly showMenu?: ShowMenu;
    readonly showDialog?: ShowDialog;
    readonly fail?: (error: Error) => void;
    readonly otel?: () => Promise<OtelModule>;
    readonly localStorage?: LocalStorage;
}
export interface Started {
    readonly ready: Promise<CoreApi>;
    core(): CoreApi | undefined;
    stop(): void;
}
export declare function start(options: StartOptions): Started;
