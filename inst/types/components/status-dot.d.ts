import type { ReactElement } from "react";
import type { BlockStatus, Scheduler, Status } from "../scheduler/index.ts";
import type { BlockId } from "../types/board.ts";
import type { CoreApi, Notification } from "../types/core-api.ts";
export interface StatusDotProps {
    readonly core: {
        readonly scheduler: Pick<Scheduler, "status" | "subscribe">;
        readonly notifications: Pick<CoreApi["notifications"], "get" | "subscribe">;
    };
    readonly block: BlockId;
    readonly className?: string;
}
export declare function StatusDot({ core, block, className }: StatusDotProps): ReactElement | null;
export declare function statusDot(status: BlockStatus | undefined, notifications: readonly Notification[]): Dot | null;
export interface Dot {
    readonly status: Status;
    readonly ring: boolean;
    readonly tone: string;
    readonly tooltip: string;
}
