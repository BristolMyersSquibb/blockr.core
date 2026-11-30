import type { ReactElement } from "react";
import type { RegistryId } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";
export interface BlockMarkProps {
    readonly core: Pick<CoreApi, "blockRegistry">;
    readonly registryId: RegistryId;
    readonly size: 16 | 20 | 24 | 32;
    readonly tooltip?: boolean;
    readonly className?: string;
}
export declare function BlockMark({ core, registryId, size, tooltip, className }: BlockMarkProps): ReactElement;
export declare function categoryVariable(category: string): string;
