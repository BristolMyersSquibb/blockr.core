import type { Block, BlockId, Link, LinkId, OptionId, PluginClassId, Stack, StackId } from "../types/board.ts";
import type { Json } from "../types/json.ts";
export type Origin = string | PluginClassId;
export declare function isOrigin(x: unknown): x is Origin;
export declare function originOf<T extends Origin | undefined>(given: T): T;
export interface Delta {
    readonly blocks?: {
        readonly add?: Readonly<Record<BlockId, Block>>;
        readonly mod?: Readonly<Record<BlockId, BlockMod>>;
        readonly rm?: readonly BlockId[];
    };
    readonly links?: {
        readonly add?: Readonly<Record<LinkId, Link>>;
        readonly mod?: Readonly<Record<LinkId, Partial<Link>>>;
        readonly rm?: readonly LinkId[];
        readonly before?: Readonly<Record<LinkId, LinkId | null>>;
    };
    readonly stacks?: {
        readonly add?: Readonly<Record<StackId, Stack>>;
        readonly mod?: Readonly<Record<StackId, Partial<Stack>>>;
        readonly rm?: readonly StackId[];
    };
    readonly options?: Values;
    readonly name?: string;
    readonly patches?: readonly Patch[];
    readonly undo?: false;
}
export declare function isDeltas(delta: Delta | readonly Delta[]): delta is readonly Delta[];
export interface Values {
    readonly set?: readonly OptionValue[];
    readonly unset?: readonly OptionId[];
}
export interface OptionValue {
    readonly id: OptionId;
    readonly value: Json;
}
export interface BlockMod {
    readonly edit?: number;
    readonly state?: Readonly<Record<string, Json>>;
    readonly unset?: readonly string[];
    readonly name?: string;
    readonly locked?: boolean | null;
}
export interface Patch {
    readonly op: "add" | "remove" | "replace";
    readonly path: string;
    readonly value?: Json;
    readonly edit?: number;
}
