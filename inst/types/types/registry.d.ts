import type { Json, JsonSchema } from "./json.ts";
import type { OutputRenderer } from "./outputs.ts";
export interface RegistryEntry {
    readonly package: string | null;
    readonly id: string;
    readonly name: string;
    readonly description: string;
    readonly url?: string;
    readonly guidance?: string;
    readonly keywords: readonly string[];
    readonly category: string;
    readonly icon: string;
    readonly inputs: readonly string[];
    readonly module: string;
    readonly css?: string;
    readonly version: number;
    readonly schema: JsonSchema;
    readonly block_name: string;
    readonly state: Readonly<Record<string, Json>>;
    readonly options?: readonly {
        readonly package: string;
        readonly id: string;
    }[];
    readonly requests: Readonly<Record<string, {
        readonly inputs: readonly string[];
        readonly state_args: readonly string[];
        readonly options: readonly {
            readonly package: string;
            readonly id: string;
        }[];
        readonly volatile?: true;
        readonly action?: true;
        readonly file?: true;
    }>>;
    readonly output_options?: readonly {
        readonly package: string;
        readonly id: string;
    }[];
    readonly renderers?: readonly OutputRenderer[];
}
