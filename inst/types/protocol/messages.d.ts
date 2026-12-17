import type { BlockId, JsonBoard, OptionId, PluginClassId, RegistryId, RendererId } from "../types/board.ts";
import type { Json } from "../types/json.ts";
import type { BlockOutput } from "../types/outputs.ts";
import type { RegistryEntry } from "../types/registry.ts";
export declare const PROTOCOL_VERSION = "1.0";
export type Kind = "hello" | "blockr_options" | "evaluate" | "request" | "output" | "cancel" | "forget";
export type Capability = "cancel" | "interrupt" | "progress";
export type ReplyStatus = "ok" | "error" | "cancelled" | "invalid" | "waiting" | "missing";
export type ClientMessage = Request[];
export type RMessage = (Reply | Progress)[];
export type Request = HelloRequest | BlockrOptionsRequest | EvaluateRequest | BlockClassRequest | BoardOptionRequest | PluginRequest | OutputClassRequest | RendererRequest | OutputRequest | CancelRequest | ForgetRequest;
export type Reply = HelloReply | BlockrOptionsReply | EvaluateReply | RequestReply | OutputReply | ErrorReply | CancelledReply | MissingReply;
export interface Traced {
    traceparent?: string;
}
export interface Progress {
    id: string;
    progress: {
        value?: number;
        message?: string;
    };
}
export interface HelloRequest {
    id: string;
    kind: "hello";
    protocol: string;
    capabilities: Capability[];
}
export interface HelloReply {
    id: string;
    status: "ok";
    protocol: string;
    capabilities: Capability[];
    packages: Record<string, string>;
    block_registry: RegistryEntry[];
    modules: Record<string, Record<string, {
        module: string;
        css?: string;
    }>>;
    plugins: PluginEntry[];
    frontend: Record<string, Json>;
    options: Record<string, Record<string, OptionEntry>>;
    lock: Lock;
    board: JsonBoard;
    bound?: string[];
}
export interface PluginEntry {
    package: string;
    id: string;
    name: string;
    version: number;
    options?: {
        package: string;
        id: string;
    }[];
    frontend?: true;
    storage?: true;
    module: string;
    css?: string;
}
export interface OptionEntry {
    module: string;
    css?: string;
    version: number;
}
/**
 * The locks that the app sets, each true where the app sets it: the board lock,
 * the blockr option `locked`, which fixes what a board holds but its blocks'
 * state, its board options and its plugins' state, and the load lock, the
 * blockr option `lock_load`, which fixes the app to its opening board. Each
 * block's `locked` says whether the board lock leaves the block open.
 */
export interface Lock {
    /** Whether the board lock is on. */
    board: boolean;
    /** Whether the load lock is on. */
    load: boolean;
}
export interface BlockrOptionsRequest {
    id: string;
    kind: "blockr_options";
    names: string[];
}
export interface BlockrOptionsReply {
    id: string;
    status: "ok";
    values: Record<string, Json>;
}
export interface EvaluateRequest extends Traced {
    id: string;
    kind: "evaluate";
    block: BlockId;
    revision: number;
    locked: boolean | null;
    recipe: Recipe;
    params?: Record<string, Json>;
}
export interface Recipe {
    registry_id: RegistryId;
    state: Record<string, Json>;
    inputs: RecipeInput[];
}
export interface BlockRevision {
    block: BlockId;
    revision: number;
}
export type RecipeInput = (BlockRevision & {
    input: string;
}) | {
    input: string;
    block?: never;
    revision?: never;
};
export interface EvaluateReply {
    id: string;
    status: "ok" | "error" | "invalid" | "waiting";
    block: BlockId;
    revision: number;
    summary: string | null;
    reason: string | null;
    conditions: Condition[];
    stdout: string;
    stderr: string;
}
/**
 * A condition that R raised for what the client asked of it, as R's reply
 * holds it.
 */
export interface Condition {
    /** Whether it is an error, a warning or a message. */
    severity: "error" | "warning" | "message";
    /**
     * The class vector it has in R, as ["simpleWarning", "warning", "condition"].
     */
    class: string[];
    /**
     * What raised it. A condition that R raises itself, such as for an
     * evaluation that a lock refuses, has none.
     */
    phase?: Phase;
    /** Its message, as conditionMessage() gives it in R. */
    message: string;
}
/** What raised a condition in R. */
export type Phase = "expr" | "inputs" | "block_eval" | "result_summary" | "output" | "request";
export interface BlockClassRequest extends Traced {
    id: string;
    kind: "request";
    type: "block_class";
    registry_id: RegistryId;
    block: BlockId;
    name: string;
    args: Record<string, Json>;
    reads: RecipeInput[];
    options?: Record<string, Record<string, Json>>;
    body?: Body;
    option?: never;
    output?: never;
    renderer?: never;
}
export interface BoardOptionRequest extends Traced {
    id: string;
    kind: "request";
    type: "option";
    option: OptionId;
    name: string;
    args: Record<string, Json>;
    body?: Body;
    registry_id?: never;
    output?: never;
    renderer?: never;
}
export interface PluginRequest extends Traced {
    id: string;
    kind: "request";
    type: "plugin";
    plugin: PluginClassId;
    name: string;
    args: Record<string, Json>;
    reads: BlockRevision[];
    body?: Body;
    registry_id?: never;
    option?: never;
    output?: never;
    renderer?: never;
}
export interface OutputClassRequest extends Traced {
    id: string;
    kind: "request";
    type: "output_class";
    output: BlockRevision;
    name: string;
    args: Record<string, Json>;
    options: Record<string, Record<string, Json>>;
    params: Record<string, Json>;
    body?: Body;
    registry_id?: never;
    option?: never;
    renderer?: never;
}
export interface RendererRequest extends Traced {
    id: string;
    kind: "request";
    type: "renderer";
    renderer: RendererId;
    output: BlockRevision;
    name: string;
    args: Record<string, Json>;
    options: Record<string, Record<string, Json>>;
    params: Record<string, Json>;
    body?: Body;
    registry_id?: never;
    option?: never;
}
export type RequestReply = {
    id: string;
    status: "ok";
    value: Json;
    body?: never;
    conditions: Condition[];
} | {
    id: string;
    status: "ok";
    body: Body;
    value?: never;
    conditions: Condition[];
};
export interface OutputRequest extends Traced {
    id: string;
    kind: "output";
    block: BlockId;
    revision: number;
    options: Record<string, Record<string, Json>>;
    info: Partial<OutputInfo>;
    params: Record<string, Json>;
}
/**
 * What the client measured for the output's element: its size in CSS pixels,
 * pixel ratio, colours and font.
 */
export interface OutputInfo {
    /** The element's width, in CSS pixels. */
    width: number;
    /** The element's height, in CSS pixels. */
    height: number;
    /** The display's pixel ratio, as the browser's devicePixelRatio gives it. */
    pixel_ratio: number;
    /**
     * The colour of the element's background, as a hex colour, such as "#ffffff".
     */
    bg: string;
    /** The colour of the element's text, as a hex colour. */
    fg: string;
    /** The brand colour of the page's theme, as a hex colour. */
    accent: string;
    /** The element's font, as CSS's font-family gives it. */
    font: string;
}
export interface OutputReply {
    id: string;
    status: "ok";
    output: BlockOutput & Record<string, Json>;
    body?: Body;
    conditions: Condition[];
}
export interface Body {
    type: string;
    name?: string;
}
export interface ErrorReply {
    id: string;
    status: "error";
    conditions: Condition[];
}
export interface CancelledReply {
    id: string;
    status: "cancelled";
}
export interface MissingReply {
    id: string;
    status: "missing";
    missing: BlockRevision[];
}
export interface CancelRequest {
    kind: "cancel";
    request: string;
    id?: never;
}
export interface ForgetRequest {
    kind: "forget";
    blocks: BlockId[];
    id?: never;
}
export interface Fixture<C extends ClientMessage = ClientMessage, R extends RMessage[] = RMessage[]> {
    description: string;
    client: C;
    r: R;
}
