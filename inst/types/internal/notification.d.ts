import type { Condition } from "../protocol/index.ts";
import type { BlockId, Board, LinkId, OptionId, PluginClassId, RendererId, StackId } from "../types/board.ts";
import type { BoardObject, CoreCode, Notification, Notifier, Raised, RRequest, SourceModule } from "../types/core-api.ts";
export type Raise = (notification: Omit<Notification, "id">) => () => void;
export type Replied = (module: SourceModule, request: Extract<RRequest, {
    readonly name: string;
}>, conditions: readonly Condition[], notifier?: Notifier) => void;
export type Refused = (error: unknown, about: BoardObject | undefined, notifier: Notifier | undefined) => void;
export type Notify = (module: SourceModule, notification: Raised) => () => void;
export declare const raiseNothing: Raise;
export declare const repliedNothing: Replied;
export declare const notifyNothing: Notify;
export declare const refusedNothing: Refused;
export declare function givenNotifier(opts: {
    notifier?(notifications: readonly Notification[]): void;
} | null | undefined, call: string): Notifier | undefined;
export declare function sourceModule(object: SourceModule["object"], pkg: string | null | undefined, renderer?: RendererId): SourceModule;
export interface Concerns {
    readonly about?: BoardObject;
    readonly module?: SourceModule;
}
export declare function coreNotification(code: CoreCode, severity: "warning" | "error", message: string, concerns?: Concerns): Omit<Notification, "id">;
export declare function isBoardObject(value: unknown): value is BoardObject;
export declare function internedObject<T extends BoardObject>(object: T): T;
export declare function sameObject(a: BoardObject, b: BoardObject): boolean;
export interface ObjectIds {
    readonly blocks: Set<BlockId>;
    readonly links: Set<LinkId>;
    readonly stacks: Set<StackId>;
    readonly options: Set<OptionId>;
    readonly plugins: Set<PluginClassId>;
}
export declare function objectIds(objects?: Iterable<BoardObject>): ObjectIds;
export declare function addObject(ids: ObjectIds, object: BoardObject): void;
export declare function hasObject(ids: ObjectIds, object: BoardObject): boolean;
export declare function holdsObject(board: Board, object: BoardObject, plugins: ReadonlyMap<PluginClassId, unknown>): boolean;
export declare function checkRaised(notification: Raised): Raised;
