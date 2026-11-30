import type { OptionId } from "../types/board.ts";
import type { Json } from "../types/json.ts";
export type LocalStorage = Pick<WindowLocalStorage["localStorage"], "getItem" | "setItem" | "removeItem">;
export interface UserPick {
    readonly value: Json;
    readonly version: number;
}
export interface UserPicks {
    get(pkg: string, id: OptionId): UserPick | undefined;
    set(pkg: string, id: OptionId, pick: UserPick): void;
    remove(pkg: string, id: OptionId): void;
}
export declare function pickKey(pkg: string, id: OptionId): string;
export declare function createUserPicks(storage: LocalStorage | undefined): UserPicks;
export declare function pageLocalStorage(): LocalStorage | undefined;
export declare function memoryStorage(items?: Readonly<Record<string, string>>): LocalStorage;
