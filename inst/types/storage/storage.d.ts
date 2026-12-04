import type { Storage } from "../store/index.ts";
import type { Board } from "../types/board.ts";
export declare function coreStorage(doc?: Document): Storage;
export declare function fileName(board: Pick<Board, "id">, now?: Date): string;
