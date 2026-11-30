import type { Option } from "../store/index.ts";
import type { OptionId } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";
import type { Json } from "../types/json.ts";
export type BlockrOptions = Pick<CoreApi, "blockrOption">;
/**
 * The rows of a table output's page, which the coercion of table outputs
 * reads, so that the table family holds its constructor in R.
 */
export declare const nRows: Omit<Option, "id">;
/**
 * Whether the board shows in its light or its dark theme. Today's fallback is
 * NULL, under which the page follows the theme that the user's system
 * prefers, so the default is that theme where no blockr option sets one. As
 * today, TRUE stands for dark and FALSE for light, and so does a string that
 * R's as.logical() reads as one, as an environment variable gives it.
 */
export declare const darkMode: Omit<Option, "id">;
export declare const coreOptions: Readonly<Record<OptionId, Omit<Option, "id">>>;
export declare function setTheme(theme: Json): void;
