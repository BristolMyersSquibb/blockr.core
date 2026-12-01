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
 * The mode is a reader's choice rather than the board's, so dark_mode keeps
 * its value with the user, as Board options that stay with the user has it
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.13#board-options-that-stay-with-the-user).
 * No file saves its value. Core keeps the user's pick in the browser instead,
 * and puts it on each board as the board opens. Core stores nothing for the
 * default, so that a page follows the system's preference until the user
 * picks a mode. The line that R writes into the page's head sets the mode
 * before the page first paints from the same three: the user's pick, else the
 * blockr option, else the system's preference. So the board option and the
 * page agree once the board opens.
 */
export declare const darkMode: Omit<Option, "id">;
export declare const coreOptions: Readonly<Record<OptionId, Omit<Option, "id">>>;
export declare function setTheme(theme: Json): void;
