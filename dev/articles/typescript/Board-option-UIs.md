# Board option UIs

The UI modules of core’s board options.

## n-rows-option

The module of core’s board option n_rows, the rows of a table output’s
page, which core lists in R with the board option’s id. Its default
export is the board option without its id. The guide to the UI modules
of block classes and board options follows core’s board options from
their definitions to the page
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/n-rows-option/index.ts:17](https://github.com/BristolMyersSquibb/blockr.core/blob/4c297cadcdd0f388b23c6c1533cb7ddf9974b009/srcts/modules/n-rows-option/index.ts#L17)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> `const` **default**:
> [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`Option`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#option),
> `"id"`\>

Defined in:
[srcts/options/options.ts:44](https://github.com/BristolMyersSquibb/blockr.core/blob/4c297cadcdd0f388b23c6c1533cb7ddf9974b009/srcts/options/options.ts#L44)

The rows of a table output’s page, which the coercion of table outputs
reads, so that the table family holds its constructor in R.

## dark-mode-option

The module of core’s board option dark_mode, the board’s light or dark
theme, which core lists in R with the board option’s id. Its default
export is the board option without its id. The guide to the UI modules
of block classes and board options follows core’s board options from
their definitions to the page
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/dark-mode-option/index.ts:17](https://github.com/BristolMyersSquibb/blockr.core/blob/4c297cadcdd0f388b23c6c1533cb7ddf9974b009/srcts/modules/dark-mode-option/index.ts#L17)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> `const` **default**:
> [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`Option`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#option),
> `"id"`\>

Defined in:
[srcts/options/options.ts:74](https://github.com/BristolMyersSquibb/blockr.core/blob/4c297cadcdd0f388b23c6c1533cb7ddf9974b009/srcts/options/options.ts#L74)

Whether the board shows in its light or its dark theme. Today’s fallback
is NULL, under which the page follows the theme that the user’s system
prefers, so the default is that theme where no blockr option sets one.
As today, TRUE stands for dark and FALSE for light, and so does a string
that R’s as.logical() reads as one, as an environment variable gives it.
The mode is a reader’s choice rather than the board’s, so dark_mode
keeps its value with the user, as Board options that stay with the user
has it
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.13#board-options-that-stay-with-the-user>).
No file saves its value. Core keeps the user’s pick in the browser
instead, and puts it on each board as the board opens. Core stores
nothing for the default, so that a page follows the system’s preference
until the user picks a mode. The line that R writes into the page’s head
sets the mode before the page first paints from the same three: the
user’s pick, else the blockr option, else the system’s preference. So
the board option and the page agree once the board opens.
