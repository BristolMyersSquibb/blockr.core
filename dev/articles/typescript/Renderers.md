# Renderers

The renderers of core’s output classes.

## basic-table

Core’s plain renderer of table outputs, table_output of blockr.core,
which draws every table output unless an app names another renderer for
the class in the blockr option `renderers`
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#renderers>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/basic-table/index.tsx:44](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/modules/basic-table/index.tsx#L44)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**:
> [`OutputModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputmodule)

Defined in:
[srcts/modules/basic-table/index.tsx:47](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/modules/basic-table/index.tsx#L47)

The renderer, which core mounts for each table output that it draws.

## basic-text

Core’s plain renderer of text outputs, text_output of blockr.core, which
draws every text output unless an app names another renderer for the
class in the blockr option `renderers`
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#renderers>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/basic-text/index.tsx:21](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/modules/basic-text/index.tsx#L21)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**:
> [`OutputModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputmodule)

Defined in:
[srcts/modules/basic-text/index.tsx:25](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/modules/basic-text/index.tsx#L25)

The renderer, which core mounts for each text output that it draws.

## basic-plot

Core’s plain renderer of plot outputs, plot_output of blockr.core, which
draws every plot output unless an app names another renderer for the
class in the blockr option `renderers`
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#renderers>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/basic-plot/index.tsx:23](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/modules/basic-plot/index.tsx#L23)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**:
> [`OutputModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputmodule)

Defined in:
[srcts/modules/basic-plot/index.tsx:26](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/modules/basic-plot/index.tsx#L26)

The renderer, which core mounts for each plot output that it draws.
