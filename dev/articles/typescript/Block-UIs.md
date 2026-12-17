# Block UIs

The UI modules of core’s block classes.

## dataset-block

The UI of the dataset block: a select of the data frames that the
block’s package ships, which the request datasets gives. While the
request asks again, as after the package changed, and after an ask
failed, the data frames may be those of another package, so the select
marks no dataset. The guide to the UI modules of block classes and board
options shows what core’s block UIs draw, what they ask R for and how
core tests them
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/dataset-block/index.tsx:25](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/dataset-block/index.tsx#L25)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**: `object`

Defined in:
[srcts/modules/dataset-block/index.tsx:48](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/dataset-block/index.tsx#L48)

The UI module, which core mounts for each dataset block.

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
| `render` | (`args`) =\> () =\> `void` | Mounts the component in `el`, drawing it before it returns, and returns the cleanup, which unmounts it. | [srcts/react/module.tsx:52](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/react/module.tsx#L52) |

## static-block

The UI of the static block, which draws nothing: an app script gives the
block its expression, since no UI sets the code a block runs. The guide
to the UI modules of block classes and board options shows what core’s
block UIs draw, what they ask R for and how core tests them
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/static-block/index.ts:18](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/static-block/index.ts#L18)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> `const` **default**:
> [`BlockModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockmodule)\<[`State`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_static_block.md)\>

Defined in:
[srcts/modules/static-block/index.ts:21](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/static-block/index.ts#L21)

The UI module, which core mounts for each static block.

## filebrowser-block

The UI of the file browser block: it lists a directory of one of the
block’s volumes through the request list_dir, opens a directory the user
clicks, and submits the path of a file the user clicks as the state arg
file_path. The guide to the UI modules of block classes and board
options shows what core’s block UIs draw, what they ask R for and how
core tests them
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/filebrowser-block/index.tsx:47](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/filebrowser-block/index.tsx#L47)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**: `object`

Defined in:
[srcts/modules/filebrowser-block/index.tsx:246](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/filebrowser-block/index.tsx#L246)

The UI module, which core mounts for each file browser block.

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
| `render` | (`args`) =\> () =\> `void` | Mounts the component in `el`, drawing it before it returns, and returns the cleanup, which unmounts it. | [srcts/react/module.tsx:52](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/react/module.tsx#L52) |

## upload-block

The UI of the upload block: a drop zone, blockr.ui’s
[DropZone](https://bristolmyerssquibb.github.io/blockr.ui/dev/articles/typescript/Fields-and-forms.html#dropzone),
which takes a file that the user drops on it, and holds a button that
picks a file the browser’s way, React Aria’s FileTrigger with
blockr.ui’s Button. The guide to the UI modules of block classes and
board options shows what core’s block UIs draw, what they ask R for and
how core tests them
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/upload-block/index.tsx:35](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/upload-block/index.tsx#L35)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**: `object`

Defined in:
[srcts/modules/upload-block/index.tsx:121](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/upload-block/index.tsx#L121)

The UI module, which core mounts for each upload block.

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
| `render` | (`args`) =\> () =\> `void` | Mounts the component in `el`, drawing it before it returns, and returns the cleanup, which unmounts it. | [srcts/react/module.tsx:52](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/react/module.tsx#L52) |

## csv-block

The UI of the CSV block: a text field for the field separator and one
for the quoting characters, which utils::read.table() takes. The guide
to the UI modules of block classes and board options shows what core’s
block UIs draw, what they ask R for and how core tests them
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/csv-block/index.tsx:21](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/csv-block/index.tsx#L21)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**: `object`

Defined in:
[srcts/modules/csv-block/index.tsx:33](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/csv-block/index.tsx#L33)

The UI module, which core mounts for each CSV block.

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
| `render` | (`args`) =\> () =\> `void` | Mounts the component in `el`, drawing it before it returns, and returns the cleanup, which unmounts it. | [srcts/react/module.tsx:52](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/react/module.tsx#L52) |

## head-block

The UI of the head block: a number field for the whole number of rows it
keeps, whose largest value is the number of rows of its input, which the
request n_max gives, and toggle buttons of the end it keeps them from,
which always hold one end. While the request asks again, as after the
input changed, and after an ask failed, that number is the one of older
data, so the number field marks no number above it. The guide to the UI
modules of block classes and board options shows what core’s block UIs
draw, what they ask R for and how core tests them
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/head-block/index.tsx:26](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/head-block/index.tsx#L26)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**: `object`

Defined in:
[srcts/modules/head-block/index.tsx:52](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/head-block/index.tsx#L52)

The UI module, which core mounts for each head block.

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
| `render` | (`args`) =\> () =\> `void` | Mounts the component in `el`, drawing it before it returns, and returns the cleanup, which unmounts it. | [srcts/react/module.tsx:52](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/react/module.tsx#L52) |

## merge-block

The UI of the merge block: a select of the columns its inputs share,
which the request shared gives, to join by, and a select of the join, of
the four that the state args all_x and all_y make together. While the
request asks again, as after an input changed, and after an ask failed,
the columns are those of older data, so the select marks no column. The
select of the join binds both state args, which a pick sets in one
submit, so that it is one edit and one undo step, as from a left join to
a right join. The guide to the UI modules of block classes and board
options shows what core’s block UIs draw, what they ask R for and how
core tests them
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/merge-block/index.tsx:31](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/merge-block/index.tsx#L31)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**: `object`

Defined in:
[srcts/modules/merge-block/index.tsx:87](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/merge-block/index.tsx#L87)

The UI module, which core mounts for each merge block.

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
| `render` | (`args`) =\> () =\> `void` | Mounts the component in `el`, drawing it before it returns, and returns the cleanup, which unmounts it. | [srcts/react/module.tsx:52](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/react/module.tsx#L52) |

## rbind-block

The UI of the row-bind block, which draws nothing, since the block has
no state args. The guide to the UI modules of block classes and board
options shows what core’s block UIs draw, what they ask R for and how
core tests them
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/rbind-block/index.ts:17](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/rbind-block/index.ts#L17)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> `const` **default**:
> [`BlockModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockmodule)\<[`State`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_rbind_block.md)\>

Defined in:
[srcts/modules/rbind-block/index.ts:20](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/rbind-block/index.ts#L20)

The UI module, which core mounts for each row-bind block.

## subset-block

The UI of the subset block: a text field for each of its R expressions,
one that selects rows and one that selects columns, which the browser
does not check the spelling of. The guide to the UI modules of block
classes and board options shows what core’s block UIs draw, what they
ask R for and how core tests them
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/subset-block/index.tsx:22](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/subset-block/index.tsx#L22)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**: `object`

Defined in:
[srcts/modules/subset-block/index.tsx:34](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/subset-block/index.tsx#L34)

The UI module, which core mounts for each subset block.

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
| `render` | (`args`) =\> () =\> `void` | Mounts the component in `el`, drawing it before it returns, and returns the cleanup, which unmounts it. | [srcts/react/module.tsx:52](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/react/module.tsx#L52) |

## fixed-block

The UI of the fixed block, which draws nothing: an app script gives the
block the code it applies, since no UI sets the code a block runs. The
guide to the UI modules of block classes and board options shows what
core’s block UIs draw, what they ask R for and how core tests them
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/fixed-block/index.ts:18](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/fixed-block/index.ts#L18)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> `const` **default**:
> [`BlockModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockmodule)\<[`State`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_fixed_block.md)\>

Defined in:
[srcts/modules/fixed-block/index.ts:21](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/fixed-block/index.ts#L21)

The UI module, which core mounts for each fixed block.

## scatter-block

The UI of the scatter block: a select for each axis of the columns of
its input, which the request columns gives. While the request asks
again, as after the input changed, and after an ask failed, the columns
are those of older data, so the selects mark no column. The guide to the
UI modules of block classes and board options shows what core’s block
UIs draw, what they ask R for and how core tests them
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/scatter-block/index.tsx:25](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/scatter-block/index.tsx#L25)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**: `object`

Defined in:
[srcts/modules/scatter-block/index.tsx:44](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/scatter-block/index.tsx#L44)

The UI module, which core mounts for each scatter block.

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
| `render` | (`args`) =\> () =\> `void` | Mounts the component in `el`, drawing it before it returns, and returns the cleanup, which unmounts it. | [srcts/react/module.tsx:52](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/react/module.tsx#L52) |

## glue-block

The UI of the glue block: a text area for the text that glue::glue()
fills in, which refers to each input by the name of its link. The guide
to the UI modules of block classes and board options shows what core’s
block UIs draw, what they ask R for and how core tests them
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### api

> `const` **api**: `1` = `1`

Defined in:
[srcts/modules/glue-block/index.tsx:21](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/glue-block/index.tsx#L21)

The major of core’s JS API that the module was built against, which core
checks as it loads the module.

------------------------------------------------------------------------

### default

> **default**: `object`

Defined in:
[srcts/modules/glue-block/index.tsx:32](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/modules/glue-block/index.tsx#L32)

The UI module, which core mounts for each glue block.

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
| `render` | (`args`) =\> () =\> `void` | Mounts the component in `el`, drawing it before it returns, and returns the cleanup, which unmounts it. | [srcts/react/module.tsx:52](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/react/module.tsx#L52) |
