# The UI modules of block classes and board options

This guide covers the UI modules of core’s block classes, and core’s
board options with their UIs. The UI module of a block class draws the
inputs of one block. A user sets the block’s state through them. A board
option’s UI does the same for the value of one board option, such as the
number of rows on a page of a table. [The overview of core’s
client](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/client.md)
lists the folders that hold them, and core’s other guides.

The vignette [Create a block
class](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/create-block.md)
is the guide for authors of block classes. It shows how a package writes
the R side of a class, its UI module and their tests, on the examples of
core’s blocks. This guide does not repeat the vignette. This guide shows
what core’s own modules draw and what they ask R for. It then follows
core’s two board options, `n_rows` and `dark_mode`, from their
definitions to the page.

The design page [UI modules in
JS](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract)
gives the contract that every module meets. The design page [Board
options and blockr
options](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.13#defining-a-board-option)
gives what a board option is. The modules sit in
[`srcts/modules/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/modules),
each in a folder of its own with its tests. Core’s board options sit in
[`srcts/options/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/options),
and their tests in
[`options.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/options/options.test.ts).

## What a module exports

Each module exports `api`, as every module that core mounts does ([The
modules that core
mounts](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html#the-modules-that-core-mounts)).
Its default export depends on what the module draws:

| Module | Its default export | Where R names it |
|----|----|----|
| The UI module of a block class, such as `head-block` | A [`BlockModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockmodule): a `render()` that draws the block’s UI with the block’s [`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost) | In the class’s `ui`, as `js_module("js/head-block.js")` in [`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md) |
| The module of a board option, such as `n-rows-option` | The board option, an [`Option`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#option) without its id, whose `ui` is an [`OptionModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionmodule) that draws its UI with an [`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost) | In the board option’s entry in the listing of its package, `._BLOCKR_MODULES_` ([`read_blocks_yml()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/read_blocks_yml.md)) |

R serves each module at a URL, and names the URL in its reply to
`hello`. For a block class, the URL sits in the class’s entry in the
block registry
([`RegistryEntry`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#registryentry)).
The entry also holds the JSON Schema of the block’s state, the class’s
requests and the board options that the class reads. A frontend has core
mount a block’s UI with
[`CoreApi.mountBlock()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimountblock),
and a board option’s UI with
[`CoreApi.mountOption()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimountoption).
The guide [Mounting
modules](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.md)
follows how core loads each module and mounts it, and [Core API and the
hosts](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#the-hosts)
what each host holds.

## Core’s block UIs

Each of core’s twelve block classes has a UI module, in a folder named
after the class, such as
[`srcts/modules/head-block/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/modules/head-block).
The folder holds the module in `index.tsx`, the type of the block’s
state in `state.ts`, and the module’s tests. The modules of the three
blocks that draw nothing are plain TypeScript, in `index.ts`.

| Block class | What its UI draws, and the state args that it binds | What it asks R for |
|----|----|----|
| Dataset block, [`new_dataset_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_dataset_block.md) | A select of `dataset`, among the data frames that the package in `package` ships | The data frames of the package, through the request `datasets` |
| Static block, [`new_static_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_static_block.md) | Nothing, since an app script gives `expression` | Nothing |
| File browser block, [`new_filebrowser_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_filebrowser_block.md) | A list of a directory below one of the block’s `volumes`, in which the user opens a directory, or picks a file as `file_path` | The entries of a directory, through the request `list_dir` |
| Upload block, [`new_upload_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_upload_block.md) | A zone on which the user drops a file, with a button that picks one | To keep the file, through the request `upload`, which answers with the path that the module submits as `file_path` |
| CSV block, [`new_csv_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_csv_block.md) | A text field for `sep`, the field separator, and one for `quote`, the quoting characters | Nothing |
| Head block, [`new_head_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_head_block.md) | A number field for `n`, the number of rows that it keeps, and toggle buttons for `direction`, the end that it keeps them from | The number of rows of its input, through the request `n_max` |
| Merge block, [`new_merge_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_merge_block.md) | A select of `by`, among the columns that its inputs share, and a select of the join, which sets `all_x` and `all_y` | The columns that its inputs share, through the request `shared` |
| Row-bind block, [`new_rbind_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_rbind_block.md) | Nothing, since the block has no state args | Nothing |
| Subset block, [`new_subset_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_subset_block.md) | A text field for `subset`, the expression that selects rows, and one for `select`, the expression that selects columns | Nothing |
| Fixed block, [`new_fixed_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_fixed_block.md) | Nothing, since an app script gives `expr` | Nothing |
| Scatter block, [`new_scatter_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_scatter_block.md) | A select of `x` and one of `y`, among the columns of its input | The columns of its input, through the request `columns` |
| Glue block, [`new_glue_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_glue_block.md) | A text area for `text`, which [`glue::glue()`](https://glue.tidyverse.org/reference/glue.html) fills in | Nothing |

The static and fixed blocks hold code in their state. An app script
gives that code, since no UI sets the code that a block runs. The
row-bind block has no state args at all. So the modules of these three
blocks are a plain `BlockModule`, whose `render()` draws nothing and
returns nothing.

### Drawing the state and submitting an edit

Each of the other nine modules is a React component, which
[`reactModule()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.html#reactmodule)
of core’s React SDK makes into a module ([Making a module from a
component](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html#making-a-module-from-a-component)).
The component types the host that it gets with its state, as
`BlockHost<State>`.

The component binds each input to a state arg with
[`useValue()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.html#usevalue),
as the head block binds its number field to `n`:

``` tsx
<NumberField bound={useValue(host, "n")} label="Number of rows" minValue={0} maxValue={max} step={1} outdated={outdated} />
```

The inputs are the components of blockr.ui, `@blockr/ui`, which take
what `useValue()` returns as their prop `bound`. The binding submits
each edit through the host, as [Typing into a text
field](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html#typing-into-a-text-field)
follows, at the moment that the kind of input calls for:

- A text field submits once the user pauses typing, and at once on Enter
  or as the user leaves it, as the fields of the CSV and subset blocks
  do. The text area of the glue block submits at once on Ctrl or Cmd
  with Enter, since Enter alone starts a line.
- A number field submits on Enter, as the user leaves it, or as the user
  steps the value. It submits nothing as the user pauses, since a number
  passes through others on the way, as 15 on the way to 150.
- A select and the toggle buttons submit as the user picks. A select of
  several, as the merge block’s `by`, submits as its list closes.

The binding keeps the rules of the contract for every input, which [The
binding](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html#the-binding)
lists.

The merge block’s select of the join binds two state args at once. It
gives `useValue()` two functions in place of a name, as
[`bind()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#bind)
takes them:

- The function `joinOf()` reads the join from `all_x` and `all_y`, as
  `"left"` from `true` and `false`.
- The function `argsOf()` builds the change for a join that the user
  picks, which sets both state args.

So a change of join is one submit, and one undo step.

### Asking R

Six of the modules ask R for what their inputs need, through a request
of their block class. The class defines each request in R, in the
`requests` of
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md),
as the head block does in
[`R/transform-head.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/R/transform-head.R):

``` r

requests = list(n_max = function(data) nrow(data))
```

Five of the modules follow a request with
[`useRequest()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.html#userequest),
as the head block follows `n_max`. The head block reads the number of
rows as `answer[0]`, and its number field takes it as its largest value.
The guide [Core API and the
hosts](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#a-request-of-a-block-class)
follows a request of a block class from the host to R and back, and
[Following a
request](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html#following-a-request)
says when the hook asks again. The dataset block names the state arg
`package` in `reads`, so it asks for the data frames again where
`package` changes. The file browser names `volumes` in `reads`, and
gives the volume and the directory that it shows in `args`.

While the hook asks again, and after an ask failed, the answer that it
holds is for older data, so each module passes `outdated` to the inputs
that the answer feeds. The head block’s number field then marks no
number above the old number of rows. The selects of the dataset, merge
and scatter blocks mark no value as missing from the old answer. The
modules draw nothing of a failed request themselves, and leave the
notifications of R’s conditions to the frontend, as on the block’s card.

Core keeps the answers of neither of the two other requests:

- The file browser’s `list_dir` is volatile, as
  [`new_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)
  makes it in
  [`R/file-browser.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/R/file-browser.R),
  so R lists the directory each time.
- The upload block’s `upload` is an action that takes a file, in
  [`R/file-upload.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/R/file-upload.R),
  which R runs once per call.

The upload block calls the host’s `request()` itself, in
[`srcts/modules/upload-block/index.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/upload-block/index.tsx):

1.  The user drops a file on the zone, or picks one with the button.
2.  The module sends the file to R, with the request `upload` and a
    signal that aborts as the module unmounts. Until R answers, the zone
    takes no other file, and the button is disabled.
3.  R copies the file into a new folder in its upload directory, and
    answers with the file’s path. The blockr option `upload_dir` names
    that directory, which by default lies in R’s temporary directory.
4.  The module submits the path as `file_path`, through its binding’s
    `commit()`.

Where R kept the file but answered no path, the module raises a
notification through the host’s
[`notify()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhostnotify),
of the code `upload_unanswered`. It withdraws the notification as the
next upload starts.

The file browser keeps one thing of its own: the volume and the
directory that it shows, in React’s state. It starts at the directory of
the block’s file, where the file lies in a volume, and otherwise at the
root of the first volume. The helpers in
[`listing.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/filebrowser-block/listing.ts)
read R’s listing, and give the text of the sizes and times that the list
shows.

### The schema of a block’s state

The `state.ts` in each module’s folder exports the type `State` of the
block’s state, as the head block’s does:

``` ts
export type State = Readonly<{
  /**
   * Number of rows to keep.
   * @asType integer
   * @minimum 0
   */
  n: number;
  /** Row end to keep, either head (first) or tail (last). */
  direction: "head" | "tail";
}>;
```

The build writes the JSON Schema of the state from the type, beside the
module, as `inst/js/head-block.schema.json` ([The
schemas](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html#the-schemas)).
In the head block’s schema, the comments are the descriptions of `n` and
`direction`, and the tags `@asType` and `@minimum` make `n` an integer
of 0 or more.

Besides writing the state of a block that an app script builds by it, R
and the client use the schema in three ways:

- R reads it as it registers the class, and refuses one whose properties
  are not the class’s state args.
- R sends it to the client in the class’s entry in the block registry,
  and the store refuses a state that the schema refuses.
- Models and tools read the description of each state arg, as an
  assistant does as it builds blocks.

The vignette’s section [The block
state](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/create-block.html#the-block-state)
shows how R decodes the state that the client sends.

A class gives the version of its state’s shape in the argument `version`
of
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md).
Each of core’s classes is at version 1, so none of core’s modules
exports a `migrate`. A class that changes the shape of its state raises
the version, and its module exports a
[`Migration`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#migration)
as `migrate`, which the store runs on an older state as a board opens
([Opening a
board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#opening-a-board)).

## Core’s board options

Core defines two board options in
[`srcts/options/options.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/options/options.ts):

| Board option | Its label, under its category | The values that it takes | Its default | Where its value lasts |
|----|----|----|----|----|
| The rows of a table output’s page, `n_rows` | Preview rows, under Table options | A whole number of 1 or more | The blockr option `n_rows`, or else 10 | With the board, which saves it |
| The mode of the page, `dark_mode` | Light/dark mode, under Theme options | Either `"light"` or `"dark"` | The blockr option `dark_mode`, or else the mode that the user’s system prefers | With the user, in the browser |

Each board option has a module of its own,
[`n-rows-option`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/n-rows-option/index.ts)
and
[`dark-mode-option`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/dark-mode-option/index.ts).
Each module exports the board option as its default, without its id.
Core’s listing in R names the two modules, in
[`R/zzz-onload.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/R/zzz-onload.R).
Core imports them as every page starts. It registers each under the id
that R gives it: the package blockr.core, and the board option’s id
within core.

The schemas of the values sit in
[`srcts/options/schemas.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/options/schemas.ts).
The build writes each beside its module, as
`inst/js/n-rows-option.schema.json`. R writes the value that an app
script gives, as in `new_n_rows_option(25L)`, by that schema
([`new_board_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)).
The store checks every value that goes onto the board against the
schema.

### Defaults

Each default is a function of `CoreApi`, which core calls only where
something needs the board option and the board lacks its value
([Mounting
modules](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html#the-board-options-that-a-mount-keeps-on-the-board)):

1.  The default asks for the blockr option of the board option’s name,
    through
    [`CoreApi.blockrOption()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapiblockroption).
    So a deployment sets the default, as the environment variable
    `BLOCKR_N_ROWS=25` does.
2.  Where no blockr option is set, the default takes its fallback: 10
    rows, or the mode that the user’s system prefers.
3.  An environment variable gives a string, which the default reads as
    the number or the logical that it holds. For `dark_mode`, `TRUE`
    stands for dark and `FALSE` for light.
4.  Where the blockr option holds a value that the schema refuses, the
    default fails, naming the value as R sent it. Core then adds no
    value to the board, and raises a notification that concerns the
    board option.

Each default checks the few rules of its schema itself, so that the
module bundles no validator of JSON Schemas. Core adds `n_rows` to a
board before it asks R for the first output of a block whose outputs are
tables, since R’s `table_output` family names `n_rows`. Core adds
`dark_mode` to every board as the board opens, since `dark_mode` has an
`onChange()`.

### Their UIs

The `ui` of each board option is a React component, bound to the value
with `useValue(host)`:

- The number field of `n_rows` submits a whole number from 1, on Enter
  or as the user leaves the field.
- The toggle buttons of `dark_mode` submit the mode that the user picks,
  and always hold one mode.

A frontend shows the UIs where it shows the board options, as core’s
basic frontend does in its dialog of board options ([The
page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#the-page)).

Core imports both modules as every page starts, whether or not anything
draws their UIs. So each `ui` comes from `loadedModule()` of
[`srcts/internal/modules.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/internal/modules.ts),
whose `render()` imports
[`srcts/options/ui.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/options/ui.tsx)
as the UI first renders. The build bundles that file into the board
file, which the page loads only then ([The files that load on
demand](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html#the-files-that-load-on-demand)).

### How `dark_mode` switches the page’s mode

The mode is a reader’s choice rather than the board’s. So `dark_mode`
keeps its value with the user, through its `scope` of `"user"` ([Board
options that stay with the
user](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.13#board-options-that-stay-with-the-user)).
These steps take the mode from the page’s start to the user’s pick:

1.  Before the page first paints, a line that R writes into the page’s
    head sets the mode
    ([`R/utils-serve.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/R/utils-serve.R)).
    It takes the user’s pick from the browser’s local storage, or else
    the blockr option `dark_mode`, or else the mode that the user’s
    system prefers.
2.  As each board opens, core puts the user’s pick on the board, or else
    the default, which reads the blockr option and the system’s
    preference in the same order. So the board option and the page agree
    once the board opens.
3.  Core calls the board option’s `onChange()` with the board’s value,
    in
    [`srcts/core/core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/core.ts)
    ([What a new value of a board option
    does](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#what-a-new-value-of-a-board-option-does)).
4.  The function `onChange()` calls `setTheme()`, which sets the
    attribute `data-bk-mode` of the page’s root to the mode. The
    stylesheet of blockr.ui keys the values of the theme variables on
    that attribute. Core measures each output on screen again, so that
    every plot on screen is drawn again in the colors of the new mode.
5.  The user picks the other mode with the toggle buttons, and the host
    runs `set_option`.
6.  The store applies the step, and core calls `onChange()` again, which
    switches the page.
7.  Core keeps the value as the user’s pick in the browser’s local
    storage, under the key `blockr/board_option/blockr.core/dark_mode`,
    as `{ "value": "dark", "version": 1 }`. So the pick holds for every
    board that the user opens in that browser, and across reloads.

Core stores no pick for the default, so the page follows the system’s
preference until the user picks a mode ([The user’s
picks](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html#the-users-picks)).
No file saves the value either, since the store leaves it out of the
JSON board that it writes ([Saving a
board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#saving-a-board)),
and drops it from a board that opens, with a notification that names the
board option.

## The modules

### The UI modules of core’s block classes

- **Entry point:** The `index.tsx` of each folder in
  [`srcts/modules/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/modules)
  whose name ends in `-block`, as
  [`head-block/index.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/head-block/index.tsx),
  or the `index.ts` of the static, fixed and row-bind blocks. Each
  exports `api` and its default, and R names it in the class’s `ui`.
- **Data:** The type `State` in the `state.ts` of each folder, from
  which the build writes the schema of the block’s state. The store
  holds the state itself. The file browser keeps the volume and the
  directory that it shows, and the upload block the name of the file on
  its way to R.
- **Calls:** The components of blockr.ui, and core’s React SDK:
  `reactModule()`, `useValue()` and `useRequest()`. The modules that
  read a request’s answer as an array of strings use
  [`strings()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#strings)
  of the binding. The upload block calls its host’s `request()` and
  `notify()` itself, and the file browser draws Lucide’s icons from
  [`srcts/icons/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/icons).
- **Tests:** The `index.test.ts` beside each module, as
  [`head-block/index.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/head-block/index.test.ts),
  which mounts the module on the fixture file that the class’s R test
  writes, as [A module’s
  test](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html#a-modules-test)
  follows. The head block’s R test,
  [`test-transform-head.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/tests/testthat/test-transform-head.R),
  writes
  [`_snaps/transform-head/head_block.json`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/tests/testthat/_snaps/transform-head/head_block.json).
  The tests stand outside any `describe` block, each named by what it
  shows, as “submits a number at once on Enter, and as the user leaves
  the field”. Most run under fake timers, so that a test decides when a
  binding’s pause ends, and drive the inputs through the helpers of
  `@blockr/ui/stubs`, such as `type()` and `press()`. The vignette’s
  section [The module
  tests](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/create-block.html#the-module-tests)
  shows such a test. Those of the static, fixed and row-bind blocks show
  that the module draws nothing, asks nothing and submits nothing.
- **Reference:** [Block
  UIs](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Block-UIs.md),
  which opens each module with its comment.
  [Blocks](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.md)
  holds `BlockModule`, `BlockHost` and `State`, and [React
  SDK](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.md)
  the hooks.

### The modules of core’s board options

- **Entry point:** The modules
  [`n-rows-option`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/n-rows-option/index.ts)
  and
  [`dark-mode-option`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/dark-mode-option/index.ts),
  whose default exports come from
  [`srcts/options/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/options/index.ts).
- **Data:** The schemas of the values, in
  [`schemas.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/options/schemas.ts).
  The board holds the values, and the browser’s local storage holds the
  user’s pick of `dark_mode`.
- **Calls:** The defaults call `CoreApi.blockrOption()`. Each `ui` comes
  from `loadedModule()`, which imports
  [`ui.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/options/ui.tsx)
  as the UI first renders. That file draws with the number field and the
  toggle buttons of blockr.ui, bound with `useValue()`. The `onChange()`
  of `dark_mode` calls `setTheme()`.
- **Tests:** The tests in
  [`options.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/options/options.test.ts)
  sit under `core's board options`, `dark_mode` and
  `the UIs of core's board options`. Those of the UIs mount each `ui` on
  [`stubOptionHost()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#stuboptionhost).
  The tests in
  [`start.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.test.ts)
  under `board options` show what core does with them as each board
  opens. The tests in
  [`option.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/option.test.ts)
  under `a board option that keeps its value with the user`, and those
  in
  [`user-picks.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/user-picks.test.ts),
  show how core keeps the user’s pick.
- **Reference:** [Board option
  UIs](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-option-UIs.md),
  and [Board
  options](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.md),
  which holds `Option`, `OptionModule` and `OptionHost`. In R,
  [`new_board_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  gives a board option a value.
