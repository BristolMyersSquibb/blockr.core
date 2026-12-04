# Mounting modules

Core mounts the modules of packages: the UI modules of block classes,
the renderers of outputs, the UIs of board options, and the modules of
plugin classes. This guide follows how core loads each module, mounts it
in an element, and ends the mount. It also covers the board options that
core puts on the board for a module, and what core does where a module
cannot draw. What each module gets from core, a host or `CoreApi`, is
the subject of [Core API and the
hosts](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.md).

The design page [UI modules in
JS](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract)
gives the contract that every module meets, and how long a mount lasts.
The design page [Drawing the
board](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#what-core-gives-plugins)
gives the calls through which a frontend has core mount a module. The
design page
[Plugins](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#plugin-classes)
gives how a frontend places a plugin. The mounts are in
[`srcts/mount`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/mount).
The UI of a plugin mounts in
[`srcts/core/plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.ts)
instead.

## The modules that core mounts

Every module that core mounts meets one contract, after the front-end
module of anywidget:

- The module exports the major of core’s JS API that it was built
  against, as `export const api = 1`.
- Its default export has a `render()`, which core calls with the element
  to draw in, a signal, and a host or `CoreApi`.
- Its `render()` may be async, and may return a cleanup or resolve with
  one.
- Core aborts the signal as it unmounts the module, and then runs the
  cleanup.

The vignette [Create a block
class](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/create-block.md)
shows such a module for a block class. The kinds of module differ in who
has core mount them, in what they get and in how long they stay mounted:

| Module | What exports it | Who has core mount it | What it gets | How long it stays mounted |
|----|----|----|----|----|
| The UI module of a block’s class | The file that the class’s registry entry names, as a [`BlockModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockmodule) | A frontend, through [`mountBlock()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimountblock) | A `BlockHost` | Until the frontend’s cleanup runs, the block leaves the board, or the next board opens |
| A renderer | The file that an output names for its renderer, as an [`OutputModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputmodule) | Core, within the mount of a block’s output, which a frontend asks for through [`mountOutput()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimountoutput) | An `OutputHost` | Until an output names another renderer, or the mount of the output ends |
| The UI of a board option | The `ui` of the board option’s definition, as an [`OptionModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionmodule) | A frontend, through [`mountOption()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimountoption) | An `OptionHost` | Until the frontend’s cleanup runs, or the next board opens |
| The UI of a plugin | The `ui` of the plugin’s class, as a [`PluginModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#pluginmodule) | A frontend, through [`mountPlugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimountplugin) | `CoreApi` | Until the frontend’s cleanup runs, or the next board opens |
| The frontend | The `frontend` of the plugin’s class, as a [`FrontendModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#frontendmodule) | Core, as each board opens | `CoreApi` | Until the next board opens |

A frontend decides where a block’s UI, a block’s output, a board
option’s UI and a plugin’s UI go. Core fills the element that the
frontend gives, so a block class works under every frontend. The
frontend also decides how long each of these stays mounted. Core ends a
mount earlier only where what the module draws goes away: the block
leaves the board, or another board opens.

Core also mounts the advanced actions of board actions, and draws their
menus through a module that a blockr option names. Both belong to board
actions, so this guide leaves them to the guide [Board
actions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.md).

## Loading a module

Core loads every module through one loader per page, `createLoader()` of
[`load.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/load.ts):

1.  The loader puts the module’s stylesheet on the page, where R names
    one, and imports the module from the URL where R serves it.
2.  It keeps what the import resolved with, or why it failed, by the
    URL. So a module that core mounts many times, or for many blocks of
    its class, runs its imports once.
3.  Every later load of the URL gets what the first load got, a failure
    included.

A stylesheet that fails to load leaves its module unstyled. The loader
logs the failure, and loads the module regardless. Where R now runs a
package at another version than the page loaded, the loader imports no
module of that package that it has not imported already
([Handshake](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.9#handshake)).
Such a load fails, and the error asks for the page to be reloaded.

Core loads the modules at two moments:

- As the page starts, it loads the module of each plugin class and board
  option that R’s reply to `hello` names, and registers the definition
  that each exports ([Starting the
  page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-steps),
  steps 6 and 7). The UI of a plugin, the frontend and the UI of a board
  option are members of those definitions. So their mounts load nothing.
- As it first mounts a block’s UI or output, it loads the UI module of
  the block’s class, or the renderers that the output may need. Core
  loads a class’s UI module earlier where a block of the opening board
  holds an older state of the class. It then needs the module’s
  `migrate`, and loads the module through the same loader.

Each mount checks what the module exports with `mountableModule()` of
[`shared.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/shared.ts).
It refuses a module that declares no major of core’s JS API, or another
major than core’s, which is 1. It refuses a module whose default export
has no `render()`. The error of each refusal is a
[`ModuleError`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#moduleerror),
which names the module, by its URL, and its package.

## Mounting a block’s UI

A frontend has core mount a block’s UI with
`core.mountBlock(el, block)`, as in the body of a card or a panel. The
function `mountBlock()` of
[`block.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/block.ts)
mounts it:

``` mermaid
sequenceDiagram
    participant F as Frontend
    participant C as Core
    participant L as Loader
    participant S as Store
    participant M as UI module
    F->>C: mountBlock(el, block)
    C->>F: The cleanup
    C->>L: Loads the module of the block's class
    L->>C: What the module exports
    C->>S: Adds the board options that the class reads, where the board lacks them
    C->>M: render({ el, host, signal })
    M->>C: Its cleanup
    F->>C: Calls the cleanup
    C->>M: Aborts the signal, and runs the module's cleanup
```

1.  Core finds the block on the board, and its class in the block
    registry. It throws where either is missing.
2.  Core makes the block’s host, and returns the mount’s cleanup at
    once. The steps below run while the frontend goes on.
3.  The loader loads the UI module of the block’s class, and core checks
    what it exports.
4.  Core puts on the board the board options that the class reads
    (below).
5.  Core calls the module’s `render()` with the element, the host and
    the mount’s signal, and keeps the cleanup that `render()` returns.

The host’s `context()` gives the module the value of each board option
that the class reads, which step 4 put on the board. A block may have
its UI mounted in several places at once, each mount with a host of its
own.

## Mounting a block’s output

A frontend has core mount a block’s output with
`core.mountOutput(el, block)`. The function `mountOutput()` of
[`output.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/output.ts)
keeps the element in step with R:

``` mermaid
sequenceDiagram
    participant F as Frontend
    participant C as Core
    participant Sch as Scheduler
    participant R
    participant Rd as Renderer
    F->>C: mountOutput(el, block)
    C->>F: The cleanup
    Note over C: Loads the renderers, adds the board options and measures the element
    Sch->>C: The block reads ready
    C->>Sch: Asks for the output
    Sch->>R: The output request
    R->>Sch: The output, which names its renderer
    Sch->>C: The output
    C->>Rd: render({ el, host, signal })
    Sch->>C: The block reads ready at a new revision
    C->>Sch: Asks for the output again
    Sch->>R: The output request
    R->>Sch: The new output
    Sch->>C: The new output
    C->>Rd: Announces "output" through the host
```

1.  Core finds the block and its class, as for the block’s UI, and
    returns the mount’s cleanup at once.
2.  Core loads the renderers that the class’s registry entry names in
    `renderers`, one for each output family whose outputs the class
    makes.
3.  Core puts on the board the board options that the entry names in
    `output_options`, which the output families read (below).
4.  Core measures the element for the output’s `info`: its size, the
    display’s pixel ratio, its colours and its font.
5.  Once the block reads ready and the output is on screen, core asks R
    for the output through the scheduler. It asks with the block’s
    revision, the values of those board options, the `info` and the
    block’s parameters.
6.  Once the output has come, and while it is on screen, core mounts the
    renderer that the output names, with an output host.

An output may name another renderer than the one that draws, as an
output of a subclass may. Core then unmounts the renderer that draws,
loads the one named, and mounts it.

### When core asks R for the output

Core asks R for the output while all of these hold:

- The element measures more than 0 by 0.
- The output is on screen (below), or a request of the output waits for
  the output of the block’s revision.
- Every renderer that the entry names has loaded.
- The board holds every board option that the output families read.
- The block reads ready.

Core asks again, as long as all of these hold, whenever one of these
changes:

- The block’s revision.
- The value of one of those board options.
- The `info`.
- The block’s parameters.

It waits 150 ms for a new size of the element to settle, so that
dragging a panel’s edge asks R once. Meanwhile the renderer keeps
drawing the last output, whatever the block’s status. The host’s
`loading()` says that core is asking, and its `error()` says why the
latest ask failed. An ask that is on its way as the output leaves the
screen still lands, and the renderer draws what it brings.

Each condition of R’s reply to an ask raises a notification about the
block. These notifications replace those of the ask before. Where an ask
gets no reply, or an error reply without a condition, core raises a
notification of the code `output_unanswered`. The host’s `error()` gives
the same failure.

### Which output is on screen

Core tells whether an output is on screen with `holdsOutput()` of
[`core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/core.ts).
Where the frontend has not set `CoreApi.onScreen` yet, every output is
on screen. Otherwise core goes out from the output’s element to the
nearest element that holds the UI of a plugin, or that is the page’s
element:

- Where that element holds the UI of a plugin, the output is on screen
  while `onScreen` holds the plugin.
- Where it is the page’s element, the output sits on its block’s card or
  panel, which the frontend draws. It is on screen while `onScreen`
  holds the block.
- Where core finds neither, the output sits outside the page, as in a
  popover at the end of the page’s body. Core cannot tell where it
  shows, so the output is on screen.

Core mounts a renderer only while its output is on screen. A renderer
that has drawn stays mounted as its output leaves the screen.

### What core keeps of each block’s output

Core keeps two things of each block’s output for the board, apart from
any mount:

- The block’s parameters, such as a table’s page and sort. Every mount
  of the output shares them, so two mounts show the same page.
- The last output that R made, with what it was asked with. A mount that
  would ask with the same draws that output without asking R, as where a
  panel opens again.

Two mounts that ask with the same share one request to R. Core drops
what it keeps of a block’s output as the block leaves the board, and
drops everything as the next board opens.

## Mounting a board option’s UI

A frontend has core mount a board option’s UI with
`core.mountOption(el, option)`, as core’s basic frontend does in its
dialog of board options. The function `mountOption()` of
[`option.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/option.ts)
mounts it:

1.  Core finds the board option’s definition, which a package registered
    as the page started. It throws where no package registers the board
    option.
2.  Core makes the board option’s host, and returns the mount’s cleanup
    at once.
3.  Core puts the board option on the board, where the board lacks its
    value (below). The UI reads its own value alone, so core puts no
    other board option on the board for it.
4.  Core calls the `render()` of the definition’s `ui` with the element,
    the host and the mount’s signal.

## Mounting a plugin’s UI

A frontend places each plugin whose class has a `ui`, in an element of
its choosing, such as a panel of the dock or a section of core’s basic
frontend. It has core mount the `ui` there with
`core.mountPlugin(el, plugin)`, by the id of the plugin’s class. The
function `mountPlugin()` in `runPlugins()` of
[`plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.ts)
mounts it:

1.  Core finds the plugin among the app’s plugins, and its class’s `ui`.
    It throws where the app runs no such plugin, or where the class has
    no `ui`.
2.  Core notes that the element holds the plugin’s UI, while the mount
    lasts. So an output inside the UI is on screen only while the plugin
    is.
3.  Core puts on the board the board options that R names for the
    plugin’s class, where the board lacks them (below).
4.  Core calls the `render()` of the `ui` with the element, `CoreApi`,
    the id of the plugin’s class and the mount’s signal.

## The frontend and the start of each plugin

The frontend and the `start` of each plugin class run for the board as a
whole. No frontend has core mount them. Core calls them itself as the
board opens, as [Starting the
page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-steps)
has it:

- Core calls the frontend’s `render()` with the page’s element, once the
  board options that R names for the frontend’s class are on the board.
  The function `pageFrontEnds()` of
  [`frontends.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/frontends.ts)
  calls it. Where `render()` throws, the page’s element shows why in
  place of the frontend.
- Core calls the `start` of each plugin class that has one, once the
  frontend’s `render()` has returned. The function
  [`start()`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.ts)
  that `runPlugins()` of `plugins.ts` returns calls it. Where `start`
  throws, core raises a notification of the code `plugin_start_failed`,
  about the plugin.

Both last until the next board opens. Core then aborts their signals and
runs their cleanups. For the frontend, the page’s element shows the
loading note until the next board’s frontend draws.

## The board options that a mount keeps on the board

A module reads a board option only where R names the board option for it
([Which board options a board
holds](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.13#which-board-options-a-board-holds)).
No module names board options in its code. R’s reply to `hello` names
them, in the registry entry of a block class and in the entry of each of
the app’s plugins. Core puts each on the board before the module draws,
and keeps it there while the mount lasts:

| Mount | The board options that it keeps on the board |
|----|----|
| A block’s UI | Those that the class names for its UI module in `options`, and those that the class’s requests read |
| A block’s output | Those that the output families of the class read, which the registry entry names in `output_options` |
| A board option’s UI | The board option itself |
| A plugin’s UI | Those that R names for the plugin’s class, from the method of [`plugin_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md) for the class |

From the board’s opening on, core keeps the board options of the classes
of the app’s plugins on the board, for the frontend and for each
plugin’s `start` too.

The functions `keepOptions()` and `addOptions()` of
[`block.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/block.ts)
put the board options on the board:

1.  For each board option that the board lacks, core takes the user’s
    pick, where the board option keeps its value with the user and the
    browser holds a pick. Otherwise it takes the default of the board
    option’s definition.
2.  Where the default is a function, core calls it with `CoreApi`.
    Mounts that need the same default at once share one call.
3.  Core sets each value with its command `set_option`, of the origin
    `blockr.core`.
4.  While the mount lasts, core adds again each board option that a
    delta removes.

Where a board option does not go onto the board, as where its default
fails:

- Core logs why, and raises a notification of the code
  `board_option_failed` about the board option, once for the board.
- A block’s UI or a plugin’s UI that requires the board option does not
  draw. Core raises a notification of the code `module_failed` about the
  block or the plugin, which names the board options that the module
  lacks.
- A board option’s UI does not draw, and the notification about the
  board option says why.
- A mount of a block’s output asks R for nothing, and the host’s
  `error()` gives why.
- A module that has drawn ends where a delta removes the board option
  and core cannot put it on the board again.

### The user’s picks

A board option whose definition has `scope: "user"` keeps its value with
the user, rather than with the board ([Board options that stay with the
user](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.13#board-options-that-stay-with-the-user)).
Core keeps the user’s pick in the browser’s local storage, with the
version of the value’s shape, in
[`user-picks.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/user-picks.ts):

1.  Something other than core sets the board option’s value, such as its
    UI, a command or the assistant. Core keeps the value as the user’s
    pick, under a key such as
    `blockr/board_option/blockr.core/dark_mode`.
2.  A mount puts the pick on each board that opens in that browser, in
    place of the default.
3.  Something other than core removes the value, and core forgets the
    pick, so that the default applies again.

Core stores nothing for a default that it puts on the board, so that a
default that reads the system’s preference follows that preference. A
pick of an earlier version of the shape goes through the board option’s
`migrate`. Core leaves a pick of a later version alone, and takes the
default. It forgets a pick that the board refuses, or whose migration
fails, and logs it.

## Where a module cannot draw

Where a module cannot draw, core leaves its element empty, so that the
frontend alone says where the failure shows. The page and the block’s
evaluation carry on. Core logs why, and raises a notification of the
code `module_failed`, which names the module and its package:

| A module that cannot draw | What the notification concerns | How long it holds |
|----|----|----|
| A block’s UI module that fails to load, that core refuses, that throws in `render()`, or that lacks a board option | The block | Until the next board opens, or the block leaves the board |
| A renderer that fails to load, that core refuses, or that throws in `render()` | The block, naming the renderer | Until the next board opens, or the block leaves the board |
| A board option’s UI that throws in `render()` | The board option | Until the next board opens |
| A plugin’s UI that throws in `render()`, or that lacks a board option | The plugin | Until the next board opens |

The mounts of one block that fail raise one notification, however many
there are. Where the frontend cannot draw, the page’s element shows why
instead, as [Starting the
page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#what-the-page-shows-where-core-cannot-start)
has it.

## How long a mount lasts

A mount lasts until the frontend calls the cleanup that the mount call
returned. Core ends a mount earlier in two cases:

- Another board opens. Core aborts the board’s signal, which ends every
  mount of the board before. The mount calls of that board’s `CoreApi`
  throw from then on.
- The block leaves the board, for the mount of a block’s UI or of its
  output.

As a mount ends, core does four things:

- Where the module has a host, core stops the host, which then follows
  the board no more. Core withdraws the notifications that the module
  raised through the host’s `notify()`.
- It stops keeping the mount’s board options on the board.
- It aborts the module’s signal, and runs the cleanup that `render()`
  returned. Where `render()` resolves with a cleanup after the mount
  ended, core runs the cleanup at once.
- It empties the element.

Everything that a module draws from is core’s: the state is the store’s,
and the status the scheduler’s. The answers to requests, each block’s
last output and its parameters are what core keeps for the board. So a
mount that starts again draws without asking R anew. A frontend may also
mount a block’s UI or output in several places at once. What goes with a
mount is the module’s own state on screen, such as a scroll position or
text not yet submitted. So a block’s UI or a board option’s UI submits
an edit still pending as it unmounts. The host of a block’s UI takes
that submit while the board holds the block. The host of a board
option’s UI takes it until another board opens.

| What | How long it lasts |
|----|----|
| What the loader imported, and the stylesheets on the page | The page |
| `CoreApi`, the answers to requests, and what core keeps of each block’s output | One board, until the next board opens |
| A mount, with its host | Until its cleanup runs, or core ends it |
| A renderer’s mount within the mount of an output, with its host | Until an output names another renderer, or the mount of the output ends |

## The modules

### Loading

- **Entry point:** `createLoader()` of
  [`load.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/load.ts),
  which
  [`srcts/mount/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/mount)
  offers, and which
  [`start()`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
  of `srcts/core` calls once per page.
- **Data:** what each URL resolved with, or why it failed, and each
  stylesheet that it put on the page.
- **Calls:** the browser’s `import()`, and a `<link>` element for each
  stylesheet. It asks the start of core which version of each package R
  runs now, and which modules packages offer each other, as R’s latest
  reply to `hello` names them.
- **Tests:**
  [`load.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/load.test.ts).
- **Reference:**
  [`ModuleError`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#moduleerror),
  why core cannot use a module.

### The mounts

- **Entry point:** `createMounts()` of
  [`block.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/block.ts),
  which `createCore()` calls for each board that opens. Its
  `mountBlock()`, `mountOutput()` and `mountOption()` are those of
  `CoreApi`. They call `mountOutput()` of
  [`output.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/output.ts)
  and `mountOption()` of
  [`option.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/option.ts).
- **Data:** for the board, what core keeps of each block’s output, the
  answers to requests in
  [`answers.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/answers.ts),
  and the defaults of board options that core is resolving. For each
  mount, the host, the module’s cleanup and the board options that it
  keeps on the board.
- **Calls:** the store, the command registry, the scheduler, the loader
  and the notifications of the board. It measures the element of each
  output with `domMeasure()` of
  [`measure.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/measure.ts),
  and keeps the user’s picks with
  [`user-picks.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/user-picks.ts).
- **Tests:** the tests in
  [`block.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/block.test.ts)
  sit under `loading`, `board options`, `the host`, `a mount` and
  `a request`. Those in
  [`output.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/output.test.ts)
  sit under `asking`, `what core keeps`, `board options`,
  `the renderer`, `a request`, `on screen` and `a mount`. Those in
  [`option.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/option.test.ts)
  sit under `the host`, `a mount` and
  `a board option that keeps its value with the user`. The tests in
  [`measure.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/measure.test.ts),
  [`user-picks.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/user-picks.test.ts)
  and
  [`answers.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/answers.test.ts)
  cover what the mounts use. The tests under `core's notifications` in
  [`notifications.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/notifications.test.ts)
  show what core raises where a module cannot draw.
- **Reference:** the [mount calls of
  `CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimountblock),
  and what each module exports,
  [`BlockModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockmodule),
  [`OutputModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputmodule)
  and
  [`OptionModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionmodule).

### The plugins that run

- **Entry point:** `runPlugins()` of
  [`plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.ts),
  which `createCore()` calls for each board that opens.
- **Data:** for the board, the board options that the class of each
  plugin requires, and whether the plugins have started. While a
  plugin’s UI is mounted, it notes which plugin the element holds, in a
  map from which `createCore()` tells whether an output is on screen.
- **Calls:** the store, for the plugin classes that packages registered,
  and the mounts, which keep the board options of the classes on the
  board.
- **Tests:** the tests in
  [`plugins.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.test.ts)
  under `the plugins that run` and `mounting a plugin's UI`, and those
  in
  [`start.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.test.ts)
  under `the frontend and the plugins`.
- **Reference:**
  [Plugins](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.md),
  with
  [`PluginModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#pluginmodule)
  and
  [`FrontendModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#frontendmodule).

### The page’s frontends

- **Entry point:** `pageFrontEnds()` of
  [`frontends.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/frontends.ts),
  which `startPage()` hands to
  [`start()`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts).
- **Data:** the frontend that draws the open board, with its signal and
  its cleanup.
- **Calls:** the `render()`, `show()` and `advanced()` of the frontend’s
  module, and `showError()` of
  [`srcts/mount`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/mount).
- **Tests:** the tests in
  [`start.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.test.ts)
  under `the frontend and the plugins`.
- **Reference:**
  [`FrontendModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#frontendmodule).
