# The client of blockr.core

The client of blockr.core is the TypeScript in `srcts/`. It holds the
board in the browser, draws it, and has R evaluate what the page shows.
Its build writes the files that the page loads into `inst/js`. It also
writes into `inst/types` the package that other packages build and test
against ([The build and the
tests](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.md)).

This guide lists core’s guides and maps the source. Each of core’s other
guides covers some of the modules. For each module, it names the entry
point, the data that the module holds, the modules that it calls and the
tests that show how it behaves. The [TypeScript
reference](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/index.md)
holds the signatures, so the guides link it rather than repeat it. The
guides link the design pages of [State in
JS](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1) whose
behavior they explain. They take the code and the tests as their source
for what the client does.

## Core’s guides

Beside this overview, each of core’s guides follows a flow or covers
some of the modules:

- [Starting the
  page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.md)
  follows the first flow, from `startPage()` until the plugins have
  started.
- [Editing the
  board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/editing-the-board.md)
  follows the second flow, from a control’s `submit()` or a board action
  until the scheduler has raised the revision of each block whose recipe
  changed.
- [Evaluating a
  block](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.md)
  follows the third flow, from a frontend’s demand until core mounts the
  block’s output. It covers the scheduler, the protocol’s client and the
  Shiny transport.
- [Core API and the
  hosts](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.md)
  covers what core gives frontends and plugins, `CoreApi`, and what it
  gives the modules that it mounts for a block or a board option, the
  hosts.
- [Mounting
  modules](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.md)
  covers how core loads and mounts the modules of block classes, board
  options, plugin classes and renderers, and how long each mount lasts.
- [Plugins and the basic
  frontend](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.md)
  covers what a plugin class defines and how core runs the app’s
  plugins. It then follows how core’s basic frontend draws the page, and
  how core’s Edit board plugin edits the board.
- [The UI modules of block classes and board
  options](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.md)
  covers the UI modules of core’s block classes and of its board
  options, and the board options themselves.
- [The store, deltas and
  steps](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.md)
  covers the store, how it applies, checks and undoes a step, how it
  opens and saves a board, and the graph of a board’s links.
- [The command
  registry](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.md)
  covers commands, how the registry runs a command alone or in a batch,
  and core’s commands.
- [Board
  actions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.md)
  covers board actions, their menus, quick actions and advanced actions,
  the roles, and core’s board actions.
- [Storage](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.md)
  covers what a storage plugin gives a frontend, and core’s storage
  plugin, whose controls Save and Open save a board as a file and open
  one.
- [Logging and
  tracing](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/logging-and-tracing.md)
  covers the page’s log, the logger that writes its lines out, and the
  spans that core records, with core’s OpenTelemetry module.
- [The React SDK, the binding and the
  controls](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.md)
  covers what core gives the UIs of modules to draw with and to bind
  their inputs with, and the helpers for ids and the general helpers.
- [The build and the
  tests](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.md)
  covers how the build writes `inst/js` and `inst/types`, the build
  preset, the stubs, and how core’s tests run.

## The source

Each directory of `srcts/` is a module. A lint rule in
[`eslint.config.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/eslint.config.ts)
has every file outside a module import it through its `index.ts`, so the
`index.ts` of a module names what it offers. The directories `types/`
and `testing/` are the exceptions, since they hold only declarations and
the helpers of core’s own tests. The comment at the head of each
`index.ts` says what the module holds.

### The page and the start of core

| Directory | What it holds |
|----|----|
| [`runtime/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/runtime) | Core’s runtime, which the page imports: `startPage()`, the protocol’s client and the Shiny transport. |
| [`page/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/page) | The page that R serves: `startPage()`, which starts core in the page’s element, and the card in which core draws a block that [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md) serves alone. |
| [`core/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/core) | What core gives frontends and plugins, `CoreApi`, the order in which core starts the page and starts again for each board that opens, and how it runs the app’s plugins, its frontend among them. It also holds the notifications of the board, the blockr options that core reads, the requests of plugins, and the migrations of the states of block classes. |

### The board

| Directory | What it holds |
|----|----|
| [`store/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/store) | The store, which holds the board and applies every change to it as a delta, with opening, checking and saving a JSON board, the undo history, the locks and the ids that core mints. |
| [`commands/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/commands) | The command registry, through which every edit runs, with core’s commands. |
| [`actions/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/actions) | Board actions, with core’s own, their quick actions and advanced actions, the menus of board actions, core’s dialog and the roles. |
| [`graph/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/graph) | The graph of a board’s links, which the store and the scheduler share. |

### Evaluation

| Directory | What it holds |
|----|----|
| [`scheduler/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/scheduler) | The scheduler, which keeps the revision and the status of each block, and has R evaluate what is demanded. |
| [`protocol/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/protocol) | The wire protocol: its messages, as [`inst/protocol/README.md`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md) gives them, and the protocol’s client, which sends them to R. The client sends each session’s `hello` itself, and the scheduler and the reader of blockr options send their requests through it. |
| [`transport/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/transport) | The Shiny transport, which carries the protocol’s messages between the client and R on the page. |

### Modules and plugins

| Directory | What it holds |
|----|----|
| [`mount/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/mount) | Loading the modules of packages once per page, and mounting a block’s UI, a block’s output and a board option’s UI, each with its host. |
| [`modules/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/modules) | Core’s modules, each in a directory of its own: the UI modules of core’s block classes and board options, the renderers of its output classes, its basic frontend, its Edit board plugin, its storage plugin, the module that draws the menus of board actions, and the module for end-to-end tests. The build writes each into a file of its own. |
| [`options/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/options) | Core’s board options, `n_rows` and `dark_mode`, with the schemas of their values. |
| [`storage/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/storage) | Core’s storage plugin, which saves a board as a file that the browser downloads, and opens a file that the user picks. |

### What core draws

| Directory | What it holds |
|----|----|
| [`card/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/card) | What the card of a block that [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md) serves alone shares with the cards of the basic frontend. |
| [`ui/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/ui) | What the basic frontend, the Edit board plugin and the forms of core’s board actions draw with. |
| [`picker/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/picker) | The block picker, the form that adds a block of a class from the block registry, and what the other forms of board actions share with it. |
| [`icons/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/icons) | The icons of Lucide that core’s UIs draw. |

### What core ships to packages

| Directory | What it holds |
|----|----|
| [`types/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/types) | The types that the modules of packages are written against: the hosts, `CoreApi`, the board, the block registry and core’s outputs. |
| [`react/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/react) | Core’s React SDK, `@blockr/core/react`: the hooks through which a component follows its host or `CoreApi`, and the helpers that make a module or a renderer from a component. |
| [`components/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/components) | The components that core offers modules written in React, `@blockr/core/components`, such as the block icon and the status dot. |
| [`binding/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/binding) | The binding of a control to one value, `@blockr/core/binding`. |
| [`controls/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/controls) | The inputs for modules written without React, `@blockr/core/controls`. |
| [`ids/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/ids) | The helpers for the ids of what packages define, `@blockr/core/ids`: how a message names an id, and whether a value holds one. |
| [`util/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/util) | The general helpers, `@blockr/core/util`: helpers for plain data, for errors and for the text of messages, and two that move a JSON file between the page and the user’s disk. Core’s own code uses them too. |
| [`stubs/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/stubs) | A stub of each host and a `CoreApi` for tests, `@blockr/core/stubs`. |
| [`import-map/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/import-map) | The imports that the page resolves through its import map. |
| [`build/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/build) | The build of core’s client, and what core ships to the builds of packages, `@blockr/core/build`: the build preset and `typeSchemas()`. |

Beside the directories,
[`srcts/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/index.ts)
is the entry `@blockr/core`. It exports types alone: those of `types/`,
and those of other modules that packages write against, such as the
store’s.

### Logs, traces and what the modules share

| Directory | What it holds |
|----|----|
| [`log/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/log) | The page’s log lines: the log that core and the modules of packages write through, the logger that writes the lines out, and how core sets it up as the page starts. |
| [`trace/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/trace) | Core’s spans, the `traceparent` that a request carries, and how core sets the page’s tracing up as the page starts. |
| [`otel/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/otel) | Core’s OpenTelemetry module, which core imports only where the page sends its log records or its spans to a collector. |
| [`internal/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/internal) | What the client’s modules share and core keeps to itself: helpers for plain data, for the text of messages and for errors, what raises the notifications of the board, the keyboard’s shortcuts and the validator of a JSON Schema. It passes on the helpers of `ids/` and `util/` as well, so that core’s code imports every helper from one place. |
| [`testing/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/testing) | The setup and the helpers of core’s own tests. |
