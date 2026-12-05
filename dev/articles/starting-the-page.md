# Starting the page

This guide follows the first of the three flows that [the overview of
core’s
client](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/client.md)
names: from `startPage()` until the plugins have started. Core starts
the page in an order that serves two ends. Nothing is evaluated or drawn
before every plugin class and board option is registered. The blocks
that the frontend first shows are evaluated first.

The design page [Drawing the
board](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#starting-the-page)
gives that order. Its section [Opening a
board](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#opening-a-board)
gives how core starts again for each board that opens later. The flow’s
source is
[`srcts/core/start.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts),
whose head comment lists every step. Its tests are in
[`srcts/core/start.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.test.ts).

## The page that R serves

The app that
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
returns makes its page for each request, in `serve_page()` of
[`R/utils-serve.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/R/utils-serve.R).
The page holds:

- The import map, which resolves the imports that every module shares,
  such as `@blockr/core/react`, `@blockr/ui` and `react`, to the files
  of core and of blockr.ui.
- The stylesheet of blockr.ui, and then core’s, `blockr-core.css`.
- Links in its head to the files that the page imports as it starts,
  from `preload.json`, so that the browser fetches them at once.
- The element `blockr-page`, which holds the loading note from the
  start, so that the page shows it before core’s code has loaded.
- A module script that imports `startPage()` from core’s runtime,
  `blockr-core.js`, and calls it with that element.

For a block that
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
serves alone, the script passes `alone: true` too. In Shiny’s test mode,
as shinytest2 starts an app, the script also imports `blockrTest()` from
core’s module for end-to-end tests. The script puts what `blockrTest()`
returns on `window`, as `blockrTest` ([Test
mode](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Test-mode.md)).

## How the page starts core

The function `startPage()` of
[`srcts/page/page.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/page/page.ts)
keeps the loading note that R’s page holds. It puts one into an element
that holds no element. It then calls [`start()` of
`srcts/core/start.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
with what the page gives core:

- The Shiny transport of
  [`srcts/transport/shiny.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/transport/shiny.ts),
  which carries the protocol’s messages.
- The page’s frontends, `pageFrontEnds()` of
  [`srcts/core/frontends.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/frontends.ts),
  which draw each board’s frontend in the element. Beside them, it
  passes the card in which core draws a block that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  serves alone, from
  [`srcts/page/alone.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/page/alone.ts).
- An import of core’s OpenTelemetry module, which core calls only where
  the blockr options have the page send its log records or its spans to
  a collector.
- A function that shows why core cannot start: it writes why into the
  element, and logs it.

The function
[`start()`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
returns at once, with three members:

- The promise `ready`, which resolves with `CoreApi` once the first
  board is open and its frontend has rendered, or rejects with why core
  could not start.
- The method `core()`, which gives the `CoreApi` of the board that is
  open. The module for end-to-end tests reads the board through it.
- The method
  [`stop()`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts),
  which ends what core started.

Before the client sends anything,
[`start()`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
creates what lasts as long as the page:

- The protocol’s client over the transport, `createClient()` of
  [`srcts/protocol/client.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/protocol/client.ts)
  ([The protocol’s
  client](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html#the-protocols-client)).
- The reader of blockr options, `createBlockrOptions()` of
  [`blockr-options.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/blockr-options.ts),
  which asks R for each blockr option once per page.
- The loader, `createLoader()` of
  [`srcts/mount/load.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/load.ts),
  which imports each module at the URL where R serves it, once per page.
- The migrations, `createMigrations()` of
  [`migrations.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/migrations.ts),
  which import the `migrate` of a block class’s UI module where a board
  needs it.
- The user’s picks of the board options that keep their value with the
  user, which the browser’s local storage holds.
- The counter of revisions, from which each board’s scheduler takes its
  revisions, so that a revision never goes back within the page.
- The span of the start, `start`, which runs from then on.

## The steps

R starts each session with a message of its own, and the protocol’s
client then sends `hello` ([The protocol’s
client](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html#the-protocols-client)).
From there, core takes these steps:

``` mermaid
sequenceDiagram
    participant R
    participant C as Core
    participant L as Loader
    participant S as Store
    participant SP as Storage plugin
    participant F as Frontend
    participant Sch as Scheduler
    participant P as Plugins
    R->>C: Starts the session
    C->>R: hello
    R->>C: The reply to hello
    C->>R: blockr_options
    R->>C: The blockr options' values
    C->>L: Imports the modules of plugin classes and board options
    L->>C: Their default exports, which core registers
    C->>SP: load()
    SP->>C: The text of a board and loaded(), or nothing
    C->>S: open()
    S->>C: What the store dropped
    C->>SP: loaded()
    C->>F: render()
    F->>Sch: Demands what it first shows
    C->>Sch: start()
    Sch->>R: Evaluates what is demanded
    C->>P: start()
```

1.  R replies to `hello` with what core needs before it draws a board
    ([The
    handshake](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md#the-handshake)).
    The reply holds the block registry, the app’s plugins, the board
    options, the locks and the opening board. It also says where R
    serves the modules that packages offer, and what the frontend reads
    of the arguments of
    [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md).
2.  Core checks that R speaks the same major of the protocol, and keeps
    the reply.
3.  Core asks R for ten blockr options, in one request (below).
4.  For the first board alone, core sets the page’s logger and its
    tracing up from four of those blockr options. The logger then writes
    the lines that core held until then.
5.  Core creates the store, the notifications of the board, the command
    registry and the board actions. Each ends as the next board opens.
6.  Core imports the module of the class of each of the app’s plugins,
    and the module of each board option that the reply names. Meanwhile,
    it loads the module that the blockr option `board_action_menu`
    names, which draws the menus of board actions.
7.  Core registers the default export of each module under the id that
    the reply gives it. A board option goes into the store’s
    [`options`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#options),
    and a plugin class into the store’s
    [`plugins`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#plugins).
    The board actions and the roles of a plugin class go into the board
    actions, and its commands into the command registry. Core refuses a
    plugin class that disagrees with its plugin’s entry in the reply
    about whether R runs the plugin as the app’s frontend or as its
    storage plugin ([Registering a
    class](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#registering-a-class)).
8.  Core chooses the board action that plays each role: the one that the
    blockr option `board_actions` picks for the role, or else the role’s
    default.
9.  Core creates the scheduler and
    [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi).
    The scheduler sends R nothing yet.
10. Unless the load lock is on, core calls the
    [`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload)
    of the app’s storage plugin, where the app has one. It may resolve
    with the text of a board to open in place of R’s, such as the board
    that the page’s URL names. It resolves with that text in an object,
    which may also hold a function `loaded()` (step 13). While it runs,
    [`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload)
    can send R a request through
    [`CoreApi.request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapirequest),
    though no board is open yet, as long as the request reads no blocks.
    The storage plugin of blockr.storage asks R there which backend to
    use.
11. Some blocks of that board may hold their state in an older version
    than their class’s. Core imports the UI module of the class of each
    such block, for the class’s `migrate`.
12. The store opens the board with
    [`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen).
    As it opens, core adds the board options that the classes of the
    app’s plugins require. Core also calls the
    [`onChange()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optiononchange)
    of each board option that has one, with the board’s value, so that
    `dark_mode` switches the page to the mode that the user picked.
13. If
    [`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload)
    resolved with a function `loaded()` in step 10, core calls it. It
    passes whether the board that opened is the one that
    [`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload)
    named. So the storage plugin of blockr.storage holds the record that
    the page’s URL names as open only if that record’s board opened.
14. Where the store dropped anything as the board opened, core raises a
    notification that names it.
15. Core takes the app’s frontend: the plugin whose class has
    `frontend`, such as core’s basic frontend.
16. Once the board options that the frontend requires are on the board,
    core calls the frontend’s
    [`render()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#frontendmodulerender)
    ([The
    frontend](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#the-frontend)).
17. Core starts the scheduler with
    [`start()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulerstart),
    once `render()` has returned, or resolved where it is async. So the
    scheduler sends R nothing before that, and the blocks that the
    frontend demanded within `render()` are evaluated first.
18. Core calls the
    [`start`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#pluginclassstart)
    of each plugin whose class has one, in the order of the app’s
    plugins. So what the frontend first shows comes before what the
    plugins ask for as they start.
19. The promise `ready` resolves with `CoreApi`, and core records the
    span of the start.

The function `boot()` in `start.ts` takes steps 3 to 18, for the page’s
start and for each board that opens later. Within it, `register()` takes
steps 6 and 7, `askStorage()` takes step 10, and `tellOpened()` takes
step 13. The app’s plugins run through `runPlugins()` of
[`plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.ts),
which `createCore()` calls. It adds the board options of step 12, and
calls the `start` of step 18 ([How core runs the app’s
plugins](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#how-core-runs-the-apps-plugins)).

### The blockr options that core reads as it starts

Core reads all ten blockr options at once, so `createBlockrOptions()`
asks for them in one `blockr_options` request ([Blockr
options](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md#blockr-options)).
Core hands each value to the code that reads it, as R sent it. That code
converts and checks the value, and takes a fallback of its own where
nothing sets the blockr option.

| Blockr option | What reads it |
|----|----|
| `evaluation_queue`, `background_evaluation_delay`, `gate_visibility` | The scheduler. |
| `rand_id` | The command registry and `CoreApi.mintId()`, which mint ids in the shape that it names. |
| `log_level`, `logger`, `otel_client_endpoint`, `otel_client_service_name` | The page’s logger and its tracing. |
| `board_actions` | The choice of the board action that plays each role. |
| `board_action_menu` | The choice of the module that draws the menus of board actions, which core loads in step 6. |

### What the page shows where core cannot start

Core opens no board where it cannot start safely. The page then shows
why in its element, in place of the board:

- R replies `error` to `hello`, or speaks another major of the protocol.
  For another major, the protocol’s client sends R nothing more, and the
  page says to reload it.
- R cannot give a blockr option that core reads as it starts, or the
  scheduler, the command registry or the page’s logger refuses the
  value.
- The module of a plugin class or of a board option fails to load, or
  core refuses what it defines. Core refuses a plugin class that
  disagrees with R about whether its plugin is the app’s frontend or its
  storage plugin, as step 7 says. The page names each such module with
  its package. Saving a board that opened without the module would lose
  what the board holds for its plugin or board option.
- The module that `board_action_menu` names cannot draw the menus, or
  `board_actions` picks a board action that cannot play its role. Both
  blockr options hold for every board that the app opens.
- The store refuses the opening board that R sent. The page shows the
  store’s reasons, for the deployment to fix.

Where the frontend cannot draw, the board opens, but the page shows why
in place of the frontend ([The
frontend](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#the-frontend)).

The storage plugin’s
[`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload)
may fail too. It may reject, resolve with something other than an object
that holds the text of a JSON board, or name a board that fails to open.
Core then opens the board that R sent, and raises a notification of why
about the storage plugin, of the code `board_open_failed`. If
[`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload)
resolved with a function `loaded()`, core calls it in step 13 to say
that the board did not open. If `loaded()` throws, core logs why and
raises a notification of the code `loaded_failed` about the storage
plugin, and the page goes on. Where a plugin’s `start` throws, the page
and the other plugins go on ([What fails, and what the user
learns](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#what-fails-and-what-the-user-learns)).

## A block that `serve()` serves alone

A block that
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
serves alone comes as a board of one block, which no frontend draws
([Data passed to
`serve()`](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.3#data-passed-to-serve)).
R’s reply names no plugin for it. Its `bound` names the inputs that R
binds itself to the data that
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
was given. Core takes the same steps, with five differences:

- In step 6, core loads no module for the menus of board actions, since
  no menu shows. It closes at once each menu that a module opens.
- In step 8, core takes no picks of `board_actions`, so that core’s own
  board actions play core’s roles.
- In step 10, core calls no
  [`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload),
  and opens the board that R sent.
- In step 12, core adds no board options for plugins. The board still
  takes `dark_mode`, as every board does.
- In steps 15 to 17, core draws no frontend. It draws the block in its
  card, and the card demands the block. Core starts the scheduler once
  the card has mounted the block.

The card’s code is in
[`srcts/page/card.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/page/card.tsx).
The build bundles it into a file of its own, the block file, which
core’s runtime loads only as it first draws the card
([`srcts/page/alone.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/page/alone.ts)).

## Starting again for a board that opens later

A plugin opens another board through the store’s
[`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen)
that `CoreApi` gives ([Opening a
board](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#opening-a-board)).
Core then starts again in place, with no reload, in `reopen()` of
`start.ts`:

1.  The store on the page checks the board as it would open it. Where it
    refuses the board, the page stays as it was. Core tells the user why
    with a notification of the code `board_open_failed`, or hands that
    to the notifier that the caller of
    [`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen)
    passed, and
    [`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen)
    rejects with the reason.
2.  One abort ends everything that core runs for the board on the page.
    That includes the frontend and what it mounted, every plugin that
    runs, the store with its undo history, the command registry and the
    scheduler with its demands.
3.  Core sends another `hello`. R takes it as a fresh start of the
    session, and drops every result and request of the board before
    ([Opening a
    board](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md#opening-a-board)).
4.  Once R has answered it, core takes the steps above from step 3 on,
    but for steps 10 and 13. It asks R for no blockr option again, since
    it keeps each for the page, and it keeps the page’s logger. It opens
    the board given, or where
    [`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen)
    was given no text, the board of R’s reply.

Where that board fails to open after all, core opens the board before
again in the new store, raises a notification of why, of the code
`board_open_failed`, and
[`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen)
rejects with the reason. Openings run one at a time.

Only what is fixed for the page outlives an opening: the code and the
stylesheets that have loaded, the page’s element, the transport with its
session, the protocol’s client, the blockr options that core has read,
the locks, the migrations that core imported, and the counter of
revisions.

## A later session

R may start a new session while the page lives, as after the server
ended the last one. The protocol’s client then sends `hello` again, and
core takes R’s reply in one of three ways:

- Where R speaks another major of the protocol, core stops, as for the
  first reply.
- Where the reply names a package at another version than the page
  loaded, core raises a notification that asks for the page to be
  reloaded. Core goes on with the reply that it used before, and the
  loader does not import any module of that package beyond those that it
  has imported already ([Loading a
  module](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html#loading-a-module)).
- Otherwise, core goes on with the new reply.

Core then calls the scheduler’s `session()`, which gives every block a
new revision ([A new session and the
end](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html#a-new-session-and-the-end)).
Core keeps the board that it holds, with its undo history.

## Spans

Core records a span of the page’s start, `start`, and of each later
opening, `open`
([Tracing](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#tracing)).
Each holds a span for each of its steps:

| Span | From | Until |
|----|----|----|
| `hello` | The client sends `hello` | R replies |
| `modules` | Core starts to import the modules of step 6 | Core has registered them, and loaded the module that draws the menus |
| `storage.load` | Core calls the storage plugin’s [`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload) | It settles |
| `store.open` | Core calls the store’s [`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen) | It settles |
| `render` | Core calls the frontend’s `render()` | It returns or resolves |

Core notes each step as it happens, with `steps()` of
[`srcts/trace/steps.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/trace/steps.ts).
Core records the spans once the opening is done and the page’s tracing
is set up, since core sets the tracing up only in step 4. The span of a
later opening goes under the span that was active as the store’s
[`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen)
was called.

## The modules

### The page

- **Entry point:**
  [`srcts/page/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/page),
  whose `startPage()` the page imports from core’s runtime,
  [`srcts/runtime/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/runtime).
- **Data:** none of its own. The page’s element holds the loading note
  until a frontend draws.
- **Calls:** the start of core, the page’s frontends and the loading
  note from
  [`srcts/core`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/core),
  the Shiny transport, and `showError()` from
  [`srcts/mount`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/mount).
- **Tests:** the tests in
  [`start.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.test.ts)
  that call `startPage()` show the loading note, and what the page shows
  where core cannot start. The tests in
  [`card.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/page/card.test.tsx)
  draw a block that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  serves alone in its card.
- **Reference:** none. Only the page that R serves calls `startPage()`,
  so no entry of the reference exports it.

### The start of core

- **Entry point:** [`start()` of
  `start.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts),
  which
  [`srcts/core/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/core)
  offers.
- **Data:** what lasts as long as the page, as above. It also keeps the
  first reply to `hello`, whose locks hold for the page, and the latest
  reply that it adopted, with the version of each package that the page
  loaded. For the board that is open, it holds the store, the scheduler,
  `CoreApi`, the notifications of the board, and the controller whose
  abort ends them.
- **Calls:** the protocol’s client, the store, the command registry, the
  board actions, the scheduler, the loader, the logger and the tracing.
  Within
  [`srcts/core`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/core),
  it calls `createCore()` of
  [`core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/core.ts),
  which makes `CoreApi` and runs the plugins through
  [`plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.ts).
  It also creates the notifications of the board, with
  `createNotifications()` of
  [`notifications.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/notifications.ts),
  and uses the reader of blockr options and the migrations.
- **Tests:**
  [`start.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.test.ts)
  plays R over a transport whose replies each test sends. Its tests sit
  under `starting the page`, `a board opened later`, `board options`,
  `the frontend and the plugins`, `a later session`,
  `the menus of board actions`, `a block that serve() serves alone` and
  `the spans of the page's start and of each opening`. The tests in
  [`blockr-options.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/blockr-options.test.ts)
  read blockr options, and those in
  [`plugins.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.test.ts)
  run plugins.
- **Reference:** [Core
  API](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.md),
  what
  [`start()`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
  hands the frontend and the plugins, and
  [Plugins](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.md),
  the plugin classes whose modules it registers and whose `render()` and
  `start` it calls. The `CoreApi` for tests,
  [`stubCore()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#stubcore),
  starts core through the same
  [`start()`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts),
  with R played from the protocol’s fixtures.
