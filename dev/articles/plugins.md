# Plugins and the basic frontend

This guide covers the plugins of core’s client: what a plugin class
defines, how core runs the app’s plugins on each board, and how core’s
basic frontend draws the page. It also covers core’s Edit board plugin,
which every frontend places as it places any plugin with a UI. [The
overview of core’s
client](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/client.md)
lists the other guides. Core’s storage plugin, and the storage controls
that a frontend draws, have a guide of their own,
[Storage](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.md).
What core gives a plugin, `CoreApi`, has a guide of its own too, [Core
API and the
hosts](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.md).

The design page
[Plugins](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12)
gives what a plugin is, in R and in the client. [Drawing the
board](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#cores-basic-frontend)
gives what the basic frontend draws. [The Edit board
plugin](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.15)
gives what that plugin shows. Core runs the plugins in
[`srcts/core/plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.ts),
and draws the frontend in
[`srcts/core/frontends.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/frontends.ts).
The basic frontend is in
[`srcts/modules/basic`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/modules/basic),
and the Edit board plugin in
[`srcts/modules/edit-board`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/modules/edit-board).
The last section names the tests of each.

## What a plugin class defines

A plugin extends a board as a whole, as the DAG does, or a frontend,
which draws the page. An app runs at most one plugin of each plugin
class. So a plugin is named by the id of its class, which holds the
class’s package and its id within the package, as
`{ package: "blockr.dag", id: "dag_plugin" }`.

### The app’s plugins

The app says which plugins run, not the board. In R, a package lists
each of its plugin classes with its constructor, its id, its name and
its module
([`new_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)).
The function
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
takes the app’s plugins in `plugins`, as rows that give each class by
its package and its id. The rows default to
[`available_plugins()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md),
a row for each plugin class that the available packages list.

R calls the methods of each class on the plugin that the class’s
constructor makes. It sends what they give in its reply to `hello`, in
an entry for each of the app’s plugins, in the order of the rows:

- The package, the id and the name of the class, such as “Document”,
  which titles the plugin’s section or panel.
- The version of the shape of the plugin’s state, which the class’s
  method of
  [`plugin_version()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  gives.
- The board options that the plugin reads, which the class’s method of
  [`plugin_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  names.
- Where R serves the module of the class.

R keeps the functions that the class’s method of
[`plugin_requests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/request-types.md)
gives, and answers the plugin’s requests with them ([A plugin’s
requests](#a-plugins-requests)).

Core lists three plugin classes of its own, and none of them keeps any
state:

| Plugin class | What it is | Its module |
|----|----|----|
| Basic frontend, `basic_frontend_plugin` | The frontend that draws the page, which an app runs unless another of its rows is a frontend | `inst/js/basic.js`, from `srcts/modules/basic` |
| File storage, `file_storage_plugin` | The storage plugin that saves a board as a download and opens an upload, which an app runs unless another of its rows is a storage plugin | `inst/js/file-storage.js`, from `srcts/modules/file-storage` |
| Edit board, `edit_board_plugin` | The plugin that adds blocks, links and stacks, which an app runs unless its rows leave it out | `inst/js/edit-board.js`, from `srcts/modules/edit-board` |

R refuses rows that then hold no frontend, two frontends or two storage
plugins.

### The module of a plugin class

A package defines each plugin class in the client, in a module of the
class’s own, which exports two things:

- The major of core’s JS API that the module was built against, as
  `export const api = 1`, which core checks as it loads the module.
- As its default, the class’s
  [`PluginClass`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#pluginclass)
  without its id.

As each board opens, core registers the module’s default export under
the id that R gives the class, with the store’s
[`plugins`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#plugins)
([steps 6 and
7](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-steps)).
So the class’s definition in the client and the class in R meet at the
id.

A class sets any mix of these members:

- Its plugin’s state, in
  [`state`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#property-pluginclassstate):
  the schema, the default, and the functions that the store calls to
  keep the state current ([A plugin’s state](#a-plugins-state)).
- A UI, in `ui`, which is a
  [`PluginModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#pluginmodule).
  Every frontend places it, through `CoreApi.mountPlugin()`.
- A frontend, in `frontend`, which is a
  [`FrontendModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#frontendmodule)
  that draws the page ([The frontend](#the-frontend)).
- A storage, in `storage`, which gives the storage controls that every
  frontend draws, and may name a board to open as the page starts
  ([Storage](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.md)).
- Commands, in `commands`, which change the state of its plugin, and
  which core registers with the command registry.
- Board actions and roles, in `boardActions` and `roles`, which core
  registers with the board actions. Menus offer a class’s board actions
  after core’s own.
- What runs while the plugin runs on the open board, in
  [`start`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#pluginclassstart)
  ([How core runs the app’s plugins](#how-core-runs-the-apps-plugins)).

A plugin whose class has `frontend` is a frontend, and one whose class
has `storage` is a storage plugin. A class may set none of `ui`,
`frontend` and `storage`, for a plugin without a place on the screen. A
class names no board options. Its method of R’s
[`plugin_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
names those that its plugin reads, as the basic frontend’s names
`dark_mode`.

### Registering a class

The store’s
[`plugins.register()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#pluginsregister)
checks each class as core registers it, in
[`registrations.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/registrations.ts).
It throws for:

- An id that is not named as R names a plugin class: a package, and an
  id that ends in `_plugin`.
- A class whose id is registered already.
- A member of the wrong kind, as a module written without types may
  give. Examples are an `update` outside `state`, a `ui` or a `frontend`
  without a `render()` function, and a `storage` without a `controls()`
  function.
- A state without a schema and a default, or a default that fails the
  schema.

Core also refuses the whole class where the command registry refuses one
of its commands. It does the same where one of the class’s board actions
breaks a rule of board actions, or one of its roles a rule of roles. It
refuses a class, too, if the class disagrees with R about whether its
plugin is the app’s frontend or its storage plugin. In R, a plugin is a
frontend if its class extends `frontend_plugin`, and a storage plugin if
its class extends `storage_plugin`. R’s reply to `hello` says
`frontend: true` or `storage: true` in the entry of such a plugin. So
core refuses a class that has `frontend` if the plugin’s entry does not
say `frontend: true`, and a class that lacks `frontend` if the entry
does. It checks `storage` in the same way
([`plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.ts)).
Core then opens no board, and the page names the module and its package
([What the page shows where core cannot
start](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#what-the-page-shows-where-core-cannot-start)).

### A plugin’s state

A plugin keeps in the board what others may change, such as the DAG’s
positions ([A plugin’s
state](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#a-plugins-state)).
The board holds it in `plugins`, by the package of the plugin’s class
and then by the class’s id, as `{ "blockr.dag": { dag_plugin: … } }`. It
holds nothing for a plugin whose class has no `state`, such as core’s
three.

The class’s `state` gives the state’s schema and its default, and may
give a `migrate`, an `update` and an `afterStep`
([`PluginClass`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#property-pluginclassstate)).
The store keeps each plugin’s state current with them ([Board
updates](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.2#plugins)):

- As a board opens, the store keeps the state of each of the app’s
  plugins whose class has `state`, and migrates it with the class’s
  `migrate`. It gives each other plugin of the app whose class has
  `state` the class’s default ([Opening a
  board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#opening-a-board)).
- A change to a plugin’s state is a patch at a path within it
  ([Deltas](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#deltas)).
  Core’s command `set_plugin_state` takes such patches for any plugin,
  and the commands of a class take them for its own plugin.
- The store calls the class’s `update` with each delta that it applies,
  and the class’s `afterStep` once the last delta of a step is in. It
  applies the patches that they return in the same step ([Expanding a
  delta](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#expanding-a-delta),
  [What follows from a
  step](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#what-follows-from-a-step)).
- The store checks the state against the class’s schema after every
  change ([Checking the
  board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#checking-the-board)).

Under the board lock, only the commands of a class change the state of
its plugin, since `set_plugin_state` fails its preflight there ([Core’s
commands](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html#cores-commands)).
A plugin’s module follows the state through the store’s
[`subscribe()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storesubscribe),
or through
[`useBoard()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.html#useboard)
of core’s React SDK. So the module shows at once a change that another
plugin or an undo makes.

### A plugin’s requests

A plugin class that needs R gives its requests through its method of R’s
[`plugin_requests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/request-types.md)
([request
types](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/request-types.md)).
Code in the client sends one through
[`CoreApi.request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapirequest),
naming the plugin by the id of its class. Core then takes these steps,
in `pluginRequest()` of
[`requests.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/requests.ts)
([A plugin’s
requests](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#a-plugins-requests)):

1.  It checks that the app runs the plugin, and the request’s name, args
    and `reads`.
2.  It has the blocks that the request reads evaluated once, even where
    nothing demands them. Where one of them does not read `ready` then,
    the request rejects without going to R.
3.  It sends the request through the scheduler, with the blocks that it
    reads at the revisions that they then have ([Evaluating a
    block](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html#outputs-and-requests)).
4.  Where R replies `missing`, since a revision moved on before R ran
    the request, core has the blocks evaluated again and asks again. It
    gives up after the third time that R replies `missing`.
5.  It resolves with the answer as R wrote it, or with the file of a
    download.

Each condition of R’s reply raises a notification about the plugin,
which holds until R next replies to a request of the same name. A
request whose
[options](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Requests.html#requestopts)
pass a notifier hands the notifications to it instead. Core keeps no
answer of a plugin’s request, since a request may write. Core sends a
plugin’s request whether or not a board is open, so that the storage
plugin’s
[`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload)
can ask R as the page starts. While no board is open, it refuses a
request that reads blocks. The request’s span goes under the span that
was active as the caller called `CoreApi.request()` ([Logging and
tracing](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/logging-and-tracing.md)).

## How core runs the app’s plugins

Core runs the app’s plugins afresh on each board that opens ([Running a
plugin](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#running-a-plugin)).
The function `createCore()` of
[`core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/core.ts)
calls `runPlugins()` of
[`plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.ts)
for the board, which takes these steps:

1.  As the store opens the board, core puts on it the board options that
    the entry of each plugin names, and keeps them there until the next
    board opens ([The board options that a mount keeps on the
    board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html#the-board-options-that-a-mount-keeps-on-the-board)).
2.  Core draws the board with the app’s frontend, once the board options
    that the frontend’s class names are on the board ([The
    frontend](#the-frontend)).
3.  Once the frontend’s `render()` has returned, core calls the `start`
    of each plugin whose class has one, in the order of the app’s
    plugins. It calls each with `CoreApi`, the id of the plugin’s class
    and a signal, once the board options that the class names are on the
    board.
4.  A frontend places each plugin whose class has a `ui`, through
    `CoreApi.mountPlugin()`, as it draws the plugin’s place.
5.  As the next board opens, core aborts the signal of each plugin, and
    runs the cleanup that its `start` returned. The same abort ends each
    mount of a plugin’s UI.

The guide to starting the page shows where these steps fall among the
steps of an opening ([steps 12 to
18](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-steps)).
No change adds a plugin to the open board or removes one. So what core
runs for the plugins ends only as the next board opens, and that board
starts them again, with the state that it holds.

A frontend and a plugin read the app’s plugins through
[`CoreApi.plugins`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiplugins):

- Its `appPlugins()` gives the app’s plugins by the ids of their
  classes, each a
  [`Plugin`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#plugin)
  with its class’s name, in the order of the app’s plugins. It gives an
  empty map while no board is open.
- Its `pluginClass()` gives the definition of the class of a plugin that
  runs, and throws for a plugin that the app does not run.
- Its `storage()` gives the storage of the app’s storage plugin, or
  nothing where the app runs none
  ([Storage](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.md)).

A frontend places a plugin’s UI with
[`CoreApi.mountPlugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimountplugin),
in an element of its choosing, such as a section of the basic frontend
or a panel of the dock. The guide [Mounting
modules](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html#mounting-a-plugins-ui)
follows how core mounts the UI there, and how long the mount lasts.

### What fails, and what the user learns

A plugin’s `start` fails in two ways:

- A board option that the class names does not go onto the board, as
  where its default fails. Core then calls no `start` of the plugin, and
  logs why.
- The class’s `start` throws. Core logs it, and raises a notification of
  the code `plugin_start_failed` about the plugin, which names the
  package of its class and holds until the next board opens. The other
  plugins start all the same.

Where the plugin’s UI cannot draw, as where its `render()` throws or a
board option that the class names is missing, core leaves the element
empty, and raises a notification of the code `module_failed` about the
plugin ([Where a module cannot
draw](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html#where-a-module-cannot-draw)).
The basic frontend shows each notification about a plugin on the
plugin’s section, or as a toast for a plugin without one ([Where each
notification shows](#where-each-notification-shows)).

## The frontend

A frontend is a plugin whose class has `frontend`, a
[`FrontendModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#frontendmodule)
that draws the page ([The
frontend](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#the-frontend)).
An app runs exactly one, since R refuses rows that hold none or two. A
block that
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
serves alone runs no plugin, and core draws it in a card of its own ([A
block that `serve()` serves
alone](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#a-block-that-serve-serves-alone)).
The page’s frontends, `pageFrontEnds()` of
[`frontends.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/frontends.ts),
draw it in the page’s element, for each board that opens:

1.  Once the store has opened the board, core takes the app’s frontend.
2.  Once the board options that the frontend’s class names are on the
    board, core calls the frontend’s
    [`render()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#frontendmodulerender).
    It passes the page’s element, `CoreApi`, the id of the frontend’s
    class, a signal, and `args`.
3.  The element keeps the loading note while `render()` runs, since a
    frontend may ask R for something before it draws. Core removes the
    note once `render()` has returned, where the frontend left it.
4.  As the next board opens, core aborts the frontend’s signal, and runs
    the cleanup that `render()` returned. The element shows the loading
    note until the next frontend draws.

The `args` hold what the frontend reads of the arguments of
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md),
as the method of R’s
[`frontend_args()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
for the frontend’s class returned them. R’s reply to `hello` carries
them in `frontend`. So no board sets them, and every board that the app
opens gets the same. The basic frontend takes none.

In three cases, the page’s element shows why in place of the frontend:
the app runs no frontend, a board option that the frontend requires does
not go onto the board, or `render()` throws.

Beside `render()`, the module of a frontend may give two more members:

- A
  [`show()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#frontendmoduleshow),
  which core calls as a plugin asks to show a block or a plugin (below).
- An
  [`advanced()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#frontendmoduleadvanced),
  which shows an advanced action in the frontend’s own place, as the
  dock shows one in its sidebar. Core calls it unless the caller of the
  menu shows the advanced action in a place of its own ([Advanced
  actions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html#advanced-actions),
  [What a frontend
  gives](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#what-a-frontend-gives)).

### Showing a block or a plugin

A plugin asks the frontend to show a block or a plugin through
[`CoreApi.show()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapishow),
as the DAG shows a block as the user selects its node ([Showing a block
or a
plugin](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#showing-a-block-or-a-plugin)).
Core then takes these steps, in
[`core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/core.ts)
and
[`frontends.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/frontends.ts):

1.  It checks the board object: a block that the board holds, or one of
    the app’s plugins whose class has a `ui`. It throws for anything
    else.
2.  For a block, it gives the block focus.
3.  It calls the `show()` of the frontend’s module, where the module has
    one, with the board object, the page’s element and `CoreApi`.
4.  Its promise resolves once that `show()` has. Where that fails, it
    rejects with why, naming the frontend’s class, so that the plugin
    that asked hears of it.

Once the next board has opened, a call shows nothing.

### What a frontend offers other plugins

Beside showing a block or a plugin, a frontend draws the notifications
of the board,
[`CoreApi.notifications`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapinotifications),
as it chooses. It also sets which block has focus and which blocks and
plugins are on screen, for the other plugins to read, as [What the
frontend sets and the plugins
read](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#what-the-frontend-sets-and-the-plugins-read)
has it.

## Core’s basic frontend

Core’s basic frontend is the module of the plugin class
`basic_frontend_plugin` of blockr.core, in
[`srcts/modules/basic`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/modules/basic)
([Drawing the
board](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#cores-basic-frontend)).
Its default export is the class without its id, with a `frontend` that
has `render()` and `show()`. The class has no `state`, so the board
holds nothing for it. Its `frontend` has no `advanced()`, so core shows
in its dialog the advanced actions that the menus on the page open, such
as the block picker. The class’s method of R’s
[`plugin_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
names `dark_mode`, so core puts `dark_mode` on the board before the
frontend draws.

The basic frontend only draws, since core’s commands and store do the
work. It works on the board through `CoreApi` alone, and reads only the
members of a plugin class that core defines, such as `ui` and `storage`.
It is written in React, on the one copy of React that core puts on the
page, and draws with blockr.ui’s components.

### Drawing the page

The frontend’s `render()` takes these steps, in
[`index.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/index.tsx):

1.  It demands every block from the scheduler, at the evaluation
    priority 1, and the blocks whose cards are in view at 2
    ([`demand.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/demand.ts)).
2.  It starts the toasts, which follow the notifications of the board,
    with `createToasts()` of `@blockr/core/components`
    ([`toasts.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/components/toasts.ts)).
3.  It draws the page in a React root of its own, at once. As React
    commits each card and section, core mounts the block’s UI and
    output, and the plugin’s UI, in it.
4.  It measures which cards and sections are in view, demands their
    blocks, and sets `onScreen`.
5.  It binds undo, redo and the buttons among the storage controls to
    their shortcuts, with `bindShortcuts()` of core’s React SDK
    ([`shortcuts.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/shortcuts.ts)).

The cleanup that `render()` returns unbinds the shortcuts, stops the
toasts, releases both demands and unmounts the page. Core starts the
scheduler only once `render()` has returned ([step
17](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-steps)).
So the scheduler first evaluates the blocks whose cards the page first
shows.

``` mermaid
sequenceDiagram
    participant C as Core
    participant F as Basic frontend
    participant Sch as Scheduler
    participant P as The page
    C->>F: render()
    F->>Sch: Demands every block
    F->>P: Draws the toolbar, the sections and the cards
    P->>C: Mounts each block's UI and output, and each plugin's UI
    F->>Sch: Demands the blocks in view, higher still
    F->>C: Sets onScreen
    F->>C: Returns the cleanup
    C->>Sch: start()
```

### The page

The page holds, top to bottom
([`board.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/board.tsx)):

- The toolbar
  ([`toolbar.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/toolbar.tsx)).
  It holds the board’s name, which Rename turns into a field. The
  toolbar’s controls follow in three groups: the storage controls of the
  app’s storage plugin, such as Save and Open of core’s own, then Undo
  and Redo, and last Options, which opens the dialog of the board
  options.
- A section for each plugin whose class has a `ui`, beside the board on
  a wide page and above it on a narrow one
  ([`plugins.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/plugins.tsx)).
- The board’s blocks, each on a card, in the board’s order
  ([`card.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/card.tsx)).
  Each stack shows as a group of its blocks’ cards, at the place of its
  first block, and a stack without blocks comes last
  ([`layout.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/layout.ts)).
- The toasts, in the window’s bottom right corner.

The page follows the board through `useBoard()` of core’s React SDK. So
a block’s card goes as the block leaves the board, whoever removed it.
Rename runs core’s command `change_board`, and Undo and Redo call the
store’s `undo()` and `redo()`. The toolbar draws the storage controls
with `useStorageControls()` of core’s React SDK, and none if the app
runs no storage plugin, as the guide
[Storage](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.md)
describes. The dialog of the board options lists the board options that
the board holds, by category
([`options.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/options.tsx)).
Core mounts the UI of each with `CoreApi.mountOption()` ([The UI modules
of block classes and board
options](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.md)).

A block’s card shows, top to bottom:

- The block icon with the block’s status dot on its lower right corner,
  the block’s name, and the name of its class. A “…” button opens the
  block’s menu of board actions, through `CoreApi.boardActions.menu()`,
  and shows only where a board action applies to the block. The button
  says in `aria-expanded` whether the menu is open: it gives `menu()` a
  `closed()`, which core calls when the menu closes
  ([Menus](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html#menus)).
- The block’s UI and its output, which core mounts with
  `CoreApi.mountBlock()` and `CoreApi.mountOutput()`.
- The footer, the last line of the output’s box, which shows a ready
  block’s summary.
- Below the output’s box, a pill for each severity of the notifications
  about the block, whoever raised them. The pill of the messages also
  counts the reason of an invalid or a waiting block, so that a card
  always says why a block does not run.
- Below the pills, the banners of the pills that are open, each
  notification in full. The pill of the errors is open from the start,
  so that a failed block shows its error at once.

Core keeps drawing a block’s last output, whatever the block’s status.
So the card grays the output out while the block is not `ready`. It
gives the output a height of its own from the first time that the block
reads `ready`, which the user may drag to another. The footer, the pills
and the banners are those of
[`srcts/card`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/card),
which the card of a block that
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
serves alone draws as well. The card gives its block focus as the user
clicks into it or moves the keyboard’s focus into it, but not as the
pointer hovers over it.

A stack’s group is a disclosure of blockr.ui, drawn in the stack’s
color. The user collapses it by the stack’s name, which hides its cards
but leaves them mounted.

The sections of the plugins follow the order of the app’s plugins. The
header of each holds the name of the plugin’s class, the `name` of its
[`Plugin`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#plugin).
Core mounts the plugin’s UI in the section with `CoreApi.mountPlugin()`.
The user collapses the section, which hides the UI but leaves it
mounted, so that the UI keeps what it holds outside the plugin’s state.
Which sections and groups are collapsed belongs to the page. Nothing
saves or undoes it, and it starts afresh as each board opens.

### Where each notification shows

The basic frontend shows every notification of the board, whoever raised
it, and raises none of its own ([Core’s basic
frontend](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#cores-basic-frontend)):

- A notification about a block shows on the block’s card, in a pill,
  which opens its banner.
- A notification about a plugin that has a section shows on the section,
  in a pill beside the plugin’s name, which opens its banner below the
  name. Each pill of a section starts closed, since a plugin shows its
  own notifications in its UI.
- Every other notification shows as a toast. That holds for one about
  the board, a link, a stack or a board option, and for one about a
  plugin without a section, such as a storage plugin.

The frontend makes its toasts with `createToasts()` of
`@blockr/core/components`, which any frontend can use, with a rule of
its own for which notifications show as toasts. The toasts that it makes
behave as follows. A toast’s first line names what its notification
concerns, and the package of the module behind the notification. A
message’s toast fades after five seconds, while a warning’s or an
error’s toast stays until the user closes it. A toast goes as soon as
core withdraws its notification. A toast that faded, or that the user
closed, does not come back while its notification holds. Where core asks
for the page to be reloaded, the toast offers a button that reloads it.

### What is on screen

The frontend counts a card or a section in view while the browser shows
it in the window, through an `IntersectionObserver`
([`demand.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/demand.ts)).
It sets `onScreen` to the blocks of the cards in view and the plugins of
the sections in view. It demands those blocks above every other block.
The cards of a collapsed group and the UI of a collapsed section are
hidden, so the browser counts them out of view. So core asks R for the
output on a card only while the card is in view ([Which output is on
screen](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html#which-output-is-on-screen),
[Demand](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10#demand)).

As a plugin asks to show a block or a plugin, the frontend’s `show()`
opens the plugin’s section, or the group of the block’s stack, where the
user collapsed it. It then scrolls the section or the card into view,
and leaves the keyboard’s focus where it is.

### Shortcuts

The frontend listens for its shortcuts on the page’s document, with
`bindShortcuts()` of core’s React SDK, which any frontend can use
([`shortcuts.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/shortcuts.ts)):

- Mod+Z takes back the board’s last step, whoever took it, with Mod
  either Ctrl or Cmd.
- Mod+Shift+Z or Mod+Y applies again the step that the last undo took
  back.
- The shortcut of a button among the storage controls runs the button
  ([How a frontend reads the
  controls](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.html#how-a-frontend-reads-the-controls)).

In a text field, the keys stay the field’s own, so that they undo typing
there.

### Under the board lock

Under the board lock, the toolbar keeps Options, Undo, Redo and the
storage controls, and drops Rename. A card mounts the UI only of a block
that the board lock leaves open, as the store’s `locked()` says. The
card’s menu offers only the board actions that the lock leaves, such as
Copy block ID.

## Core’s Edit board plugin

Core’s Edit board plugin adds blocks, links and stacks to the board, and
lists them in tables ([The Edit board
plugin](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.15)).
It is the module of the plugin class `edit_board_plugin` of blockr.core,
in
[`srcts/modules/edit-board`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/modules/edit-board).
Its default export is the class without its id, with a `ui` alone, which
[`reactModule()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.html#reactmodule)
of core’s React SDK makes from a React component. So the board holds
nothing for it, and it gives R no requests. Every frontend places it as
it places any plugin with a `ui` ([Where it
shows](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.15#where-it-shows)).

### What it shows

The plugin draws, top to bottom
([`board.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/edit-board/board.tsx)):

- A bar, while `CoreApi.selection` holds a board object, whatever
  selected it. The bar says how many the selection holds, with a “…”
  button that opens the menu of the selection and a button that clears
  it.
- A section of blocks, a section of links and a section of stacks
  ([`blocks.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/edit-board/blocks.tsx),
  [`links.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/edit-board/links.tsx),
  [`stacks.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/edit-board/stacks.tsx)).

Each section holds a form that adds one, and a table of those that the
board holds, which a search narrows and which shows a page of rows at a
time. The search keeps a row if one of its texts, such as a block’s
name, ID or class, holds what the user typed. The pager under the table
is the one that the table renderer draws too
([`table.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/ui/table.tsx)).
Each form is the advanced action of the board action that plays one of
core’s roles on the board: `add_block_role`, `add_link_role` or
`add_stack_role`
([Roles](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#roles)).
Those board actions are core’s Add block, Create link and Create stack,
unless the app picks others in the blockr option `board_actions`. The
plugin mounts each form by the role’s id, through
`CoreApi.boardActions.mountAdvanced()`. It mounts a form only where
`CoreApi.boardActions.on()` offers that board action on the board.

Each row of a table starts with a checkbox, which adds the row’s object
to `CoreApi.selection` or takes it out
([`selection.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/edit-board/selection.ts)).
Each row ends in a “…” button, which opens the menu of the row’s block,
link or stack, through `CoreApi.boardActions.menu()`
([`menus.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/edit-board/menus.tsx)).
So a row offers every board action that applies to its object, those of
other packages among them. Each “…” button, a row’s or the bar’s, says
in `aria-expanded` whether its menu is open, as the button of a card of
the basic frontend does. An advanced action that a row’s menu opens,
such as the form of Edit link, shows in the row.

### Each edit at once

Each edit runs as the user submits a form or picks a row of a menu, as
one step of the user ([Each edit at
once](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.15#each-edit-at-once)).
So undo takes back each edit on its own, and the plugin keeps nothing
staged.

Where the store or the command registry refuses an edit, the plugin says
why close to the control that made it:

- A form says why below its buttons.
- A table, or the bar of the selection, says why below itself, for a
  board action that one of its menus ran. The banner holds until the
  user opens one of those menus again.

The plugin takes these notifications through the notifier of the
advanced action’s `done()`, or of
[`menu()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiboardactions),
so that core raises none. Each banner starts with a sentence that names
the edit, such as `Could not remove the stack "Input".`

Each part of the plugin takes from the board only what it shows, such as
each block’s ID, name and class. So a change of a block’s state draws
nothing of the plugin.

Under the board lock, the store refuses what each of core’s board
actions runs, but for Copy block ID. So the plugin mounts no form, and
its rows and its bar show no “…” unless another package’s board action
applies. It then lists only the board’s links and stacks, since the
frontend draws the blocks on their cards.

## The modules

### Plugin classes

- **Entry point:** `PluginClass` and `Plugins` of
  [`registrations.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/registrations.ts),
  which
  [`srcts/store`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/store)
  offers, and which `@blockr/core` exports as types. The store’s
  `plugins` registers the classes.
- **Data:** the plugin classes registered with the store of the open
  board, by their ids, each with the validator of its state’s schema.
  The board holds the state of the plugins in `plugins`, which
  [`srcts/store/plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/plugins.ts)
  keeps and drops as a board opens.
- **Calls:** the validator of a JSON Schema, from
  [`srcts/internal`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/internal).
- **Tests:** the tests in
  [`store.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/store.test.ts)
  under `registering` check each class as core registers it. Those under
  `opening a board` and `migrations` keep, drop, migrate and default the
  state of the plugins. Those under `applying a delta` and
  `the afterStep of a plugin's class` keep the state current.
- **Reference:**
  [Plugins](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.md),
  with `PluginClass`, `Plugins`, `Plugin`, `PluginModule` and
  `FrontendModule`.

### Running the plugins

- **Entry point:** `runPlugins()` of
  [`plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.ts),
  which `createCore()` of
  [`core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/core.ts)
  calls as each board opens, and `pageFrontEnds()` of
  [`frontends.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/frontends.ts),
  which `startPage()` hands to
  [`start()`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts).
  A plugin’s request goes through `pluginRequest()` of
  [`requests.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/requests.ts).
  All of them are in
  [`srcts/core`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/core).
- **Data:** the app’s plugins, from R’s reply to `hello`, and the board
  options that their classes name, which core keeps on the board while
  it is open. Core also holds whether the plugins have started, the
  signal and the cleanup of each plugin’s `start`, and, for each mount
  of a plugin’s UI, which plugin the element holds, from which core
  tells whether an output is on screen. The page’s frontends hold the
  frontend that draws the open board, with its signal and the cleanup
  that its `render()` returned.
- **Calls:** the store, for the registered classes and the board, the
  mounts of
  [`srcts/mount`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/mount),
  which put board options on the board, the notifications of the board
  and the log. The page’s frontends call the `render()`, `show()` and
  `advanced()` of the frontend’s module, and `showError()` of
  [`srcts/mount`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/mount).
  A plugin’s request calls the scheduler too.
- **Tests:** the tests in
  [`plugins.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.test.ts)
  sit under `the plugins that run` and `mounting a plugin's UI`. Those
  in
  [`start.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.test.ts)
  under `the frontend and the plugins` start the frontend and the
  plugins as each board opens. Those in
  [`requests.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/requests.test.ts)
  sit under `a plugin's request`,
  `a plugin's request before a board is open` and
  `a plugin's request's span`.
- **Reference:** [Core
  API](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.md),
  with `CoreApi.plugins`, `show()`, `request()` and `mountPlugin()`, and
  [Requests](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Requests.md),
  with the options of a request.

### The basic frontend

- **Entry point:** the default export of
  [`srcts/modules/basic/index.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/index.tsx),
  the class `basic_frontend_plugin` of blockr.core without its id, which
  the build writes into `inst/js/basic.js`.
- **Data:** for each board that it draws, its toasts, its two demands,
  which cards and sections are in view, and which sections and groups
  the user collapsed. It keeps nothing in the board.
- **Calls:** `CoreApi` alone, through core’s React SDK in
  [`srcts/react`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/react)
  and the components of
  [`srcts/components`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/components).
  It draws the parts of its cards with
  [`srcts/card`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/card),
  and its other parts with
  [`srcts/ui`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/ui)
  and blockr.ui.
- **Tests:**
  [`index.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/index.test.tsx)
  draws the frontend on the `CoreApi` for tests, from the module of its
  class, with R played from the protocol’s fixtures. Its tests sit under
  `the page`, `a card`, `the toolbar`, `the storage controls`,
  `a plugin`, `which block has focus`, `what is on screen`,
  `showing a block or a plugin`, `what the user learns`,
  `undo and redo`, `a locked board` and
  `the cleanup that render() returns`. The tests in
  [`parts.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/parts.test.ts)
  sit under `where each block goes`, `what the frontend demands`,
  `what the frontend has on screen` and `a shortcut as a menu shows it`.
  The tests of its toasts are in
  [`toasts.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/components/toasts.test.ts)
  of `srcts/components`, under `the toasts` and `what a toast names`.
  The tests of its shortcuts are in
  [`shortcuts.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/shortcuts.test.ts)
  of `srcts/react`.
- **Reference:** [Basic frontend and
  plugins](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Basic-frontend-and-plugins.html#basic),
  and
  [`FrontendModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#frontendmodule),
  which its `frontend` meets.

### The Edit board plugin

- **Entry point:** the default export of
  [`srcts/modules/edit-board/index.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/edit-board/index.tsx),
  the class `edit_board_plugin` of blockr.core without its id, which the
  build writes into `inst/js/edit-board.js`.
- **Data:** none in the board. Its tables and its bar hold the banner of
  a refused edit until the user opens one of their menus again.
- **Calls:** `CoreApi` alone: its board actions for the forms and the
  menus, its selection for the checkboxes, and core’s React SDK, through
  which it follows the board.
- **Tests:**
  [`index.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/edit-board/index.test.tsx)
  mounts the plugin’s UI on the `CoreApi` for tests, as a frontend
  places it, and drives core’s menus as a user would. Its tests sit
  under `the blocks`, `the links`, `the stacks`,
  `the forms that add a block, a link and a stack`, `the selection`,
  `each edit`, `the sentence that names a refused edit`,
  `a form in a row`, `under the board lock`,
  `the cleanup that render() returns`, `on a board that holds no blocks`
  and `each part of the plugin`.
- **Reference:** [Basic frontend and
  plugins](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Basic-frontend-and-plugins.html#edit-board),
  and
  [`PluginModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#pluginmodule),
  which its `ui` meets.
