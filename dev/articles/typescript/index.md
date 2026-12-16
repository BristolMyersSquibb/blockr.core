# TypeScript reference

## @blockr/core

The types that the modules of packages are written against, which the
build ships inside blockr.core, in inst/types, where a package’s build
resolves them as `@blockr/core`
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#packaging>).

They are the hosts that core gives the modules it mounts,
[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
the module of a plugin, the module that draws the menus of board
actions, the log that each writes its lines through, and the types of
the board, of its updates and of core’s outputs. A plugin class defines
itself as a
[`PluginClass`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#pluginclass),
and types the state of its plugins itself, with `type` rather than
`interface`, as `type DockState = { views: ... }`, since only such a
type is assignable to the
[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
that core holds a plugin’s state as. Nothing here runs: a module reaches
core’s runtime through its host, so that one copy of it runs on the
page, and the stubs of the hosts, which tests run, come from
`@blockr/core/stubs`. Core’s client guides explain how its runtime works
inside, and the overview of core’s client lists them
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/client.html>).

### The board

| Page | Description |
|----|----|
| [JSON](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.md) | The JSON values that the client and R exchange, and the JSON Schemas that describe some of them. |
| [Board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.md) | The board that the client holds, as plain data, and the ids by which it names its objects. |
| [Store](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.md) | The store, which holds the board, and the deltas in which every change to the board passes through it. |
| [Saving and opening](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.md) | A board as the client saves and opens it: the JSON board, what opening it migrates and drops, and the storage plugin that keeps it. |
| [Commands](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.md) | The command registry, through which every edit of the board runs, whoever makes it. |
| [Board actions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.md) | What a user triggers from a menu, a button or a gesture, which changes the board through commands, and the menus that offer it. |
| [Evaluation](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.md) | The scheduler, which has R evaluate what is demanded, and the status that it keeps of each block. |

### Modules

| Page | Description |
|----|----|
| [Blocks](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.md) | What the UI module of a block class exports, the host that core gives it, and the block registry, which describes each block class. |
| [Outputs](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.md) | The outputs of core’s output classes, what a renderer of them exports and gets, and the fixtures that renderers are tested on. |
| [Board options](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.md) | Board options, which packages register in the client, and what the UI module of a board option exports and gets. |
| [Plugins](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.md) | Plugin classes, which packages register in the client, and what the modules of their plugins and frontends export. |
| [Core API](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.md) | What core gives a frontend and a plugin, through which they work on the board. |
| [Requests](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Requests.md) | What a module asks of R beside an evaluation: the options of a request, and why a request rejects. |

### Notifications and logs

| Page | Description |
|----|----|
| [Notifications](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.md) | The messages, warnings and errors that the user should see, and who raised each. |
| [Log](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.md) | The log through which the client’s code writes log lines. |

## @blockr/core/react

The React SDK, which core ships to packages as `@blockr/core/react`:
what core offers modules written in React, which core’s own UIs draw
with.

It holds what draws nothing: the hooks through which a component follows
its host or
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
among them useValue(), which binds a value for an input of blockr.ui,
and useHistory(), which follows the store’s undo history, runCommand(),
through which a UI runs an edit, and the helpers that make a module or a
renderer from a component. It also holds what every frontend reads to
draw the storage controls and to bind the shortcuts of undo, redo and
the storage controls’ buttons, such as useStorageControls() and
bindShortcuts(). It imports React and nothing of blockr.ui, so that a
page whose UIs bind their values with the hooks, but draw neither with
blockr.ui’s components nor with React Aria’s, loads no React Aria
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-bundle>).
What core draws, such as the list in which a UI shows notifications, is
in `@blockr/core/components`, and so are a frontend’s toasts, whose
queue is blockr.ui’s. The components themselves are blockr.ui’s, which a
module imports as `@blockr/ui`
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.3>).

The guide to the React SDK, the binding and the controls explains how
the hooks and the helpers work inside
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html>).

| Page | Description |
|----|----|
| [React SDK](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.md) | The helpers that make a module or a renderer from a component, the hooks through which a component follows its host or [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi), [`runCommand()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.html#runcommand), through which a UI runs an edit, and what a frontend reads to draw the storage controls and to bind the shortcuts. |

## @blockr/core/components

The components that core offers modules written in React, which core
ships to packages as `@blockr/core/components`.

They are what core draws, such as the list in which a UI shows
notifications, as useNotified() of core’s React SDK gives them, the
block icon of a block class, the status dot of a block and the field
that renames in place. The entry also holds the toasts of a frontend,
createToasts(), whose queue is blockr.ui’s, and what a toast names,
concerned() and isReload(). Core’s React SDK, `@blockr/core/react`,
holds what draws nothing, so that a page whose UIs use its hooks alone
loads nothing that core draws
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-bundle>).

The guide to the React SDK, the binding and the controls says what each
component draws and what it reads
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html>).

| Page | Description |
|----|----|
| [Components](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Components.md) | The list in which a UI shows notifications, the block icon of a block class, the status dot of a block and the field that renames in place, each with its props, and the toasts of a frontend. |

## @blockr/core/binding

The binding of a control to one value, which core ships to packages as
`@blockr/core/binding`, and the requests that follow what they read.

A binding ties a control to a block’s state arg, a board option’s value
or a value that a function reads from a block’s state, needing neither
the DOM nor React.

The guide to the React SDK, the binding and the controls follows a
binding from what the user types to the submit
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html>).

| Page | Description |
|----|----|
| [Binding](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.md) | The binding of a control to one value, and the requests that follow what they read. |

## @blockr/core/controls

Inputs for packages that write their modules without React, which core
ships to packages as `@blockr/core/controls`.

Each is bound to one value, a state arg of a block, a value that a
function reads from a block’s state, or the value of a board option, and
controls() draws them with blockr.ui’s inputs, on the one copy of React
on the page.

The guide to the React SDK, the binding and the controls explains how
the controls bind and draw their inputs
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html>).

| Page | Description |
|----|----|
| [Controls](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Controls.md) | Inputs for packages that write their modules without React, each bound to one value. |

## @blockr/core/ids

What core ships for the ids of what packages define, beside
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
id(), which makes one, as `@blockr/core/ids`: how a message names an id,
and whether a value holds one as JSON holds one.

The page’s import map serves them, so that every module imports the one
copy, core’s runtime too. Neither keeps a table of ids, so code that
gets no `core` uses them as well, such as the code of a plugin’s class
that reads the plugin’s state.

The guide to the React SDK, the binding and the controls covers these
helpers beside the other entries that a module imports
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html>).

| Page | Description |
|----|----|
| [Ids](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Ids.md) | How a message names an id, and whether a value holds one as JSON holds one. |

## @blockr/core/util

What core ships to packages as `@blockr/core/util`: its general helpers.
They are helpers for plain data, for errors and for the text of
messages, helpers for keyboard shortcuts as core writes them, such as
“Mod+S”, and two helpers that move a file between the page and the
user’s disk. Core’s own code uses them too.

The page’s import map serves them, so that every module imports the one
copy, core’s runtime too. None of them needs `core`, so code that gets
no `core` uses them as well, such as a package’s build script, or the
code of a plugin’s class that reads the plugin’s state. Two of them need
a page:
[`download()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Util.html#download)
and
[`pickFile()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Util.html#pickfile).
They reach for its document only as they run, so a build script, which
runs in Node, may still import this entry. The helper
[`onMac()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Util.html#onmac)
reads the window that it is given.

The guide to the React SDK, the binding and the controls covers these
helpers beside the other entries that a module imports
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html>).

| Page | Description |
|----|----|
| [Util](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Util.md) | The general helpers of core: for plain data, for errors, for the text of messages and for keyboard shortcuts, and two that move a file between the page and the user’s disk. |

## @blockr/core/stubs

A stub of each host that core gives the modules it mounts, and a
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
for tests, which the build ships beside core’s types, as
`@blockr/core/stubs`.

With a stub of its host, a module mounts in a test runner with a state,
requests answered from fixtures and a record of what it submitted,
needing neither R nor a browser
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#testing>).
On the
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
for tests, a frontend or a plugin runs on a board with R played from the
protocol’s fixtures
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#testing>).
Loading them makes happy-dom, the DOM that the tests run on, do as a
browser does where core’s UIs need it: where blockr.ui’s components,
which core’s UIs draw with, need it, through the stubs of blockr.ui, and
where core’s basic frontend needs it.

The guide to the build and the tests explains how the stubs answer and
what they record, and how core’s own tests run
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html>).

| Page | Description |
|----|----|
| [Stubs](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.md) | A stub of each host that core gives the modules it mounts, and a [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) for tests. |

## @blockr/core/build

What core ships to the builds of packages, as `@blockr/core/build`: the
build preset, which extends the preset of blockr.ui with core’s own
entry points, and typeSchemas(), which makes the JSON Schemas of a
package’s types, such as that of a module’s state.

A package imports the vendor check and staticImports() from
`@blockr/ui/build`, whichever preset it spreads
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset>).

The guide to the build and the tests explains how core’s build writes
its files with the preset, and how typeSchemas() writes the schemas
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html>).

| Page | Description |
|----|----|
| [Build](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Build.md) | The build preset, which extends the preset of blockr.ui with core’s own entry points, and [`typeSchemas()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Build.html#typeschemas), which makes the JSON Schemas of a package’s types, such as that of a module’s state. |

## Core’s modules

The modules of core’s block classes, board options, renderers and plugin
classes, which core mounts, each with the major of core’s JS API that it
was built against and its default export.

| Page | Description |
|----|----|
| [Block UIs](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Block-UIs.md) | The UI modules of core’s block classes. |
| [Board option UIs](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-option-UIs.md) | The UI modules of core’s board options. |
| [Renderers](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Renderers.md) | The renderers of core’s output classes. |
| [Basic frontend and plugins](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Basic-frontend-and-plugins.md) | The modules of core’s plugin classes, its basic frontend among them, and the module that draws the menus of board actions. |
| [Test mode](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Test-mode.md) | What the page gives end-to-end tests in Shiny’s test mode. |
