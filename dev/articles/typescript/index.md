# TypeScript reference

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

## The board

| Page | Description |
|----|----|
| [JSON](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.md) | The JSON values that the client and R exchange, and the JSON Schemas that describe some of them. |
| [Board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.md) | The board that the client holds, as plain data, and the ids by which it names its objects. |
| [Store](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.md) | The store, which holds the board, and the deltas in which every change to the board passes through it. |
| [Saving and opening](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.md) | A board as the client saves and opens it: the JSON board, what opening it migrates and drops, and the storage plugin that keeps it. |
| [Commands](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.md) | The command registry, through which every edit of the board runs, whoever makes it. |
| [Board actions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.md) | What a user triggers from a menu, a button or a gesture, which changes the board through commands, and the menus that offer it. |
| [Evaluation](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.md) | The scheduler, which has R evaluate what is demanded, and the status that it keeps of each block. |

## Modules

| Page | Description |
|----|----|
| [Blocks](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.md) | What the UI module of a block class exports, the host that core gives it, and the block registry, which describes each block class. |
| [Outputs](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.md) | The outputs of core’s output classes, what a renderer of them exports and gets, and the fixtures that renderers are tested on. |
| [Board options](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.md) | Board options, which packages register in the client, and what the UI module of a board option exports and gets. |
| [Plugins](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.md) | Plugin classes, which packages register in the client, and what the modules of their plugins and frontends export. |
| [Core API](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.md) | What core gives a frontend and a plugin, through which they work on the board. |
| [Requests](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Requests.md) | What a module asks of R beside an evaluation: the options of a request, and why a request rejects. |

## Notifications and logs

| Page | Description |
|----|----|
| [Notifications](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.md) | The messages, warnings and errors that the user should see, and who raised each. |
| [Log](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.md) | The log through which the client’s code writes log lines. |

## Writing modules

The entry points besides `@blockr/core` that a module imports, each of
which the page’s import map serves, so that every module reaches one
copy.

| Page | Description |
|----|----|
| [React SDK](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.md) | The React SDK, which core ships to packages as `@blockr/core/react`: what core offers modules written in React, which core’s own UIs draw with. |
| [Components](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Components.md) | The components that core offers modules written in React, which core ships to packages as `@blockr/core/components`. |
| [Controls](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Controls.md) | Inputs for packages that write their modules without React, which core ships to packages as `@blockr/core/controls`. |
| [Binding](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.md) | The binding of a control to one value, which core ships to packages as `@blockr/core/binding`, and the requests that follow what they read. |
| [Ids](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Ids.md) | What core ships for the ids of what packages define, beside [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s id(), which makes one, as `@blockr/core/ids`: how a message names an id, and whether a value holds one as JSON holds one. |
| [Util](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Util.md) | What core ships to packages as `@blockr/core/util`: its general helpers. They are helpers for plain data, for errors and for the text of messages, helpers for keyboard shortcuts as core writes them, such as “Mod+S”, and two helpers that move a file between the page and the user’s disk. Core’s own code uses them too. |

## Testing and building

| Page | Description |
|----|----|
| [Stubs](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.md) | A stub of each host that core gives the modules it mounts, and a [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) for tests, which the build ships beside core’s types, as `@blockr/core/stubs`. |
| [Test mode](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Test-mode.md) | What the page gives end-to-end tests in Shiny’s test mode. |
| [Build](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Build.md) | What core ships to the builds of packages, as `@blockr/core/build`: the build preset, which extends the preset of blockr.ui with core’s own entry points, and typeSchemas(), which makes the JSON Schemas of a package’s types, such as that of a module’s state. |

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
