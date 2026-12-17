# Plugins

Plugin classes, which packages register in the client, and what the
modules of their plugins and frontends export.

Import them from `@blockr/core`.

## PluginClass

Defined in:
[srcts/store/registrations.ts:53](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L53)

A plugin class, which the package that ships it defines in JS, in a
module whose default export is the class without its id, and which core
registers under the class’s id, as R names the class, so that the
definition and R’s class meet at the id. A class sets any mix of its
members, or none of [`ui`](#property-pluginclassui),
[`frontend`](#property-pluginclassfrontend) and
[`storage`](#property-pluginclassstorage), as a plugin without a place
on the screen does. The store reads
[`state`](#property-pluginclassstate), and core tells a frontend and a
storage plugin by [`frontend`](#property-pluginclassfrontend) and
[`storage`](#property-pluginclassstorage), of which an app runs one and
one at most, and reads the rest. R tells them by the plugin’s class in R
instead, which extends `frontend_plugin` or `storage_plugin`, and its
reply to `hello` says which plugin R runs as each. Core opens no board
where a class has [`frontend`](#property-pluginclassfrontend) or
[`storage`](#property-pluginclassstorage) and R does not run its plugin
as such, or the other way around. An app runs at most one plugin of each
class, so a plugin is named by the id of its class. What sits inside a
plugin’s state is the class’s own design, and the store applies patches
to it without knowing that design. A class names no board options: the
class’s method of R’s
[`plugin_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
names those that its plugin reads, which R’s reply to `hello` carries in
the plugin’s entry. The guide Plugins and the basic frontend shows what
core does with each member, and how core runs the app’s plugins on each
board that opens
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html>).

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `id` | `readonly` | [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid) | As { package: “blockr.dag”, id: “dag_plugin” }. | [srcts/store/registrations.ts:55](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L55) |
|  `state?` | `readonly` | `object` | What its plugin keeps in the board: the schema and the default of the state, and the functions that the store calls to keep the state current, which only a plugin with state needs. The board holds nothing for the plugin of a class without it. The guide to the store, deltas and steps shows when the store calls `update` and `afterStep`, and what it does with what they return (<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#applying-a-step>). | [srcts/store/registrations.ts:65](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L65) |
| `state.schema` | `readonly` | [`JsonSchema`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#jsonschema) | The schema of the state, with descriptions and examples for a model, against which the store checks the state after every change. | [srcts/store/registrations.ts:70](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L70) |
| `state.default` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | The state that the plugin starts with on a board that opens without it. | [srcts/store/registrations.ts:74](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L74) |
| `state.update?` | `public` | (`delta`, `board`, `plugin`) =\> readonly [`Patch`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#patch)\[\] | The patches to the state of the class’s plugin, which `plugin` names by the class’s id, that follow from a change, such as removing a removed block’s position from the DAG’s positions. The store calls it where the board holds the plugin’s state before the change, with every change it applies, and applies what it returns in the same step. It gets the delta, as expanded so far, and the board before the delta, so that it sees what the delta removes. It reads nothing else: it calls no R and reads nothing on screen, so that every peer that applies a change computes the same patches. It mints an id only into the step it is part of. | [srcts/store/registrations.ts:88](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L88) |
| `state.afterStep?` | `public` | (`board`, `before`, `plugin`) =\> readonly [`Patch`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#patch)\[\] | The patches to the state of the class’s plugin that follow from a step as a whole, once its last delta is in. The DAG’s class places a block that a batch adds and then links by that link, which `update` has not seen yet as it is given the block’s delta. The store calls it where the board holds the plugin’s state, after every step that changes the board, undos and redos included. It gets the board that the step leaves and the board that the step started from. The store applies what it returns as one more delta of the step, which it expands and checks as any other, so that the patches are undone, saved and announced with the step. It reads only the two boards, so that every peer computes the same patches. Every class gets the same two boards, so none sees what another class’s afterStep returns. | [srcts/store/registrations.ts:105](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L105) |
| `state.migrate?` | `public` | (`state`, `version`) =\> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | Converts the plugin’s state, as a JSON board holds it, from the version of the class that the board records to the one that R’s [`plugin_version()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md) gives, and returns it as the board then holds it, so that what it leaves out is gone. The store calls it as it opens a board whose recorded version of the class is below R’s, with that version. | [srcts/store/registrations.ts:114](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L114) |
|  `ui?` | `readonly` | [`PluginModule`](#pluginmodule) | What every frontend places for the class’s plugin, through [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s mountPlugin(), which core calls with the element that the frontend gives. | [srcts/store/registrations.ts:120](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L120) |
|  `frontend?` | `readonly` | [`FrontendModule`](#frontendmodule) | A frontend’s: what draws the page, which core calls with the page’s element and what the frontend reads of the arguments of [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md). | [srcts/store/registrations.ts:125](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L125) |
|  `storage?` | `readonly` | [`Storage`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storage) | A storage plugin’s: the storage controls that every frontend draws, which save boards and open them, and what names a board to open as the page starts. | [srcts/store/registrations.ts:131](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L131) |
|  `commands?` | `readonly` | readonly [`Command`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.html#command)\<[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json), `unknown`\>\[\] | The commands that change the state of the class’s plugin, which core registers as it registers the class. Where the command registry refuses one of them, core refuses the whole class, and then opens no board. The guide to the command registry follows how the registry runs them (<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html>). | [srcts/store/registrations.ts:139](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L139) |
|  `boardActions?` | `readonly` | readonly [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`BoardAction`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#boardaction), `"package"`\>\[\] | What users trigger from menus, buttons and gestures, which core registers as it registers the class, and which menus offer after core’s own, in the order given. Core refuses the whole class where one of them breaks a rule of board actions, and then opens no board. The guide to board actions follows how core offers them in menus and runs them (<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html>). | [srcts/store/registrations.ts:149](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L149) |
|  `roles?` | `readonly` | readonly [`Role`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#role)\[\] | The edits that callers rely on, each of which one board action plays in each app, which core registers as it registers the class. Core refuses the whole class where one of them breaks a rule of roles, as where another package gives a role of its id, and then opens no board. | [srcts/store/registrations.ts:157](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L157) |

### Methods

#### start()?

> `optional` **start**(`args`): (() =\> `void`) \| `undefined`

Defined in:
[srcts/store/registrations.ts:168](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L168)

What runs while the plugin runs on the open board, until the signal
aborts, which it does as the next board opens. Core calls it once the
frontend has drawn the board, with the id of the class, which names the
plugin. It may return a cleanup, which core runs as the signal aborts.
The guide Starting the page shows the steps that core takes before and
after the call, as the page starts and as each later board opens, and
what core does where the call throws
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html>).

##### Parameters

| Parameter | Type |
|----|----|
| `args` | { `core`: [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi); `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); `signal`: [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal); } |
| `args.core` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) |
| `args.plugin` | [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid) |
| `args.signal` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) |

##### Returns

(() =\> `void`) \| `undefined`

------------------------------------------------------------------------

## Plugins

Defined in:
[srcts/store/registrations.ts:308](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L308)

The plugin classes that packages define, by id, in the order registered.
The guide Plugins and the basic frontend lists what register() refuses,
and what the page shows where core refuses a class
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html>).

### Methods

#### register()

> **register**(`def`): () =\> `void`

Defined in:
[srcts/store/registrations.ts:315](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L315)

Registers a plugin class, until the function that it returns runs. It
throws for a class whose id is registered already, and for a class whose
members are of the wrong kind, as a module written without types may
give them.

##### Parameters

| Parameter | Type                          |
|-----------|-------------------------------|
| `def`     | [`PluginClass`](#pluginclass) |

##### Returns

() =\> `void`

#### registered()

> **registered**():
> `ReadonlyMap`\<[`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid),
> [`PluginClass`](#pluginclass)\>

Defined in:
[srcts/store/registrations.ts:317](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L317)

The plugin classes registered now, by their ids.

##### Returns

`ReadonlyMap`\<[`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid),
[`PluginClass`](#pluginclass)\>

------------------------------------------------------------------------

## Plugin

Defined in:
[srcts/types/core-api.ts:504](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L504)

One of the app’s plugins, as appPlugins() gives it under the id of its
class.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `name` | `readonly` | `string` | The name of its class, which titles its panel, as “Document”. | [srcts/types/core-api.ts:506](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L506) |

------------------------------------------------------------------------

## PluginModule

Defined in:
[srcts/types/core-api.ts:787](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L787)

What a plugin’s module exports as its default, beside the JS API major
it was built against, as `export const api = 1`: the `ui` of a plugin
class, which a frontend places with mountPlugin(), or its `frontend`,
which draws the page and gets more ([FrontendModule](#frontendmodule),
below). Core calls render() with the element to draw in,
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
the id of the class of the plugin it draws and a signal, which it aborts
when it unmounts the module, as the contract of a block’s UI has it with
a host in place of
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#plugin-classes>).
So one module draws the plugin of its class, from the state that the
board holds under that id, and never names its own id. The render()
function may be async and may return its cleanup. The guide Mounting
modules follows how core mounts the `ui` of a plugin class, and how long
the mount lasts
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html>).
The guide Plugins and the basic frontend shows where a frontend places
the plugin, and what the user learns where the module fails
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html>).

### Methods

#### render()

> **render**(`args`):
> [`Rendered`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#rendered)

Defined in:
[srcts/types/core-api.ts:792](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L792)

Draws the plugin in `el`, and returns the cleanup that core runs as it
unmounts the module, or a promise of it.

##### Parameters

| Parameter | Type |
|----|----|
| `args` | { `el`: [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement); `core`: [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi); `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); `signal`: [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal); } |
| `args.el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `args.core` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) |
| `args.plugin` | [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid) |
| `args.signal` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) |

##### Returns

[`Rendered`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#rendered)

------------------------------------------------------------------------

## FrontendModule

Defined in:
[srcts/types/core-api.ts:803](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L803)

What the module of a frontend exports as its default, the `frontend` of
its plugin class, which draws the page
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#the-frontend>).
The guide Plugins and the basic frontend shows how core draws the page
with the frontend on each board, and when it calls show() and advanced()
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html>).

### Methods

#### render()

> **render**(`args`):
> [`Rendered`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#rendered)

Defined in:
[srcts/types/core-api.ts:818](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L818)

Draws the page in `el`, as the render() of a plugin’s module draws the
plugin, and returns its cleanup. Core calls it with `args` beside: what
the frontend reads of the arguments that
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
hands it, by name, as the method of R’s frontend_args() for the
frontend’s class returned them, which R’s reply to `hello` carries in
`frontend`. So no board sets them, and every board that the app opens
gets the same. They are empty for core’s basic frontend, which takes
none. The guide Starting the page shows the steps that core takes before
and after the call, as the page starts and as each later board opens,
and what the page shows where the call fails
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html>).

##### Parameters

| Parameter | Type |
|----|----|
| `args` | { `el`: [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement); `core`: [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi); `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); `signal`: [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal); `args`: [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\>; } |
| `args.el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `args.core` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) |
| `args.plugin` | [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid) |
| `args.signal` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) |
| `args.args` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> |

##### Returns

[`Rendered`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#rendered)

#### show()?

> `optional` **show**(`args`): `void` \|
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/types/core-api.ts:831](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L831)

Shows a block or a plugin in the frontend’s own way, which core calls as
a plugin asks to show one through
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
show(), with the board object, the page’s element and
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
and which may be async. A frontend that keeps every block and plugin in
view leaves it out.

##### Parameters

| Parameter | Type |
|----|----|
| `args` | { `object`: { `block`: `string`; } \| { `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); }; `el`: [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement); `core`: [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi); } |
| `args.object` | { `block`: `string`; } \| { `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); } |
| `args.el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `args.core` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) |

##### Returns

`void` \|
[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

#### advanced()?

> `optional` **advanced**(`args`): () =\> `void`

Defined in:
[srcts/types/core-api.ts:862](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L862)

Shows an advanced action in the frontend’s place, as the dock shows one
in its sidebar
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#what-a-frontend-gives>).
Core calls it with the board action’s label as the title, the target, a
mount() and a close(). The frontend renders the advanced action in its
place through mount(), until the cleanup that mount() returns runs, and
calls close() as the user closes the place. A second mount() ends the
first, and renders the advanced action afresh. It returns a function,
which core calls once the advanced action ends: when done() ends it, or
when its target leaves the board. The frontend then closes its place. An
advanced action ends once, and a mount() after its end renders nothing.
Core renders the advanced action once the work in which the frontend
called mount() is done. It unmounts the advanced action once the work is
done in which the frontend called close() or the cleanup that mount()
returned. So the frontend may call them wherever it draws, from a React
effect too. Core renders nothing for a mount() that the frontend has
ended by then, through its cleanup or a later mount(). If the target has
left the board by the time core comes to render the advanced action,
core ends it instead, and calls the function that the frontend returned.
A frontend without it leaves every advanced action to core’s dialog.

##### Parameters

| Parameter | Type |
|----|----|
| `args` | { `title`: `string`; `target`: [`Target`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#target); `mount`: (`el`) =\> () =\> `void`; `close`: () =\> `void`; } |
| `args.title` | `string` |
| `args.target` | [`Target`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#target) |
| `args.mount` | (`el`) =\> () =\> `void` |
| `args.close` | () =\> `void` |

##### Returns

() =\> `void`
