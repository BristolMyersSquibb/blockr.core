# Blocks

What the UI module of a block class exports, the host that core gives
it, and the block registry, which describes each block class.

Import them from `@blockr/core`.

## UI modules

### BlockModule

Defined in:
[srcts/types/hosts.ts:45](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L45)

What a module that core mounts exports as its default, beside the JS API
major it was built against, as `export const api = 1`: a block class’s
UI module, a board option’s UI, or an output’s renderer. Core calls
render() whenever it mounts the module, with the element to draw in, the
host, and a signal that it aborts when it unmounts the module. The
render() function may be async and may return its cleanup, which core
runs when it aborts the signal. No module names the board options that
it reads: R names them in its reply to `hello`, as a block class names
those of its UI module and its requests, and an output family those of
its outputs, which every renderer of them reads. Core adds each to the
board, with its definition’s default where the board lacks it, before it
calls render(), and the host gives the module their values through
option(), which throws for any other id. The guide Mounting modules
follows how core loads and mounts each kind of module, and how long each
mount lasts
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html>).

#### Type Parameters

| Type Parameter                   | Default type      |
|----------------------------------|-------------------|
|  `S` *extends* [`State`](#state) | [`State`](#state) |

#### Methods

##### render()

> **render**(`args`): [`Rendered`](#rendered)

Defined in:
[srcts/types/hosts.ts:50](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L50)

Draws the block’s UI in `el`, and returns its cleanup, at once or once
it resolves.

###### Parameters

| Parameter | Type |
|----|----|
| `args` | { `el`: [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement); `host`: [`BlockHost`](#blockhost)\<`S`\>; `signal`: [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal); } |
| `args.el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `args.host` | [`BlockHost`](#blockhost)\<`S`\> |
| `args.signal` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) |

###### Returns

[`Rendered`](#rendered)

------------------------------------------------------------------------

### Rendered

> **Rendered** = (() =\> `void`) \| `undefined` \|
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<(()
> =\> `void`) \| `undefined`\>

Defined in:
[srcts/types/hosts.ts:87](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L87)

What render() returns: its cleanup, or nothing, at once or once it
resolves.

------------------------------------------------------------------------

### BlockHost

Defined in:
[srcts/types/hosts.ts:105](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L105)

What core gives the UI module of a block class: what concerns the block
that it draws, its state and context, its requests, its notifications
and its log, and the
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
of its board as [`core`](#property-blockhostcore), through which the
module reads and edits the rest of the board, as a plugin does. A module
gets everything that it shares with the page through its host, but for a
library that it imports as it loads, such as React
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract>).
The host follows changes through a getter and a subscription. The getter
returns the same object until the event that announces a change fires,
since React’s useSyncExternalStore compares what it returns by identity.
The guide Core API and the hosts follows what each host gives, and how
long it stays bound to its board
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html>).

#### Extended by

- [`StubBlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#stubblockhost-2)

#### Type Parameters

| Type Parameter                   | Default type      |
|----------------------------------|-------------------|
|  `S` *extends* [`State`](#state) | [`State`](#state) |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `block` | `readonly` | `string` | The block’s id. | [srcts/types/hosts.ts:107](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L107) |
|  `class` | `readonly` | [`RegistryId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#registryid) | Its block class, since one module may serve several. | [srcts/types/hosts.ts:109](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L109) |
|  `log` | `readonly` | [`Log`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#log) | A log whose lines name the package of the block’s class, or none for a class that is defined outside a package, as [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s log() gives a plugin’s. | [srcts/types/hosts.ts:170](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L170) |
|  `core` | `readonly` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) | The [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) of the board that the host was made on, as frontends and plugins get it, for what the module reads or does beyond its own block. | [srcts/types/hosts.ts:175](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L175) |

#### Methods

##### state()

> **state**(): `S`

Defined in:
[srcts/types/hosts.ts:111](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L111)

The block’s current state.

###### Returns

`S`

##### context()

> **context**(): [`BlockContext`](#blockcontext)

Defined in:
[srcts/types/hosts.ts:113](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L113)

What the client knows of the block besides its state.

###### Returns

[`BlockContext`](#blockcontext)

##### on()

> **on**(`event`, `fn`): () =\> `void`

Defined in:
[srcts/types/hosts.ts:118](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L118)

Calls `fn` whenever the block’s state or its context changes, as “state”
and “context” announce, until the function that it returns runs.

###### Parameters

| Parameter | Type                     |
|-----------|--------------------------|
| `event`   | `"state"` \| `"context"` |
| `fn`      | () =\> `void`            |

###### Returns

() =\> `void`

##### submit()

> **submit**(`change`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/types/hosts.ts:132](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L132)

One edit, on a user’s action only, through core’s command that sets the
block’s state. It rejects with what refused it. Core also tells the user
why, through a notification of the code `board_edit_failed` about the
block, unless the module takes it through the notifier in `opts`, as
core’s inputs do, which show why below themselves. A state arg that the
change gives as undefined, it unsets, as where the user clears an arg
without a default, which then stays out of the block’s state until
something sets it. The guide Editing the board follows a submit through
the command registry and the store, until the scheduler has raised the
revisions
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/editing-the-board.html>).

###### Parameters

| Parameter | Type |
|----|----|
| `change` | [`Partial`](https://www.typescriptlang.org/docs/handbook/utility-types.html#partialtype)\<`S`\> |
| `opts?` | { `notifier?`(`notifications`): `void`; } |
| `opts.notifier?` | (`notifications`) =\> `void` |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

##### request()

> **request**\<`T`\>(`name`, `args?`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
> \| `T`\>

Defined in:
[srcts/types/hosts.ts:138](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L138)

A request of the block class, with state args and parameters. It
resolves with the answer as R writes it, every vector as an array, or
with a File for a download.

###### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `T` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

###### Parameters

| Parameter | Type |
|----|----|
| `name` | `string` |
| `args?` | [`Partial`](https://www.typescriptlang.org/docs/handbook/utility-types.html#partialtype)\<`S`\> & [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\> |
| `opts?` | [`HostRequestOpts`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Requests.html#hostrequestopts) |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
\| `T`\>

##### evaluate()

> **evaluate**(`params`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`BlockStatus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#blockstatus)\>

Defined in:
[srcts/types/hosts.ts:147](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L147)

A one-time evaluation of the block with parameters, which its
block_eval() method reads, such as a save button’s `{ save: true }`.

###### Parameters

| Parameter | Type |
|----|----|
| `params` | [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\> |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`BlockStatus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#blockstatus)\>

##### id()

> **id**\<`P`\>(`pkg`, `id`):
> [`Id`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#id)\<`P`\>

Defined in:
[srcts/types/hosts.ts:153](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L153)

The id of what a package defines, as
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
id() gives it, for the module’s calls that take one, as
module(host.id(“blockr.dplyr”, “filter”)).

###### Type Parameters

| Type Parameter                    |
|-----------------------------------|
|  `P` *extends* `string` \| `null` |

###### Parameters

| Parameter | Type     |
|-----------|----------|
| `pkg`     | `P`      |
| `id`      | `string` |

###### Returns

[`Id`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#id)\<`P`\>

##### module()

> **module**\<`T`\>(`id`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`T`\>

Defined in:
[srcts/types/hosts.ts:158](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L158)

A module another package offers, by its id, as id(“blockr.dplyr”,
“filter”) gives it.

###### Type Parameters

| Type Parameter | Default type |
|----------------|--------------|
|  `T`           | `unknown`    |

###### Parameters

| Parameter | Type |
|----|----|
| `id` | [`ModuleId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#moduleid) |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`T`\>

##### notify()

> **notify**(`notification`): () =\> `void`

Defined in:
[srcts/types/hosts.ts:164](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L164)

Raises a notification of the module’s, which concerns the block unless
it names another board object, and holds until the function that it
returns runs or the mount ends, as
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
notify() raises a plugin’s.

###### Parameters

| Parameter | Type |
|----|----|
| `notification` | [`Raised`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#raised) |

###### Returns

() =\> `void`

------------------------------------------------------------------------

### State

> **State** =
> [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`,
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\>

Defined in:
[srcts/types/hosts.ts:25](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L25)

A block’s state: its values for the formals of its class’s `expr`.

------------------------------------------------------------------------

### BlockContext

Defined in:
[srcts/types/hosts.ts:182](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L182)

What the client knows of a block besides its state, as
[`BlockHost.context()`](#blockhostcontext) gives it.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `name` | `readonly` | `string` | Its name, as “Head”. | [srcts/types/hosts.ts:184](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L184) |
|  `status` | `readonly` | [`BlockStatus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#blockstatus) | Its status, revision, conditions and summary, as the scheduler has them. | [srcts/types/hosts.ts:188](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L188) |
|  `inputs` | `readonly` | readonly `object`\[\] | Its linked inputs, in the order of its class’s inputs, whose revisions say when the data changed. | [srcts/types/hosts.ts:193](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L193) |

#### Methods

##### option()

> **option**(`id`):
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

Defined in:
[srcts/types/hosts.ts:205](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L205)

The value of a board option that its class reads, as the board holds it:
one that the class names in `options` in R, or that a request of the
class reads. It throws for any other id, a misspelled one included,
naming the class and the id.

###### Parameters

| Parameter | Type |
|----|----|
| `id` | [`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid) |

###### Returns

[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

## Block registry

### BlockRegistry

> **BlockRegistry** =
> `ReadonlyMap`\<[`RegistryId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#registryid),
> [`RegistryEntry`](#registryentry)\>

Defined in:
[srcts/types/core-api.ts:885](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/core-api.ts#L885)

The block registry’s entries by registry id, as
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
blockRegistry() gives them.

------------------------------------------------------------------------

### RegistryEntry

Defined in:
[srcts/types/registry.ts:17](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L17)

A block class as the block registry describes it, which R sends with its
reply to `hello`, with what the client cannot read off a class that
stays in R. The package and the id together are the class’s registry id,
and the name, the description, the url, the guidance, the keywords, the
category and the icon are the metadata that registration gives in R.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `package` | `readonly` | `string` \| `null` | The package that defines the class, or null for a class that an app script defines. | [srcts/types/registry.ts:22](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L22) |
|  `id` | `readonly` | `string` | The class’s id within its package, as “head_block”. | [srcts/types/registry.ts:24](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L24) |
|  `name` | `readonly` | `string` | The class’s name, as pickers show it, as “Head”. | [srcts/types/registry.ts:26](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L26) |
|  `description` | `readonly` | `string` | What a block of the class does, in a sentence. | [srcts/types/registry.ts:28](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L28) |
|  `url?` | `readonly` | `string` | The link that [`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md) takes, to the class’s documentation. | [srcts/types/registry.ts:30](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L30) |
|  `guidance?` | `readonly` | `string` | Guidance for a model on how to build blocks of the class, such as what to do and what to avoid. | [srcts/types/registry.ts:35](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L35) |
|  `keywords` | `readonly` | readonly `string`\[\] | Words by which a picker finds the class beside its name. | [srcts/types/registry.ts:37](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L37) |
|  `category` | `readonly` | `string` | The class’s category, under which pickers list it, as “transform”. | [srcts/types/registry.ts:39](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L39) |
|  `icon` | `readonly` | `string` | The class’s icon, as SVG markup. | [srcts/types/registry.ts:41](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L41) |
|  `inputs` | `readonly` | readonly `string`\[\] | Its data inputs, as \[“data”\], \[“x”, “y”\], or \[“…”\] for a variadic block. | [srcts/types/registry.ts:45](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L45) |
|  `module` | `readonly` | `string` | The URL that R serves the class’s UI module at. | [srcts/types/registry.ts:47](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L47) |
|  `css?` | `readonly` | `string` | The URL of the stylesheet beside the UI module, where it has one. | [srcts/types/registry.ts:49](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L49) |
|  `version` | `readonly` | `number` | The version of the shape of the block’s state, which a package raises as it changes that shape, and which a JSON board records with each block. | [srcts/types/registry.ts:54](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L54) |
|  `schema` | `readonly` | [`JsonSchema`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#jsonschema) | The schema of the block’s state, as its module ships it, which gives each state arg’s type, and may give its description, for forms and models alike. | [srcts/types/registry.ts:60](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L60) |
|  `block_name` | `readonly` | `string` | The name R gives a new block whose constructor gets no block_name. | [srcts/types/registry.ts:62](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L62) |
|  `state` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | What a new block starts with, from `expr` called without args. | [srcts/types/registry.ts:64](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L64) |
|  `options?` | `readonly` | readonly `object`\[\] | The board options that the class’s UI module reads itself, each by its package and its id, as `{ package: "blockr.core", id: "n_rows" }`, whose constructors the class names in `options`, which R names in every entry. Core puts them on the board, with those that the class’s requests read, before it calls the module’s render(), and the module reads all of them through its host’s context. | [srcts/types/registry.ts:73](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L73) |
|  `requests` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, { `inputs`: readonly `string`\[\]; `state_args`: readonly `string`\[\]; `options`: readonly `object`\[\]; `volatile?`: `true`; `action?`: `true`; `file?`: `true`; }\>\> | The class’s requests, by name, with what each reads and how the client treats it. | [srcts/types/registry.ts:83](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L83) |
|  `output_options?` | `readonly` | readonly `object`\[\] | The board options of the class’s outputs, each by its package and its id, whose constructors the output family that the class names holds, with those of the families that it hands its results to, which R names in every entry: those that the families read, and those that the renderers of their outputs read, since no renderer names any of its own. Core puts them on the board before it asks for a block’s first output, sends their values with every output request, and gives them to the renderer through its host’s option(). | [srcts/types/registry.ts:124](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L124) |
|  `renderers?` | `readonly` | readonly `object`\[\] | The renderers of the class’s outputs: that of the output family that the class names, and of each family that it hands its results to, each the one that the deployment names for the family in the blockr option `renderers`, or else the family’s own. Core loads them all before it asks for a block’s first output. Each output names the one that draws it. | [srcts/types/registry.ts:137](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/registry.ts#L137) |
