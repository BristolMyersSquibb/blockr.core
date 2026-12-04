# Stubs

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

## Hosts

### stubBlockHost()

> **stubBlockHost**\<`S`\>(`fixture`, `options?`):
> [`StubBlockHost`](#stubblockhost-2)\<`S`\>

Defined in:
[srcts/stubs/block.ts:136](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L136)

A stub of the host of a block’s UI module, which answers the module’s
requests from its class’s fixture file, the one that the class’s R tests
write with expect_block_fixture(), and keeps a record of what the module
submitted. It refuses a submit that would leave the block in a state the
file does not list, so that the module tests check that the module
submits only states that R has checked to run, the pattern of
consumer-driven contract tests
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.5#testing>).
A file that the module sends, such as an upload, answers a request that
R recorded with that file.

#### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `S` *extends* [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> |

#### Parameters

| Parameter  | Type                                                   |
|------------|--------------------------------------------------------|
| `fixture`  | [`BlockFixture`](#blockfixture)                        |
| `options?` | [`StubBlockHostOptions`](#stubblockhostoptions)\<`S`\> |

#### Returns

[`StubBlockHost`](#stubblockhost-2)\<`S`\>

------------------------------------------------------------------------

### StubBlockHost

Defined in:
[srcts/stubs/block.ts:85](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L85)

The stub of a block’s host that stubBlockHost() returns: a
[`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost)
that keeps a record of what the module did, and through which a test
changes the block from outside the module.

#### Extends

- [`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost)\<`S`\>

#### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `S` *extends* [`State`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#state) | [`State`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#state) |

#### Properties

| Property | Modifier | Type | Description | Inherited from | Defined in |
|----|----|----|----|----|----|
|  `submitted` | `readonly` | readonly `S`\[\] | Each state that the module submitted, as the block would hold it once the submit applied, whether the fixture lists it or not. | \- | [srcts/stubs/block.ts:90](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L90) |
|  `requested` | `readonly` | readonly `object`\[\] | Each request that the module made, with the args it passed. | \- | [srcts/stubs/block.ts:92](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L92) |
|  `evaluated` | `readonly` | readonly [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\[\] | The parameters of each one-time evaluation that the module asked for. | \- | [srcts/stubs/block.ts:101](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L101) |
|  `notified` | `readonly` | readonly [`Raised`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#raised)\[\] | Each notification that the module raised and that holds, in the order they came. | \- | [srcts/stubs/block.ts:106](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L106) |
|  `logged` | `readonly` | readonly [`LogLine`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#logline)\[\] | Each line that the module logged through `log`, at every level, in the order they came, naming the package of the block’s class. | \- | [srcts/stubs/block.ts:111](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L111) |
|  `block` | `readonly` | `string` | The block’s id. | [`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost).[`block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#property-blockhostblock) | [srcts/types/hosts.ts:107](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L107) |
|  `class` | `readonly` | [`RegistryId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#registryid) | Its block class, since one module may serve several. | [`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost).[`class`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#property-blockhostclass) | [srcts/types/hosts.ts:109](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L109) |
|  `log` | `readonly` | [`Log`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#log) | A log whose lines name the package of the block’s class, or none for a class that is defined outside a package, as [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s log() gives a plugin’s. | [`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost).[`log`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#property-blockhostlog) | [srcts/types/hosts.ts:170](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L170) |
|  `core` | `readonly` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) | The [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) of the board that the host was made on, as frontends and plugins get it, for what the module reads or does beyond its own block. | [`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost).[`core`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#property-blockhostcore) | [srcts/types/hosts.ts:175](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L175) |

#### Methods

##### setState()

> **setState**(`state`): `void`

Defined in:
[srcts/stubs/block.ts:116](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L116)

Sets the block’s state from outside the module, as undo, the assistant
or a plugin does, and announces it.

###### Parameters

| Parameter | Type |
|-----------|------|
| `state`   | `S`  |

###### Returns

`void`

##### setContext()

> **setContext**(`context`): `void`

Defined in:
[srcts/stubs/block.ts:121](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L121)

Changes what the context holds, as a new status or a new revision of an
input does, and announces it.

###### Parameters

| Parameter | Type                          |
|-----------|-------------------------------|
| `context` | [`StubContext`](#stubcontext) |

###### Returns

`void`

##### state()

> **state**(): `S`

Defined in:
[srcts/types/hosts.ts:111](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L111)

The block’s current state.

###### Returns

`S`

###### Inherited from

[`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost).[`state`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhoststate)

##### context()

> **context**():
> [`BlockContext`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockcontext)

Defined in:
[srcts/types/hosts.ts:113](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L113)

What the client knows of the block besides its state.

###### Returns

[`BlockContext`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockcontext)

###### Inherited from

[`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost).[`context`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhostcontext)

##### on()

> **on**(`event`, `fn`): () =\> `void`

Defined in:
[srcts/types/hosts.ts:118](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L118)

Calls `fn` whenever the block’s state or its context changes, as “state”
and “context” announce, until the function that it returns runs.

###### Parameters

| Parameter | Type                     |
|-----------|--------------------------|
| `event`   | `"state"` \| `"context"` |
| `fn`      | () =\> `void`            |

###### Returns

() =\> `void`

###### Inherited from

[`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost).[`on`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhoston)

##### submit()

> **submit**(`change`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/types/hosts.ts:132](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L132)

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

###### Inherited from

[`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost).[`submit`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhostsubmit)

##### request()

> **request**\<`T`\>(`name`, `args?`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
> \| `T`\>

Defined in:
[srcts/types/hosts.ts:138](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L138)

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

###### Inherited from

[`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost).[`request`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhostrequest)

##### evaluate()

> **evaluate**(`params`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`BlockStatus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#blockstatus)\>

Defined in:
[srcts/types/hosts.ts:147](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L147)

A one-time evaluation of the block with parameters, which its
block_eval() method reads, such as a save button’s `{ save: true }`.

###### Parameters

| Parameter | Type |
|----|----|
| `params` | [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\> |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`BlockStatus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#blockstatus)\>

###### Inherited from

[`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost).[`evaluate`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhostevaluate)

##### id()

> **id**\<`P`\>(`pkg`, `id`):
> [`Id`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#id)\<`P`\>

Defined in:
[srcts/types/hosts.ts:153](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L153)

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

###### Inherited from

[`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost).[`id`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhostid)

##### module()

> **module**\<`T`\>(`id`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`T`\>

Defined in:
[srcts/types/hosts.ts:158](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L158)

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

###### Inherited from

[`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost).[`module`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhostmodule)

##### notify()

> **notify**(`notification`): () =\> `void`

Defined in:
[srcts/types/hosts.ts:164](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L164)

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

###### Inherited from

[`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost).[`notify`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhostnotify)

------------------------------------------------------------------------

### StubBlockHostOptions

Defined in:
[srcts/stubs/block.ts:44](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L44)

What stubBlockHost() takes beside the fixture.

#### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `S` *extends* [`State`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#state) | [`State`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#state) |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `state?` | `readonly` | `S` | The block’s state, the first that the fixture lists unless given. | [srcts/stubs/block.ts:46](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L46) |
|  `block?` | `readonly` | `string` | The block’s id, “block” unless given. | [srcts/stubs/block.ts:48](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L48) |
|  `class?` | `readonly` | `object` | The block’s class, `{ package: null, id: "stub" }` unless given. | [srcts/stubs/block.ts:50](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L50) |
| `class.package` | `readonly` | `string` \| `null` | The package of the class, or null for a class that an app script defines. | [srcts/stubs/block.ts:54](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L54) |
| `class.id` | `readonly` | `string` | The class’s id within its package. | [srcts/stubs/block.ts:56](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L56) |
|  `context?` | `readonly` | [`StubContext`](#stubcontext) | What the context holds, a ready block with no linked inputs and no board options unless given. | [srcts/stubs/block.ts:62](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L62) |
|  `evaluate?` | `readonly` | (`params`) =\> [`BlockStatus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#blockstatus) \| [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`BlockStatus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#blockstatus)\> | What evaluate() resolves with, the status that the context holds unless given. | [srcts/stubs/block.ts:67](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L67) |
|  `modules?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, `unknown`\>\>\>\> | The modules that other packages offer, by package and then by id, as `{ "blockr.core": { controls: … } }`. | [srcts/stubs/block.ts:72](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L72) |
|  `core?` | `readonly` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) | The [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) that the host carries as `core`, such as the `core` of stubCore(). Where the test gives none, reading `core` throws. | [srcts/stubs/block.ts:77](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L77) |

------------------------------------------------------------------------

### BlockFixture

Defined in:
[srcts/stubs/block.ts:17](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L17)

A block class’s fixture file, which the class’s R tests write with
expect_block_fixture().

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `states` | `readonly` | readonly [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\>\[\] | The states that a block of the class may hold, each as the block holds it. | [srcts/stubs/block.ts:21](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L21) |
|  `requests` | `readonly` | readonly `object`\[\] | What the class’s requests answered in R. | [srcts/stubs/block.ts:23](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/block.ts#L23) |

------------------------------------------------------------------------

### stubOptionHost()

> **stubOptionHost**\<`V`\>(`options`):
> [`StubOptionHost`](#stuboptionhost-2)\<`V`\>

Defined in:
[srcts/stubs/option.ts:73](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L73)

A stub of the host of a board option’s UI, which holds the board
option’s value, keeps a record of what the module submitted, and answers
the board option’s requests from the answers that a test gives.

#### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `V` *extends* [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

#### Parameters

| Parameter | Type                                                     |
|-----------|----------------------------------------------------------|
| `options` | [`StubOptionHostOptions`](#stuboptionhostoptions)\<`V`\> |

#### Returns

[`StubOptionHost`](#stuboptionhost-2)\<`V`\>

------------------------------------------------------------------------

### StubOptionHost

Defined in:
[srcts/stubs/option.ts:41](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L41)

The stub of a board option’s host that stubOptionHost() returns: an
[`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost)
that keeps a record of what the module did, and through which a test
sets the value from outside the module.

#### Extends

- [`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost)\<`V`\>

#### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `V` *extends* [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

#### Properties

| Property | Modifier | Type | Description | Inherited from | Defined in |
|----|----|----|----|----|----|
|  `submitted` | `readonly` | readonly `V`\[\] | Each value that the module submitted. | \- | [srcts/stubs/option.ts:43](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L43) |
|  `requested` | `readonly` | readonly `object`\[\] | Each request that the module made, with its args. | \- | [srcts/stubs/option.ts:45](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L45) |
|  `notified` | `readonly` | readonly [`Raised`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#raised)\[\] | Each notification that the module raised and that holds, in the order they came. | \- | [srcts/stubs/option.ts:55](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L55) |
|  `logged` | `readonly` | readonly [`LogLine`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#logline)\[\] | Each line that the module logged through `log`, at every level, in the order they came, naming no package. | \- | [srcts/stubs/option.ts:60](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L60) |
|  `option` | `readonly` | [`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid) | The board option’s id. | [`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost).[`option`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#property-optionhostoption) | [srcts/types/hosts.ts:241](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L241) |
|  `log` | `readonly` | [`Log`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#log) | A log whose lines name the package that defines the board option. | [`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost).[`log`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#property-optionhostlog) | [srcts/types/hosts.ts:275](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L275) |
|  `core` | `readonly` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) | The [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) of the board that the host was made on, as frontends and plugins get it, for what the module reads or does beyond its own board option. | [`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost).[`core`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#property-optionhostcore) | [srcts/types/hosts.ts:281](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L281) |

#### Methods

##### setValue()

> **setValue**(`value`): `void`

Defined in:
[srcts/stubs/option.ts:65](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L65)

Sets the value from outside the module, as the assistant or another
frontend’s control does, and announces it.

###### Parameters

| Parameter | Type |
|-----------|------|
| `value`   | `V`  |

###### Returns

`void`

##### value()

> **value**(): `V`

Defined in:
[srcts/types/hosts.ts:247](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L247)

The board option’s value in the board, which core adds to the board with
the board option’s default before it calls render(), where the board
lacks it. The host announces each change of it through “value”.

###### Returns

`V`

###### Inherited from

[`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost).[`value`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhostvalue)

##### on()

> **on**(`event`, `fn`): () =\> `void`

Defined in:
[srcts/types/hosts.ts:252](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L252)

Calls `fn` whenever the board option’s value changes, as “value”
announces, until the function that it returns runs.

###### Parameters

| Parameter | Type          |
|-----------|---------------|
| `event`   | `"value"`     |
| `fn`      | () =\> `void` |

###### Returns

() =\> `void`

###### Inherited from

[`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost).[`on`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhoston)

##### submit()

> **submit**(`value`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/types/hosts.ts:261](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L261)

Runs core’s command that sets a board option. It rejects with what
refused it, which core also raises, about the board option, unless the
notifier in `opts` takes it, as for a block’s submit(). The guide
Editing the board follows a submit through the command registry and the
store
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/editing-the-board.html>).

###### Parameters

| Parameter        | Type                                      |
|------------------|-------------------------------------------|
| `value`          | `V`                                       |
| `opts?`          | { `notifier?`(`notifications`): `void`; } |
| `opts.notifier?` | (`notifications`) =\> `void`              |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

###### Inherited from

[`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost).[`submit`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhostsubmit)

##### request()

> **request**\<`T`\>(`name`, `args?`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
> \| `T`\>

Defined in:
[srcts/types/hosts.ts:263](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L263)

A request of the board option, never kept.

###### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `T` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

###### Parameters

| Parameter | Type |
|----|----|
| `name` | `string` |
| `args?` | [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\> |
| `opts?` | [`HostRequestOpts`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Requests.html#hostrequestopts) |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
\| `T`\>

###### Inherited from

[`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost).[`request`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhostrequest)

##### notify()

> **notify**(`notification`): () =\> `void`

Defined in:
[srcts/types/hosts.ts:273](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L273)

Raises a notification of the module’s, which concerns the board option
unless it names another board object, and holds until the function that
it returns runs or the mount ends.

###### Parameters

| Parameter | Type |
|----|----|
| `notification` | [`Raised`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#raised) |

###### Returns

() =\> `void`

###### Inherited from

[`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost).[`notify`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhostnotify)

------------------------------------------------------------------------

### StubOptionHostOptions

Defined in:
[srcts/stubs/option.ts:22](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L22)

What stubOptionHost() takes.

#### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `V` *extends* [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `option` | `readonly` | [`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid) | The board option’s id. | [srcts/stubs/option.ts:24](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L24) |
|  `value` | `readonly` | `V` | The board option’s value as the module mounts. | [srcts/stubs/option.ts:26](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L26) |
|  `requests?` | `readonly` | readonly [`Answered`](#answered)\[\] | What the board option’s requests answer. | [srcts/stubs/option.ts:28](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L28) |
|  `core?` | `readonly` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) | The [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) that the host carries as `core`, such as the `core` of stubCore(). Where the test gives none, reading `core` throws. | [srcts/stubs/option.ts:33](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L33) |

------------------------------------------------------------------------

### Answered

Defined in:
[srcts/stubs/option.ts:12](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L12)

What a request answers, given its name and the args it is called with.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `name` | `readonly` | `string` | The request’s name. | [srcts/stubs/option.ts:14](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L14) |
|  `args?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | The args that the request is called with, none unless given. | [srcts/stubs/option.ts:16](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L16) |
|  `answer` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | What the request answers. | [srcts/stubs/option.ts:18](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/option.ts#L18) |

------------------------------------------------------------------------

### stubOutputHost()

> **stubOutputHost**(`options?`): [`StubOutputHost`](#stuboutputhost-2)

Defined in:
[srcts/stubs/output.ts:111](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L111)

A stub of the host of an output’s renderer, which holds an output,
answers the renderer’s change of parameters from its output class’s
fixtures, those that R’s constructor writes, and keeps a record of what
the renderer emitted and asked for.

#### Parameters

| Parameter  | Type                                              |
|------------|---------------------------------------------------|
| `options?` | [`StubOutputHostOptions`](#stuboutputhostoptions) |

#### Returns

[`StubOutputHost`](#stuboutputhost-2)

------------------------------------------------------------------------

### StubOutputHost

Defined in:
[srcts/stubs/output.ts:62](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L62)

The stub of an output’s host that stubOutputHost() returns: an
[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost)
that keeps a record of what the renderer did, and through which a test
hands the renderer another output.

#### Extends

- [`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost)

#### Properties

| Property | Modifier | Type | Description | Inherited from | Defined in |
|----|----|----|----|----|----|
|  `emitted` | `readonly` | readonly `object`\[\] | Each event the renderer emitted. | \- | [srcts/stubs/output.ts:64](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L64) |
|  `asked` | `readonly` | readonly [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\[\] | The parameters of each setParams(). | \- | [srcts/stubs/output.ts:71](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L71) |
|  `requested` | `readonly` | readonly `object`\[\] | Each request that the renderer made, with its args and its scope. | \- | [srcts/stubs/output.ts:73](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L73) |
|  `notified` | `readonly` | readonly [`Raised`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#raised)\[\] | Each notification that the renderer raised and that holds, in the order they came. | \- | [srcts/stubs/output.ts:85](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L85) |
|  `logged` | `readonly` | readonly [`LogLine`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#logline)\[\] | Each line that the renderer logged through `log`, at every level, in the order they came, naming no package. | \- | [srcts/stubs/output.ts:90](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L90) |
|  `block` | `readonly` | `string` | The id of the block whose output it holds. | [`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#property-outputhostblock) | [srcts/types/hosts.ts:293](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L293) |
|  `log` | `readonly` | [`Log`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#log) | A log whose lines name the package of the renderer. | [`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`log`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#property-outputhostlog) | [srcts/types/hosts.ts:366](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L366) |
|  `core` | `readonly` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) | The [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) of the board that the host was made on, as frontends and plugins get it, for what the renderer reads or does beyond the output it draws. | [`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`core`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#property-outputhostcore) | [srcts/types/hosts.ts:372](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L372) |

#### Methods

##### setOutput()

> **setOutput**(`output`, `body?`, `params?`): `void`

Defined in:
[srcts/stubs/output.ts:95](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L95)

Hands the renderer another output, as core does once R sends one, and
announces it.

###### Parameters

| Parameter | Type |
|----|----|
| `output` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |
| `body?` | [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) \| `null` |
| `params?` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

###### Returns

`void`

##### setLoading()

> **setLoading**(`loading`): `void`

Defined in:
[srcts/stubs/output.ts:97](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L97)

Says whether core is asking R for a newer output, and announces it.

###### Parameters

| Parameter | Type      |
|-----------|-----------|
| `loading` | `boolean` |

###### Returns

`void`

##### setError()

> **setError**(`error`): `void`

Defined in:
[srcts/stubs/output.ts:102](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L102)

Says why the latest ask failed, or with null that none failed, and
announces it.

###### Parameters

| Parameter | Type |
|----|----|
| `error` | [`Condition`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#condition) \| [`CoreFailure`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#corefailure) \| `null` |

###### Returns

`void`

##### output()

> **output**():
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

Defined in:
[srcts/types/hosts.ts:298](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L298)

The output it holds, which its block class’s coercion made from the
block’s result.

###### Returns

[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

###### Inherited from

[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`output`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostoutput)

##### body()

> **body**(): [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
> \| `null`

Defined in:
[srcts/types/hosts.ts:300](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L300)

The binary body it came with, if any, such as a plot’s PNG.

###### Returns

[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) \| `null`

###### Inherited from

[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`body`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostbody)

##### params()

> **params**():
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

Defined in:
[srcts/types/hosts.ts:305](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L305)

The parameters that the output it holds was made with, such as a table’s
page and sort.

###### Returns

[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

###### Inherited from

[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`params`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostparams)

##### option()

> **option**(`id`):
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

Defined in:
[srcts/types/hosts.ts:312](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L312)

The value of a board option that the output family of its block’s class
names for its outputs, as the output it holds was asked with. It throws
for any other id, a misspelled one included, naming the block’s class,
the renderer and the id.

###### Parameters

| Parameter | Type |
|----|----|
| `id` | [`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid) |

###### Returns

[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

###### Inherited from

[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`option`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostoption)

##### id()

> **id**\<`P`\>(`pkg`, `id`):
> [`Id`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#id)\<`P`\>

Defined in:
[srcts/types/hosts.ts:318](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L318)

The id of what a package defines, as
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
id() gives it, for the renderer’s calls that take one, as
`option(host.id("blockr.core", "n_rows"))`.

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

###### Inherited from

[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`id`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostid)

##### loading()

> **loading**(): `boolean`

Defined in:
[srcts/types/hosts.ts:320](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L320)

Whether core is asking R for a newer output.

###### Returns

`boolean`

###### Inherited from

[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`loading`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostloading)

##### error()

> **error**():
> [`Condition`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#condition)
> \|
> [`CoreFailure`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#corefailure)
> \| `null`

Defined in:
[srcts/types/hosts.ts:327](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L327)

Why the latest ask failed, while output() keeps what it held: R’s
condition where R’s error reply holds one, and core’s failure otherwise.
Core raises it as a notification about the block too, which the frontend
places, so a renderer need not show it.

###### Returns

[`Condition`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#condition)
\|
[`CoreFailure`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#corefailure)
\| `null`

###### Inherited from

[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`error`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhosterror)

##### on()

> **on**(`event`, `fn`): () =\> `void`

Defined in:
[srcts/types/hosts.ts:334](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L334)

Calls `fn` whenever what the host gives changes: the output, its body
and its parameters, whether core is asking R for a newer output, or why
the latest ask failed, as “output” announces, until the function that it
returns runs.

###### Parameters

| Parameter | Type          |
|-----------|---------------|
| `event`   | `"output"`    |
| `fn`      | () =\> `void` |

###### Returns

() =\> `void`

###### Inherited from

[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`on`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhoston)

##### setParams()

> **setParams**(`params`): `void`

Defined in:
[srcts/types/hosts.ts:339](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L339)

Asks R for an output made with these, which params() returns once it
arrives.

###### Parameters

| Parameter | Type |
|----|----|
| `params` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

###### Returns

`void`

###### Inherited from

[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`setParams`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostsetparams)

##### request()

> **request**\<`T`\>(`name`, `args?`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
> \| `T`\>

Defined in:
[srcts/types/hosts.ts:348](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L348)

A request of its output class, or with the scope “renderer” one of the
renderer’s own, which R runs with the result that the output was made
from. The host holds it while the block reads stale or unevaluated,
sends it for the output of the block’s current revision once core holds
that output, and rejects it at once where the block reads failed,
invalid or waiting, with the block’s status.

###### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `T` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

###### Parameters

| Parameter | Type |
|----|----|
| `name` | `string` |
| `args?` | [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\> |
| `opts?` | [`OutputRequestOpts`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Requests.html#outputrequestopts) |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
\| `T`\>

###### Inherited from

[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`request`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostrequest)

##### emit()

> **emit**(`name`, `payload`): `void`

Defined in:
[srcts/types/hosts.ts:357](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L357)

Reports what the user did on the output, such as a selection, for a
plugin to act on.

###### Parameters

| Parameter | Type |
|----|----|
| `name` | `string` |
| `payload` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

###### Returns

`void`

###### Inherited from

[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`emit`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostemit)

##### notify()

> **notify**(`notification`): () =\> `void`

Defined in:
[srcts/types/hosts.ts:364](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/hosts.ts#L364)

Raises a notification of the renderer’s, which comes from the block,
naming the renderer, concerns the block unless it names another board
object, and holds until the function that it returns runs or the
renderer is unmounted.

###### Parameters

| Parameter | Type |
|----|----|
| `notification` | [`Raised`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#raised) |

###### Returns

() =\> `void`

###### Inherited from

[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).[`notify`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostnotify)

------------------------------------------------------------------------

### StubOutputHostOptions

Defined in:
[srcts/stubs/output.ts:16](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L16)

What stubOutputHost() takes.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `output?` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | The output that the host holds, the first of the fixtures unless given. | [srcts/stubs/output.ts:18](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L18) |
|  `body?` | `readonly` | [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) \| `null` | The output’s body, that of the first of the fixtures unless given. | [srcts/stubs/output.ts:20](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L20) |
|  `params?` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | The parameters that the output was asked with, those of the first of the fixtures unless given. | [srcts/stubs/output.ts:25](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L25) |
|  `block?` | `readonly` | `string` | The block’s id, “block” unless given. | [srcts/stubs/output.ts:27](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L27) |
|  `fixtures?` | `readonly` | [`OutputFixtures`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputfixtures)\<[`BlockOutput`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#blockoutput)\> | The output class’s fixtures, from which setParams() takes the output asked with those parameters. | [srcts/stubs/output.ts:32](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L32) |
|  `options?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\>\>\> | The values of the board options, which option() gives, throwing for any other id, by the package of each and then by its id: those given, or else those of the first of the fixtures where the host holds it. | [srcts/stubs/output.ts:38](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L38) |
|  `requests?` | `readonly` | readonly ([`Answered`](#answered) & `object`)\[\] | What the output class’s requests answer, and with the scope “renderer” the renderer’s own. | [srcts/stubs/output.ts:43](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L43) |
|  `core?` | `readonly` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) | The [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) that the host carries as `core`, such as the `core` of stubCore(). Where the test gives none, reading `core` throws. | [srcts/stubs/output.ts:54](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/output.ts#L54) |

------------------------------------------------------------------------

### StubContext

Defined in:
[srcts/stubs/util.ts:37](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/util.ts#L37)

What a test gives a stub’s block context: the block’s name, status and
linked inputs, and in `options` the values of the board options that the
block’s class reads, by the package of each and then by its id, as the
board holds them, as `{ "blockr.core": { n_rows: 5 } }`.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `name?` | `readonly` | `string` | The block’s name, “Block” unless given. | [srcts/stubs/util.ts:39](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/util.ts#L39) |
|  `status?` | `readonly` | [`BlockStatus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#blockstatus) | The block’s status, that of a ready block unless given. | [srcts/stubs/util.ts:41](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/util.ts#L41) |
|  `inputs?` | `readonly` | readonly `object`\[\] | The block’s linked inputs, none unless given. | [srcts/stubs/util.ts:43](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/util.ts#L43) |
|  `options?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\>\>\> | The values of the board options that the block’s class reads, by the package of each and then by its id, none unless given. | [srcts/stubs/util.ts:48](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/util.ts#L48) |

------------------------------------------------------------------------

### READY

> `const` **READY**:
> [`BlockStatus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#blockstatus)

Defined in:
[srcts/stubs/util.ts:17](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/util.ts#L17)

The status of a block that R evaluated at its first revision, with no
conditions.

## Mounting

### mount()

> **mount**(`exports`, `host`, `el?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Mounted`](#mounted)\>

Defined in:
[srcts/stubs/mount.ts:25](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/mount.ts#L25)

Mounts the module, given as what it exports, in a new element unless one
is given, and resolves once its render() has. Where the module does not
declare core’s JS API major or has no render(), it rejects as core’s
mounts refuse such a module, with the same
[ModuleError](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#moduleerror).
It rejects too where the module’s render() throws.

#### Parameters

| Parameter | Type |
|----|----|
| `exports` | `unknown` |
| `host` | `unknown` |
| `el?` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |

#### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Mounted`](#mounted)\>

------------------------------------------------------------------------

### Mounted

Defined in:
[srcts/stubs/mount.ts:9](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/mount.ts#L9)

A module that mount() mounted, which the test unmounts.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `el` | `readonly` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) | The element the module draws in. | [srcts/stubs/mount.ts:11](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/mount.ts#L11) |
|  `signal` | `readonly` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) | The signal that core gives the module, which unmount() aborts. | [srcts/stubs/mount.ts:13](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/mount.ts#L13) |

#### Methods

##### unmount()

> **unmount**(): `void`

Defined in:
[srcts/stubs/mount.ts:15](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/mount.ts#L15)

Aborts the signal and runs the module’s cleanup.

###### Returns

`void`

## Core

### stubCore()

> **stubCore**(`options?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`StubCore`](#stubcore-2)\>

Defined in:
[srcts/stubs/core.ts:278](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L278)

A
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
for tests, whose store, command registry and scheduler are core’s own
and whose replies from R come from the fixtures of the wire protocol,
those that both test suites round-trip, so that a frontend or a plugin
runs in a test runner on a board, needing neither R nor a browser
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#testing>).

Core starts as it does on the page: it imports the module of the class
of each of the app’s plugins and of each board option that R’s reply
names, those that the test gives and core’s own, registers them, opens
the board of R’s reply to hello, draws it with the app’s frontend where
the test gives an element to draw in, and runs the app’s plugins, which
the reply names, their start, update and migrate included. The frontend
is the app’s plugin whose class has `frontend`, core’s basic frontend
for the reply of the fixture hello. A board that the test opens later
through the store’s open() starts core again, as on the page. Where one
of those modules fails to load, or core refuses what it defines, core
opens no board, as on the page, and stubCore() rejects with why, so that
a package’s test fails at once where one of its modules breaks a rule.
R, played from the fixtures, replies to the client’s hello with the
reply of the fixture hello unless given, and drops what it holds at a
later hello, as R does. It evaluates every block as ok, makes a block’s
output from the sample outputs of its class’s renderer, and answers a
request with what the test gives. Core keeps the user’s picks of the
board options that keep their value with the user, such as dark_mode, in
a local storage of the stub’s own, which holds none as the stub starts.
So each such board option starts at its default, whatever another test
picked. Core runs each menu of board actions as on the page, and draws
none: the test opens the menu of a target, or takes the menu that is
open, and picks its rows by their labels, as [`StubMenu`](#stubmenu) has
it. Core shows each advanced action in its dialog, as on the page, where
neither the caller nor the frontend shows it, and draws no modal: the
test takes the advanced action that the dialog shows, and reads the
element in which core renders it, as [`StubAdvanced`](#stubadvanced) has
it.

#### Parameters

| Parameter  | Type                                  |
|------------|---------------------------------------|
| `options?` | [`StubCoreOptions`](#stubcoreoptions) |

#### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`StubCore`](#stubcore-2)\>

------------------------------------------------------------------------

### StubCore

Defined in:
[srcts/stubs/core.ts:196](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L196)

What stubCore() resolves with: the
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
of the board that is open, what core sent R, and the means to drive the
menus and the advanced actions that core runs.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `core` | `readonly` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) | The [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) of the board that is open, which core makes anew for each board that opens. | [srcts/stubs/core.ts:201](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L201) |
|  `sent` | `readonly` | readonly [`Request`](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/inst/protocol/README.md#messages)\[\] | Each message that core sent R, in order, each session’s hello included. | [srcts/stubs/core.ts:203](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L203) |
|  `settled` | `readonly` | () =\> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\> | Resolves once R has replied to every request that core sent, and core has sent nothing more for a few turns of the event loop, as the scheduler sends what it plans with a timer. It needs real timers. Where the test runs in React’s act() environment, as blockr.ui’s stubs set it up, each turn runs inside act(), so that React draws what R’s replies change without warning of an update outside act(). | [srcts/stubs/core.ts:212](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L212) |
|  `logged` | `readonly` | readonly [`LogLine`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#logline)\[\] | Each line that core and the modules on the page logged while the stub ran, at every level, in the order they came. Each goes on to the logger that the page would write it with too, the console unless a test put another in its place. | [srcts/stubs/core.ts:219](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L219) |
|  `stop` | `readonly` | () =\> `void` | Ends what core started, and what the stub logged with it. | [srcts/stubs/core.ts:239](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L239) |

#### Methods

##### menu()

###### Call Signature

> **menu**(`target`, `opts?`): [`StubMenu`](#stubmenu)

Defined in:
[srcts/stubs/core.ts:227](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L227)

Opens the menu of the target, as core.boardActions.menu() does, at the
top left corner of the page’s body, to which the keyboard’s focus
returns as the menu closes, and returns the menu, which the test drives
as a user would, picking rows by their labels. It throws where on()
gives the target no board action, so that no menu opens.

###### Parameters

| Parameter | Type |
|----|----|
| `target` | [`Target`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#target) |
| `opts?` | [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`MenuOpts`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#menuopts), `"anchor"` \| `"el"`\> |

###### Returns

[`StubMenu`](#stubmenu)

###### Call Signature

> **menu**(): [`StubMenu`](#stubmenu) \| `undefined`

Defined in:
[srcts/stubs/core.ts:232](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L232)

The menu that is open, as trigger() or a frontend opened it, or
undefined where none is.

###### Returns

[`StubMenu`](#stubmenu) \| `undefined`

##### advanced()

> **advanced**(): [`StubAdvanced`](#stubadvanced) \| `undefined`

Defined in:
[srcts/stubs/core.ts:237](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L237)

The advanced action that core’s dialog shows, as a menu, trigger() or a
frontend opened it, or undefined where the dialog shows none.

###### Returns

[`StubAdvanced`](#stubadvanced) \| `undefined`

------------------------------------------------------------------------

### StubCoreOptions

Defined in:
[srcts/stubs/core.ts:106](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L106)

What stubCore() takes.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `hello?` | `readonly` | [`HelloReply`](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/inst/protocol/README.md#the-handshake) | R’s reply to hello, that of the fixture hello unless given. A reply that the test writes says in the entry of each of the app’s plugins whether R runs it as the frontend, in `frontend`, or as the storage plugin, in `storage`, as R’s reply does. Core refuses a class whose `frontend` or `storage` disagrees. | [srcts/stubs/core.ts:114](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L114) |
|  `blockrOptions?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | The values that R holds of blockr options, by name. R holds none unless given, so that the code that reads them takes its fallbacks. | [srcts/stubs/core.ts:119](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L119) |
|  `modules?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, `unknown`\>\> | What each module that core imports exports, by the URL that R serves it at. The stub gives the modules of core’s own plugin classes and board options, as the page imports them, unless the test gives its own. A module that the test leaves out fails to load, so that stubCore() rejects with why core opens no board. | [srcts/stubs/core.ts:128](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L128) |
|  `offered?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, `unknown`\>\>\>\> | What each module exports that R’s reply names by a package and an id, by the package and then by the id: the module of the class of one of the app’s plugins, the module of a board option, and a module that packages offer each other’s UIs, as { “blockr.test”: { notes_plugin: { api: 1, default: … }, compact: …, menu: … } }. R serves a module that the test gives here and that R’s reply names neither for a plugin nor for a board option nor as one that packages offer each other, which it then names so. | [srcts/stubs/core.ts:139](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L139) |
|  `evaluate?` | `readonly` | (`request`) =\> [`Partial`](https://www.typescriptlang.org/docs/handbook/utility-types.html#partialtype)\<[`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`EvaluateReply`](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/inst/protocol/README.md#evaluating-a-block), `"id"` \| `"block"` \| `"revision"`\>\> \| `undefined` | What R replies to an evaluation, beside its id, block and revision, ok with no conditions unless given. | [srcts/stubs/core.ts:144](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L144) |
|  `output?` | `readonly` | (`request`) =\> { `output`: [`BlockOutput`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#blockoutput) & [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>; `body?`: [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob); `conditions?`: readonly [`Condition`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#condition)\[\]; } \| `undefined` | The output that R makes, and the messages and warnings that R’s reply carries with it, as the output’s coercion raised them. R makes the first sample output of the renderer that the block’s class names unless given, and its reply carries no conditions unless given. | [srcts/stubs/core.ts:151](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L151) |
|  `answer?` | `readonly` | [`Answer`](#answer) | What R answers to a request of a block class, an output class, a renderer, a board option or a plugin. | [srcts/stubs/core.ts:165](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L165) |
|  `conditions?` | `readonly` | (`request`) =\> readonly [`Condition`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#condition)\[\] \| `undefined` | The messages and warnings that R’s reply to such a request carries, as the request’s function raised them, and none unless given. The reply carries them whether `answer` answers or throws. In a reply of error, they come before what `answer` threw, as R records each condition in the order it is raised. A reply to a request that `answer` gives no answer to carries none, since R then runs no function. | [srcts/stubs/core.ts:175](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L175) |
|  `el?` | `readonly` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) | The element in which core draws the board with its frontend. Without one, core draws no frontend and lets the scheduler send once the board is open. | [srcts/stubs/core.ts:181](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L181) |
|  `measure?` | `readonly` | [`Measure`](#measure) | Measures an output’s element, as [INFO](#info) for every element unless given. | [srcts/stubs/core.ts:183](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L183) |
|  `refuse?` | `readonly` | readonly (`"output"` \| `"cancel"` \| `"request"` \| `"hello"` \| `"forget"` \| `"blockr_options"` \| `"evaluate"`)\[\] | The kinds of request that the transport refuses to send, with an error, as a closed transport does. It sends every kind unless given. | [srcts/stubs/core.ts:188](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L188) |

------------------------------------------------------------------------

### Answer

> **Answer** = (`request`, `body`) =\>
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
> \| [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) \|
> `undefined` \|
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
> \| [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) \|
> `undefined`\>

Defined in:
[srcts/stubs/core.ts:100](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L100)

What R answers to a request, given the request and the file it sends, if
any: a value or a file, or undefined for no answer, which R replies to
with an error. A function that throws has R reply error with what it
threw.

#### Parameters

| Parameter | Type |
|----|----|
| `request` | [`Request`](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/inst/protocol/README.md#messages) |
| `body` | [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) \| `undefined` |

#### Returns

[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
\| [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) \|
`undefined` \|
[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
\| [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) \|
`undefined`\>

------------------------------------------------------------------------

### Measure

Defined in:
[srcts/mount/measure.ts:15](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/mount/measure.ts#L15)

What measures an output’s element for the output’s `info`, as core does
through the DOM, and as a test of core’s stub may do in its place.

#### Methods

##### info()

> **info**(`el`):
> [`OutputInfo`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputinfo)
> \| `null`

Defined in:
[srcts/mount/measure.ts:17](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/mount/measure.ts#L17)

What the element measures, or null where it measures 0 by 0.

###### Parameters

| Parameter | Type |
|----|----|
| `el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |

###### Returns

[`OutputInfo`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputinfo)
\| `null`

##### watch()

> **watch**(`el`, `fn`): () =\> `void`

Defined in:
[srcts/mount/measure.ts:22](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/mount/measure.ts#L22)

Calls `fn` whenever what the element measures may have changed: its
size, the display’s pixel ratio or the page’s theme. It returns what
stops it.

###### Parameters

| Parameter | Type |
|----|----|
| `el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `fn` | () =\> `void` |

###### Returns

() =\> `void`

------------------------------------------------------------------------

### HELLO

> `const` **HELLO**:
> [`HelloReply`](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/inst/protocol/README.md#the-handshake)

Defined in:
[srcts/stubs/core.ts:58](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L58)

R’s reply to hello in the fixture hello: the board of a core app, with
the block registry of core’s block classes.

------------------------------------------------------------------------

### INFO

> `const` **INFO**:
> [`OutputInfo`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputinfo)

Defined in:
[srcts/stubs/core.ts:85](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/core.ts#L85)

What an element measures for an output’s info: a panel of 640 by 400 CSS
pixels on a display of pixel ratio 1, in a light theme.

------------------------------------------------------------------------

### StubMenu

Defined in:
[srcts/stubs/menu.ts:16](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/menu.ts#L16)

A menu of board actions, which a test drives as a user would. Each
member does nothing once the menu has closed.

#### Methods

##### level()

> **level**():
> [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`ShownLevel`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#shownlevel),
> `"id"`\> \| `undefined`

Defined in:
[srcts/stubs/menu.ts:24](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/menu.ts#L24)

The level that the menu shows now: its title, the filter’s text where it
has a filter, whether Escape goes back a level, whether it loads, the
message in place of its rows where a promise rejected, and the rows that
the filter leaves, without their functions. It is undefined once the
menu has closed.

###### Returns

[`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`ShownLevel`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#shownlevel),
`"id"`\> \| `undefined`

##### closed()

> **closed**(): `boolean`

Defined in:
[srcts/stubs/menu.ts:26](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/menu.ts#L26)

Whether the menu has closed.

###### Returns

`boolean`

##### pick()

> **pick**(`label?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/stubs/menu.ts:36](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/menu.ts#L36)

Picks the first row with the label given, as a click on it does: an item
runs its batch or opens the next level, and a text row submits its
value, as Enter in it does. Without a label, it is Enter in the filter,
which picks the first row left. It resolves once what the pick started
has settled: the next level shows, or the menu has closed and its batch
has run. It rejects with the refusal where the store or the command
registry refuses the batch, and throws where the level shows no row with
the label.

###### Parameters

| Parameter | Type     |
|-----------|----------|
| `label?`  | `string` |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

##### openAdvanced()

> **openAdvanced**(`label?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/stubs/menu.ts:43](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/menu.ts#L43)

Clicks the open icon of the item with the label given, or without a
label, the level’s, which closes the menu and opens the board action’s
advanced action. It resolves once the advanced action ends, and throws
where the item or the level shows no open icon.

###### Parameters

| Parameter | Type     |
|-----------|----------|
| `label?`  | `string` |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

##### tick()

> **tick**(`row`, `choice`): `void`

Defined in:
[srcts/stubs/menu.ts:49](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/menu.ts#L49)

Ticks the choice with the label given of the multi with the label given,
or unticks it, as a click on it does. It throws where the level shows no
such choice.

###### Parameters

| Parameter | Type     |
|-----------|----------|
| `row`     | `string` |
| `choice`  | `string` |

###### Returns

`void`

##### type()

> **type**(`value`, `row?`): `void`

Defined in:
[srcts/stubs/menu.ts:55](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/menu.ts#L55)

Types the value into the text row with the label given, in place of what
it holds, or into the filter without a label. It throws where the level
shows no such text row.

###### Parameters

| Parameter | Type     |
|-----------|----------|
| `value`   | `string` |
| `row?`    | `string` |

###### Returns

`void`

##### escape()

> **escape**(): `void`

Defined in:
[srcts/stubs/menu.ts:59](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/menu.ts#L59)

Escape, which goes back a level, or closes the menu from its first
level.

###### Returns

`void`

##### close()

> **close**():
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/stubs/menu.ts:64](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/menu.ts#L64)

A click outside the menu, which applies the ticks of a multi. It
resolves once the batch that they apply has run, and rejects with the
refusal.

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

------------------------------------------------------------------------

### StubAdvanced

Defined in:
[srcts/stubs/advanced.ts:18](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/advanced.ts#L18)

An advanced action that core shows in its dialog. Each member does
nothing once the dialog has closed.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `id` | `readonly` | [`BoardActionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#boardactionid) | The board action’s id, as core hands a frontend’s place it. | [srcts/stubs/advanced.ts:20](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/advanced.ts#L20) |
|  `title` | `readonly` | `string` | The dialog’s title, the board action’s label. | [srcts/stubs/advanced.ts:22](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/advanced.ts#L22) |
|  `target` | `readonly` | [`Target`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#target) | The target that the advanced action opened on. | [srcts/stubs/advanced.ts:24](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/advanced.ts#L24) |
|  `el` | `readonly` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) | The element in which core renders the advanced action, at the end of the page’s body until the dialog closes. | [srcts/stubs/advanced.ts:29](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/advanced.ts#L29) |

#### Methods

##### closed()

> **closed**(): `boolean`

Defined in:
[srcts/stubs/advanced.ts:34](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/advanced.ts#L34)

Whether the dialog has closed, as it does once done() ends the advanced
action.

###### Returns

`boolean`

##### close()

> **close**(): `void`

Defined in:
[srcts/stubs/advanced.ts:36](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/advanced.ts#L36)

Closes the dialog, as Escape or its Close button does.

###### Returns

`void`

## Menu modules

### menuModuleTests()

> **menuModuleTests**(`exports`): readonly
> [`MenuModuleTest`](#menumoduletest)\[\]

Defined in:
[srcts/stubs/menu-module.ts:72](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/menu-module.ts#L72)

The tests of the module, given as what it exports, as a package’s test
imports it. Where the module does not declare core’s JS API major or has
no default export with a render() function, each rejects as core refuses
such a module, with the same
[ModuleError](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#moduleerror).

#### Parameters

| Parameter | Type      |
|-----------|-----------|
| `exports` | `unknown` |

#### Returns

readonly [`MenuModuleTest`](#menumoduletest)\[\]

------------------------------------------------------------------------

### MenuModuleTest

Defined in:
[srcts/stubs/menu-module.ts:58](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/menu-module.ts#L58)

One test of a module that draws the menus of board actions.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `name` | `readonly` | `string` | What the test checks, as a test runner names it. | [srcts/stubs/menu-module.ts:60](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/menu-module.ts#L60) |
|  `run` | `readonly` | () =\> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\> | Runs the test, and rejects with what the module failed to do. | [srcts/stubs/menu-module.ts:62](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/stubs/menu-module.ts#L62) |

## Ids

### id()

> **id**\<`P`\>(`pkg`, `id`):
> [`Id`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#id)\<`P`\>

Defined in:
[srcts/internal/interned.ts:34](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/internal/interned.ts#L34)

The id of `id` in `pkg`, the same object for the same pair, or for a pkg
of null, the id of what an app script defines. It throws a TypeError for
a package or an id that is no non-empty string.

#### Type Parameters

| Type Parameter                    |
|-----------------------------------|
|  `P` *extends* `string` \| `null` |

#### Parameters

| Parameter | Type     |
|-----------|----------|
| `pkg`     | `P`      |
| `id`      | `string` |

#### Returns

[`Id`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#id)\<`P`\>
