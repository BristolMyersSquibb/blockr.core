# Store

The store, which holds the board, and the deltas in which every change
to the board passes through it.

Import them from `@blockr/core`.

## Store

Defined in:
[srcts/store/store.ts:64](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L64)

The store, which holds a board, and through which every change to it
passes, as a delta, whoever makes it. There is one per board, which core
creates and hands to plugins, a frontend among them, and to modules
through
[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
and their hosts. Its getters return the same object until the change
that replaces it is announced, as React’s `useSyncExternalStore` needs.
The guide to the store, deltas and steps explains how the store applies,
checks and undoes a step, and how it opens and saves a board
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html>).

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `plugins` | `readonly` | [`Plugins`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#plugins) | The plugin classes packages define, by id. | [srcts/store/store.ts:309](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L309) |
|  `options` | `readonly` | [`Options`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#options) | The board options packages define, by id. | [srcts/store/store.ts:311](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L311) |

### Methods

#### board()

> **board**():
> [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board)

Defined in:
[srcts/store/store.ts:69](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L69)

The current board, whose changes subscribe() announces. The store holds
none until it opens one, and throws until then.

##### Returns

[`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board)

#### hasBoard()

> **hasBoard**(): `boolean`

Defined in:
[srcts/store/store.ts:71](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L71)

Whether the store holds a board. It holds one once it has opened one.

##### Returns

`boolean`

#### locked()

> **locked**(`block`): `boolean`

Defined in:
[srcts/store/store.ts:78](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L78)

Whether a lock fixes the block’s state: the board lock is on and the
block’s `locked` is not false, so that a block whose `locked` is null
follows the board lock. A frontend reads it, rather than the block’s
`locked`, to know which blocks a reader may still change.

##### Parameters

| Parameter | Type     |
|-----------|----------|
| `block`   | `string` |

##### Returns

`boolean`

#### subscribe()

> **subscribe**(`fn`): () =\> `void`

Defined in:
[srcts/store/store.ts:83](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L83)

Calls `fn` after every commit, once for each delta as expanded, and
after every opening of a board, with the board as it then is.

##### Parameters

| Parameter | Type                           |
|-----------|--------------------------------|
| `fn`      | (`change`, `board`) =\> `void` |

##### Returns

() =\> `void`

#### apply()

> **apply**(`delta`, `origin?`, `opts?`): `boolean`

Defined in:
[srcts/store/store.ts:117](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L117)

Expands, checks, commits and announces the deltas as one step of the
origin, “user” unless given, or throws a [StoreError](#storeerror)
naming what rejected them, having changed nothing. What changes nothing
makes no step: a delta that changes nothing is no delta, and a step
keeps of the others only what they change. The step goes onto the end of
the undo list with its origin, and empties the redo list, whoever took
the steps there. Once the undo list holds more steps than it keeps, the
store drops the oldest (undo()). The store keeps no inverse of board
option values, nor of a delta with `undo: false`, which the command
registry sets on each delta of a command with `undo: false`. It applies
and announces such a delta as any other. A step of which it keeps no
inverse is no undo step: it leaves the undo and redo lists as they are.
It returns whether the step took an undo step: false for no deltas, or
where they change nothing. A subscriber cannot tell that from the deltas
it hears, since an inverse holds only what a delta changed. Given
`{ undo: false }`, the store sets `undo: false` on every delta of the
step, and announces each delta with it. Once the last delta is in, the
store calls the afterStep of each plugin’s class that has one. It
applies what they return as one more delta of the step, which it
announces last, with the step’s origin. That delta takes `undo: false`
where the step’s own deltas take no undo step. So what afterStep returns
never makes an undo step of a step that takes none. Under the board
lock, it refuses every delta but one that changes the state of a block
that the board lock leaves open, a board option’s value or what sits
inside a plugin’s state, which the plugin locks itself. Through
[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
core tells the user why the store refused the deltas, or hands that
notification to the notifier in `opts`, before apply() throws. The store
itself ignores the notifier, as it does for undo(), redo() and open().

##### Parameters

| Parameter | Type |
|----|----|
| `delta` | [`Delta`](#delta) \| readonly [`Delta`](#delta)\[\] |
| `origin?` | [`Origin`](#origin) |
| `opts?` | { `undo?`: `false`; `notifier?`(`notifications`): `void`; } |
| `opts.undo?` | `false` |
| `opts.notifier?` | (`notifications`) =\> `void` |

##### Returns

`boolean`

#### dryRun()

> **dryRun**(`delta`):
> [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board)

Defined in:
[srcts/store/store.ts:133](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L133)

The board that the deltas leave as apply() applies them: it expands and
checks them as apply() does, or throws the [StoreError](#storeerror)
that apply() would throw for them, but commits nothing, announces
nothing and keeps no undo step. So it may run while the store applies or
announces a change. It calls no plugin class’s afterStep, which apply()
calls once the last delta is in. The command registry plans each command
of a batch on the board that a dry run of the deltas of the commands
before it gives. That is the board between the deltas of the step, where
no afterStep has run yet.

##### Parameters

| Parameter | Type                                                |
|-----------|-----------------------------------------------------|
| `delta`   | [`Delta`](#delta) \| readonly [`Delta`](#delta)\[\] |

##### Returns

[`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board)

#### open()

> **open**(`text?`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Dropped`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#dropped)\[\]\>

Defined in:
[srcts/store/store.ts:149](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L149)

Opens a JSON board given as its text, or where no text is given, the
opening board that R sent with the reply to `hello` that the store was
created with. It opens either with that reply’s block registry, and
resolves with what it dropped. Under the load lock, it opens no JSON
board’s text, so that the app shows its opening board alone, and it
still opens the opening board. A store opens one board, and refuses
another once it holds one. Through
[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
open() starts core again in place with the board given, or with the
opening board of R’s reply to the hello with which core starts again, in
a new store, once the store on the page has checked the board
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#opening-a-board>).
Where that check refuses the board, core tells the user why, or hands
that notification to the notifier in `opts`, before open() rejects.

##### Parameters

| Parameter        | Type                                      |
|------------------|-------------------------------------------|
| `text?`          | `string`                                  |
| `opts?`          | { `notifier?`(`notifications`): `void`; } |
| `opts.notifier?` | (`notifications`) =\> `void`              |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Dropped`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#dropped)\[\]\>

#### check()

> **check**(`text?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Dropped`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#dropped)\[\]\>

Defined in:
[srcts/store/store.ts:159](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L159)

Opens a JSON board given as its text, or where no text is given, the
opening board, as open() would, with what is registered and the store’s
reply to `hello`, without holding it: it resolves with what opening the
board would drop, or rejects with the [StoreError](#storeerror) that
would refuse it, having changed nothing. It runs nothing that has to run
before an opening, so that core checks a board this way before it stops
the core on the page for it.

##### Parameters

| Parameter | Type     |
|-----------|----------|
| `text?`   | `string` |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Dropped`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#dropped)\[\]\>

#### read()

> **read**(`text`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<{
> `board`:
> [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board);
> `dropped`:
> [`Dropped`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#dropped)\[\];
> }\>

Defined in:
[srcts/store/store.ts:179](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L179)

The board that opening a JSON board given as its text would give, and
what opening it would drop, as the DAG’s Paste reads a copied board. It
opens the text as check() does, and holds nothing. The board it resolves
with is migrated by the versions that the text records, and lacks what
opening would drop. It rejects with the [StoreError](#storeerror) that
would refuse the board, having changed nothing. Unlike check(), it reads
a text under the load lock as well. The load lock fixes only which board
the app shows, and reading a board replaces none. So the DAG pastes in
an app with the load lock alone, whose board a user may still edit.
Through
[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
core tells the user what the board lacks, as it does as a board opens,
or hands that notification to the notifier in `opts`, before read()
resolves. So no caller words a notification of its own. The store itself
ignores the notifier, as it does for open().

##### Parameters

| Parameter        | Type                                      |
|------------------|-------------------------------------------|
| `text`           | `string`                                  |
| `opts?`          | { `notifier?`(`notifications`): `void`; } |
| `opts.notifier?` | (`notifications`) =\> `void`              |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<{
`board`:
[`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board);
`dropped`:
[`Dropped`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#dropped)\[\];
}\>

#### jsonBoard()

> **jsonBoard**():
> [`JsonBoard`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#jsonboard)

Defined in:
[srcts/store/store.ts:208](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L208)

The board as a JSON board, as a file holds it. It records the version of
each package that the board’s content comes from, as the reply to
`hello` gives it: the package of the class of each plugin whose state it
holds, which the class’s id names, the package of each block’s class,
which its registry id names, and the package of each board option whose
value it holds, which the board option’s id names. It records the
version of each shape beside what the board holds in that shape as well:
of each plugin’s state, as the app’s plugin of the class carries it in
the reply to `hello`, of each block’s state, as the class’s entry in the
block registry gives it, and of each board option’s value, as the reply
to `hello` gives it, each 1 where none is given. It leaves out the value
of each board option that keeps its value with the user, which the board
holds while the page runs but no file saves, as Board options that stay
with the user has it
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.13#board-options-that-stay-with-the-user>).

##### Returns

[`JsonBoard`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#jsonboard)

#### save()

> **save**(): `string`

Defined in:
[srcts/store/store.ts:218](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L218)

The text of the board’s file: its JSON board, written with
JSON.stringify(), indented by two spaces and ending in a newline, as R
writes the fixtures of boards. The store opens the text to the same
board. It saves nothing itself: core’s storage plugin downloads the
text, and the storage plugin of blockr.storage saves it where it
decides. It asks R for nothing, so a board saves while R is busy or
gone.

##### Returns

`string`

#### undo()

> **undo**(`origin?`, `opts?`): `void`

Defined in:
[srcts/store/store.ts:250](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L250)

Takes back a step. The store keeps one undo list and one redo list for
the steps of every origin, in the order the board took them, so that the
user’s Undo takes back the assistant’s edits as it takes back the user’s
own
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.2#undo>).
The undo list keeps the board’s last 1,000 undo steps: once it holds
that many, the store drops the oldest step whenever the board takes a
new one. With no origin, undo() takes back the undo list’s last step,
whoever took it. Given an origin, it takes back that origin’s last step
instead, past the steps of others after it, as the assistant’s tool
`undo_edit` does. Either way, the step goes onto the end of the redo
list. An undo is a change of the origin that asks for it, “user” where
none is given, so that the assistant hears the user’s undo of its edit
as the user’s. It is a new edit on the board as it is: it applies over
what another origin has changed since, the last writer winning, and does
nothing where what the step changed is gone. It is a step of its own,
which ends as a step of apply() does: the store calls the afterStep of
each plugin’s class, and applies what they return as one more delta of
the undo. The redo list keeps the inverse of that delta with the rest.
It throws a [StoreError](#storeerror), having changed nothing, where the
board it would make fails a check, such as a fixed input that takes two
links. Through
[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
core tells the user why, or hands that notification to the notifier in
`opts`, as for apply(). It changes no board option’s value, since a
board option never changes what the board computes.

##### Parameters

| Parameter        | Type                                      |
|------------------|-------------------------------------------|
| `origin?`        | [`Origin`](#origin)                       |
| `opts?`          | { `notifier?`(`notifications`): `void`; } |
| `opts.notifier?` | (`notifications`) =\> `void`              |

##### Returns

`void`

#### redo()

> **redo**(`opts?`): `void`

Defined in:
[srcts/store/store.ts:261](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L261)

Applies again the redo list’s last step, the one that the last undo took
back, and puts it back onto the end of the undo list. A step keeps its
origin through undo and redo, so that once redo() has applied the
assistant’s step again, undo(“assistant”) still takes it back. It gets
its number back as well, which lastUndoStep() gives, if the undo list is
as it was when undo() took the step back. A redo is a change of the
origin that asks for it, a new edit on the board as it is and a step of
its own, and it throws as undo() does.

##### Parameters

| Parameter        | Type                                      |
|------------------|-------------------------------------------|
| `opts?`          | { `notifier?`(`notifications`): `void`; } |
| `opts.notifier?` | (`notifications`) =\> `void`              |

##### Returns

`void`

#### canUndo()

> **canUndo**(`origin?`): `boolean`

Defined in:
[srcts/store/store.ts:263](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L263)

Whether the undo list holds a step, of the origin given if any.

##### Parameters

| Parameter | Type                |
|-----------|---------------------|
| `origin?` | [`Origin`](#origin) |

##### Returns

`boolean`

#### canRedo()

> **canRedo**(): `boolean`

Defined in:
[srcts/store/store.ts:265](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L265)

Whether the redo list holds a step.

##### Returns

`boolean`

#### lastUndoStep()

> **lastUndoStep**(): `number`

Defined in:
[srcts/store/store.ts:306](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L306)

The number of the undo list’s last step, the one that undo() takes back
first. Equal numbers mean that the undo list holds the same steps, in
the same order, apart from the oldest steps that the store dropped
(below). So a plugin that keeps drafts of unsaved work can record the
number when the board opens and when a save lands, and find unsaved work
if the number differs later.

A step’s number is the one that the store’s count gave it when the board
took the step, and the edit id that the step gave each block and plugin
that it added or changed. When undo() takes back the last step, the
number goes back to what it was before that step, and when redo()
applies the step again, the step gets its number back, although the undo
and the redo each take a number of their own. A step that does not take
an undo step, such as one that switches views, leaves the number as it
is. Given an origin, undo() can take a step out of the middle of the
list. A step’s number stands for the list up to that step. Each step
above the one taken out then has other steps below it, so the store
gives each of them a new number from its count. A redo puts a step back
onto the end of the list. The step gets its own number back if the list
is as it was when undo() took the step back, and the number of the redo
otherwise. While every undo that takes a step out of the middle names
the same origin, the same steps always have the same number. After undos
of two different origins have taken steps out of the middle, the list
can hold the same steps that it held at an earlier time, but under
another number. A plugin that compares the numbers then finds unsaved
work that is not there, which errs toward keeping work.

It returns 0 while the list is empty, unless the store has dropped steps
from it: the list keeps the last 1,000 steps, and once it holds that
many, the store drops the oldest step whenever the board takes a new
one. Dropping a step leaves the number of the last step as it is. If
undo() then empties the list, it returns the number of the newest step
that the store dropped, since the board still holds what that step
changed.

##### Returns

`number`

#### blockRegistry()

> **blockRegistry**():
> `ReadonlyMap`\<[`RegistryId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#registryid),
> [`RegistryEntry`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#registryentry)\>

Defined in:
[srcts/store/store.ts:316](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L316)

The block registry’s entries that the store opened the board with, from
the reply to `hello`.

##### Returns

`ReadonlyMap`\<[`RegistryId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#registryid),
[`RegistryEntry`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#registryentry)\>

#### packages()

> **packages**():
> [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`,
> `string`\>\>

Defined in:
[srcts/store/store.ts:321](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L321)

The versions of the packages that R loaded, by name, from the reply to
`hello`.

##### Returns

[`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`,
`string`\>\>

#### editId()

> **editId**(`of`): `number` \| `undefined`

Defined in:
[srcts/store/store.ts:328](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L328)

The edit id of a block or of a plugin, by the id of its class, which
only their own edits change and which a delta names to be refused where
another edit came first.

##### Parameters

| Parameter | Type |
|----|----|
| `of` | { `block`: `string`; } \| { `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); } |

##### Returns

`number` \| `undefined`

------------------------------------------------------------------------

## Change

> **Change** = { `delta`: [`Delta`](#delta); `origin`:
> [`Origin`](#origin); } \| { `opened`:
> [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board);
> `dropped`: readonly
> [`Dropped`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#dropped)\[\];
> }

Defined in:
[srcts/store/store.ts:39](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L39)

What subscribe() announces: a delta that the store committed, with its
origin, or a board that the store opened, with what it dropped.

### Union Members

#### Type Literal

{ `delta`: [`Delta`](#delta); `origin`: [`Origin`](#origin); }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `delta` | [`Delta`](#delta) | The delta, as expanded. | [srcts/store/store.ts:42](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L42) |
| `origin` | [`Origin`](#origin) | Who made the step that the delta is of. | [srcts/store/store.ts:44](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L44) |

------------------------------------------------------------------------

#### Type Literal

{ `opened`:
[`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board);
`dropped`: readonly
[`Dropped`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#dropped)\[\];
}

| Name | Type | Description | Defined in |
|----|----|----|----|
| `opened` | [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board) | The board that the store opened. | [srcts/store/store.ts:48](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L48) |
| `dropped` | readonly [`Dropped`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#dropped)\[\] | What the store dropped as it opened the board. | [srcts/store/store.ts:50](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/store.ts#L50) |

------------------------------------------------------------------------

## Origin

> **Origin** = `string` \|
> [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid)

Defined in:
[srcts/store/delta.ts:32](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L32)

Who made a change: “user” unless its maker names another. A plugin names
its own steps by the id of its class, as the dock names the delta that
it applies as it starts, so that what reads a step finds the plugin
among the app’s plugins. Any other maker names itself by a string, as a
peer would once a package syncs boards between people. The store
compares origins with ===, as it compares the ids of plugins’ classes.
The store keeps the steps of every origin in one undo history, so that
the user’s Undo takes back the assistant’s edits too. An undo given an
origin takes back that origin’s last step, as
[`Store.undo()`](#storeundo) has it.

------------------------------------------------------------------------

## Delta

Defined in:
[srcts/store/delta.ts:63](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L63)

A change to the board, the one shape in which every change to the board
travels, whoever makes it: core’s objects, the board options and the
board’s name in the `add`, `mod` and `rm` shape of today’s board updates
in R, and the state of the board’s plugins by patches at nested paths.
Within each collection, `rm` applies before `add`, since a delta may
reuse an id it drops, and `mod` applies last. The links that `before`
moves move between the two, after `rm` and before `add`, so that the
inverse of a delta, which applies in the same order, puts every link
back in its place. The patches apply in their order, after core’s parts.
The guide to the store, deltas and steps explains the parts of a delta,
and how the store expands, commits and checks it
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#deltas>).

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `blocks?` | `readonly` | `object` | What it changes of the board’s blocks. | [srcts/store/delta.ts:65](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L65) |
| `blocks.add?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block)\>\> | The blocks that it adds, by their ids. | [srcts/store/delta.ts:67](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L67) |
| `blocks.mod?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`BlockMod`](#blockmod)\>\> | What it changes of blocks that the board holds, by their ids. | [srcts/store/delta.ts:69](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L69) |
| `blocks.rm?` | `readonly` | readonly `string`\[\] | The blocks that it removes, by their ids. | [srcts/store/delta.ts:71](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L71) |
|  `links?` | `readonly` | `object` | What it changes of the board’s links. | [srcts/store/delta.ts:74](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L74) |
| `links.add?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Link`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#link)\>\> | The links that it adds, by their ids. | [srcts/store/delta.ts:76](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L76) |
| `links.mod?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Partial`](https://www.typescriptlang.org/docs/handbook/utility-types.html#partialtype)\<[`Link`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#link)\>\>\> | The properties that it sets of links that the board holds, by their ids. | [srcts/store/delta.ts:80](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L80) |
| `links.rm?` | `readonly` | readonly `string`\[\] | The links that it removes, by their ids. | [srcts/store/delta.ts:82](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L82) |
| `links.before?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, `string` \| `null`\>\> | Where a link goes among the links, as a variadic target takes its inputs in link order: before the link named, or last for null. An added link goes there as the delta adds it. A link that the board holds moves there, keeping its id and its ends, in the order that `before` names the links. A link that the delta removes leaves its place to the one named to go before it. | [srcts/store/delta.ts:92](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L92) |
|  `stacks?` | `readonly` | `object` | What it changes of the board’s stacks. | [srcts/store/delta.ts:95](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L95) |
| `stacks.add?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Stack`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#stack)\>\> | The stacks that it adds, by their ids. | [srcts/store/delta.ts:97](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L97) |
| `stacks.mod?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Partial`](https://www.typescriptlang.org/docs/handbook/utility-types.html#partialtype)\<[`Stack`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#stack)\>\>\> | The properties that it sets of stacks that the board holds, by their ids. | [srcts/store/delta.ts:101](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L101) |
| `stacks.rm?` | `readonly` | readonly `string`\[\] | The stacks that it removes, by their ids. | [srcts/store/delta.ts:103](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L103) |
|  `options?` | `readonly` | [`Values`](#values) | The values of board options that it sets and removes, by the board options’ ids. | [srcts/store/delta.ts:109](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L109) |
|  `name?` | `readonly` | `string` | The board’s new name. | [srcts/store/delta.ts:111](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L111) |
|  `patches?` | `readonly` | readonly [`Patch`](#patch)\[\] | What it changes of the state of the board’s plugins, in the order that they apply. | [srcts/store/delta.ts:116](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L116) |
|  `undo?` | `readonly` | `false` | False where undo never takes back what the delta changes. The command registry sets it on each delta of a command with `undo: false`. The store keeps no inverse of such a delta, as it keeps no board option values. | [srcts/store/delta.ts:122](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L122) |

------------------------------------------------------------------------

## BlockMod

Defined in:
[srcts/store/delta.ts:154](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L154)

What a delta changes of a block that the board holds.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `edit?` | `readonly` | `number` | The block’s edit id that the change was built on, which a command leaves out and the command registry fills in. | [srcts/store/delta.ts:159](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L159) |
|  `state?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | The state args that it sets, by name, while the block keeps its others. | [srcts/store/delta.ts:161](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L161) |
|  `unset?` | `readonly` | readonly `string`\[\] | State args to remove, since an arg without a default starts unset and a null would reach `expr` as NULL. | [srcts/store/delta.ts:166](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L166) |
|  `name?` | `readonly` | `string` | The block’s new name. | [srcts/store/delta.ts:168](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L168) |
|  `locked?` | `readonly` | `boolean` \| `null` | The block’s lock: true, false or null, which follows the board lock. | [srcts/store/delta.ts:170](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L170) |

------------------------------------------------------------------------

## Values

Defined in:
[srcts/store/delta.ts:138](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L138)

The board option values that a delta sets, each by the board option’s id
and its value, as
`[{ id: core.id("blockr.core", "n_rows"), value: 50 }]`, and the board
options whose values it removes, each by its id. A caller in plain JS
may give an id as a record of the package and the id. Undo and redo
leave them as they are.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `set?` | `readonly` | readonly [`OptionValue`](#optionvalue)\[\] | The values that it sets, each with the board option’s id. | [srcts/store/delta.ts:140](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L140) |
|  `unset?` | `readonly` | readonly [`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid)\[\] | The ids of the board options whose values it removes. | [srcts/store/delta.ts:142](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L142) |

------------------------------------------------------------------------

## OptionValue

Defined in:
[srcts/store/delta.ts:146](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L146)

A board option’s value that a delta sets.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `id` | `readonly` | [`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid) | The board option’s id. | [srcts/store/delta.ts:148](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L148) |
|  `value` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | The value. | [srcts/store/delta.ts:150](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L150) |

------------------------------------------------------------------------

## Patch

Defined in:
[srcts/store/delta.ts:183](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L183)

A change to the state of the board’s plugins, in the shape of a JSON
Patch operation (RFC 6902): its path is a JSON Pointer from the board’s
root, under “/plugins”, whose second and third segments name the plugin
by the package and the id of its class. A patch at or below the plugin’s
own path changes the plugin’s state, as
“/plugins/blockr.dag/dag_plugin/positions/a” moves a block in the DAG,
and none adds or removes what the board holds for a plugin, since the
app sets the plugins that run.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `op` | `readonly` | `"add"` \| `"remove"` \| `"replace"` | Whether it adds, removes or replaces the value at the path. | [srcts/store/delta.ts:185](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L185) |
|  `path` | `readonly` | `string` | The JSON Pointer of the value that it changes, from the board’s root. | [srcts/store/delta.ts:187](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L187) |
|  `value?` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | What an `add` or a `replace` puts at the path. | [srcts/store/delta.ts:189](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L189) |
|  `edit?` | `readonly` | `number` | The plugin’s edit id that the patch was built on, which a command leaves out and the command registry fills in. | [srcts/store/delta.ts:194](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/delta.ts#L194) |

------------------------------------------------------------------------

## StoreError

Defined in:
[srcts/store/error.ts:13](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/error.ts#L13)

What the store throws where it refuses a delta, an undo or redo, or a
board to open, with each failure in a sentence.

### Extends

- [`Error`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Error)

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `failures` | `readonly` | readonly `string`\[\] | Each failure, in a sentence. | [srcts/store/error.ts:15](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/store/error.ts#L15) |
