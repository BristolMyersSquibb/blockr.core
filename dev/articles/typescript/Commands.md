# Commands

The command registry, through which every edit of the board runs,
whoever makes it.

Import them from `@blockr/core`.

## Commands

Defined in:
[srcts/commands/commands.ts:171](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L171)

The command registry, through which every edit runs, whoever makes it.
It applies the deltas of a command through the store as one step of the
origin that it is given, so that every edit passes the store’s checks. A
batch runs as one step too, as the assistant’s edit tool runs one. The
command registry plans each command of a batch on the board that the
deltas of the commands before it leave, which a dry run of the store
gives. Then it applies the deltas of every command, or none where one
command refuses. It sets `undo: false` on each delta of a command that
has `undo: false`, whether the command runs alone or in a batch. Beside
the board and its args, it hands every command its context: what the app
fixes for the page. Core creates a command registry for each store, and
hands it to plugins, a frontend among them, through
[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi).
It ends with the store, as another board opens. The guide to the command
registry follows how the registry runs a command alone or in a batch,
and what stops it
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html>).

### Methods

#### register()

> **register**\<`A`, `P`\>(`pkg`, `command`): () =\> `void`

Defined in:
[srcts/commands/commands.ts:177](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L177)

Adds a command of the package, which fails where the package has given a
command of its id already. Core registers its own under blockr.core, and
those that a plugin class lists under the class’s package.

##### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `A` *extends* [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | \- |
|  `P` | `A` |

##### Parameters

| Parameter | Type                              |
|-----------|-----------------------------------|
| `pkg`     | `string`                          |
| `command` | [`Command`](#command)\<`A`, `P`\> |

##### Returns

() =\> `void`

#### registered()

> **registered**():
> `ReadonlyMap`\<[`CommandId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#commandid),
> [`Command`](#command)\<[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json),
> `unknown`\>\>

Defined in:
[srcts/commands/commands.ts:182](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L182)

The registered commands by id, for menus, a command palette and the
assistant’s tools, in the order registered.

##### Returns

`ReadonlyMap`\<[`CommandId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#commandid),
[`Command`](#command)\<[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json),
`unknown`\>\>

#### preflight()

> **preflight**(`id`, `args?`): `boolean`

Defined in:
[srcts/commands/commands.ts:187](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L187)

Whether the command passes its preflight on the current board with these
args, which fit the schema of its args.

##### Parameters

| Parameter | Type |
|----|----|
| `id` | [`CommandId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#commandid) |
| `args?` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

##### Returns

`boolean`

#### run()

##### Call Signature

> **run**(`id`, `args?`, `origin?`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

Defined in:
[srcts/commands/commands.ts:199](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L199)

Runs the command and applies its deltas as one step of the origin,
“user” unless given, or rejects with a [CommandError](#commanderror)
that says what stopped it, having changed nothing. It resolves with
whether the step took an undo step, as the store’s apply() returns it:
none where the command has `undo: false` or changes nothing besides
board options. A command that does not prepare is applied before run()
returns. Through
[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
core tells the user why the command was refused, or hands that
notification to the notifier in `opts`, before run() rejects. The
command registry itself ignores the notifier.

###### Parameters

| Parameter | Type |
|----|----|
| `id` | [`CommandId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#commandid) |
| `args?` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |
| `origin?` | [`Origin`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#origin) |
| `opts?` | { `notifier?`(`notifications`): `void`; } |
| `opts.notifier?` | (`notifications`) =\> `void` |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

##### Call Signature

> **run**(`batch`, `origin?`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

Defined in:
[srcts/commands/commands.ts:211](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L211)

Runs the commands of the batch in order, each planned on the board that
the deltas of the commands before it leave, and applies the deltas of
every command as one step of the origin, “user” unless given. Where a
command refuses, it applies none and rejects with a
[CommandError](#commanderror) that gives the command’s index. It
resolves with whether the step took an undo step, as for a command
alone: one where a command without `undo: false` changes something
besides board options. Its undo takes back only what those commands
changed. A batch whose commands do not prepare is applied before run()
returns. Its notifier is as for a command alone.

###### Parameters

| Parameter | Type |
|----|----|
| `batch` | readonly [`CommandCall`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#commandcall)\[\] |
| `origin?` | [`Origin`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#origin) |
| `opts?` | { `notifier?`(`notifications`): `void`; } |
| `opts.notifier?` | (`notifications`) =\> `void` |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

#### plan()

##### Call Signature

> **plan**(`id`, `args?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Delta`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#delta)\[\]\>

Defined in:
[srcts/commands/commands.ts:222](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L222)

The deltas the command returns on the current board, not applied, with
the edit ids of the board they were built on, so that the store refuses
them once another edit has come first, and with `undo: false` where the
command has it.

###### Parameters

| Parameter | Type |
|----|----|
| `id` | [`CommandId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#commandid) |
| `args?` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Delta`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#delta)\[\]\>

##### Call Signature

> **plan**(`batch`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Delta`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#delta)\[\]\>

Defined in:
[srcts/commands/commands.ts:229](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L229)

The deltas of the commands of the batch in order, each built on the
board that the deltas of the commands before it leave, not applied. It
rejects where run() would reject for the batch. The deltas name the edit
ids of the board that the batch was planned on.

###### Parameters

| Parameter | Type |
|----|----|
| `batch` | readonly [`CommandCall`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#commandcall)\[\] |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Delta`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#delta)\[\]\>

------------------------------------------------------------------------

## Command

Defined in:
[srcts/commands/commands.ts:106](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L106)

A command: an edit that a package registers, which reads the board and
returns deltas, and which menus, shortcuts, plugins and the assistant’s
tools run alike, through the command registry. The guide to the command
registry follows how the registry runs a command alone or in a batch
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html>).

### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `A` *extends* [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |
|  `P` | `A` |

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `id` | `readonly` | `string` | Its id within the package that registers it, unique there, such as “remove_block”. The command registry holds it under the package and the id, as core.id(“blockr.core”, “remove_block”) names it, so that two packages may give commands of one id. | [srcts/commands/commands.ts:113](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L113) |
|  `label` | `readonly` | `string` | What menus and a command palette show. | [srcts/commands/commands.ts:115](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L115) |
|  `description?` | `readonly` | `string` | What it does and when to use it, for the assistant’s model. | [srcts/commands/commands.ts:117](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L117) |
|  `args?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | The JSON Schema of its args, for forms and the assistant’s tools, against which the command registry checks the args it is given. | [srcts/commands/commands.ts:122](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L122) |
|  `shortcut?` | `readonly` | `string` | Such as “Mod+Backspace”, which a frontend binds. | [srcts/commands/commands.ts:124](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L124) |
|  `undo?` | `readonly` | `false` | False where undo never takes back its deltas, as for a command that changes only what the user looks at, such as the dock’s active view. The command registry sets `undo: false` on each of its deltas, whether it runs alone or in a batch. The store keeps no inverse of them, but still applies and announces them as any others. | [srcts/commands/commands.ts:141](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L141) |

### Methods

#### preflight()?

> `optional` **preflight**(`board`, `args`, `context`): `boolean`

Defined in:
[srcts/commands/commands.ts:133](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L133)

Its preflight: whether the command has what it needs on the board as it
is, with these args, such as the block that the args name. The command
registry runs it before the command’s prepare() and again before its
run(), and refuses a command that fails it. A menu leaves out what would
run such a command, rather than greying it out. A pass promises nothing
beyond itself, since run() and the store can still refuse.

##### Parameters

| Parameter | Type |
|----|----|
| `board` | [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board) |
| `args` | `A` |
| `context` | [`CommandContext`](#commandcontext) |

##### Returns

`boolean`

#### prepare()?

> `optional` **prepare**(`board`, `args`, `context`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`P`\>

Defined in:
[srcts/commands/commands.ts:143](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L143)

What has to wait, such as a layout that elkjs returns as a promise.

##### Parameters

| Parameter | Type |
|----|----|
| `board` | [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board) |
| `args` | `A` |
| `context` | [`CommandContext`](#commandcontext) |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`P`\>

#### run()

> **run**(`board`, `args`, `context`):
> [`Delta`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#delta)
> \| readonly
> [`Delta`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#delta)\[\]

Defined in:
[srcts/commands/commands.ts:148](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L148)

Reads the board and returns the deltas of the edit, changing nothing
itself.

##### Parameters

| Parameter | Type |
|----|----|
| `board` | [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board) |
| `args` | `P` |
| `context` | [`CommandContext`](#commandcontext) |

##### Returns

[`Delta`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#delta)
\| readonly
[`Delta`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#delta)\[\]

------------------------------------------------------------------------

## CommandContext

Defined in:
[srcts/commands/commands.ts:70](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L70)

What the command registry hands every command beside the board and its
args: what the app fixes for the page, and what the command refuses
with. A plugin class’s commands read it to refuse what its plugins lock,
and to mint ids as core’s commands do.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `lock` | `readonly` | [`Lock`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#lock) | The locks that R’s reply to `hello` gives: whether the board lock and the load lock are on. | [srcts/commands/commands.ts:75](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L75) |
|  `mintId` | `readonly` | (`taken`) =\> `string` | A new id, such as “calm_heron”, that `taken` does not hold, in the shape that the blockr option rand_id names. | [srcts/commands/commands.ts:80](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L80) |
|  `blockrOption` | `readonly` | (`name`) =\> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) \| `undefined`\> | A blockr option as R sent it, or undefined where nothing sets it, as [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi).blockrOption() reads it. It returns a promise, so a command reads a blockr option in its prepare(). | [srcts/commands/commands.ts:86](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L86) |
|  `refusal` | `readonly` | (`failures`) =\> [`CommandError`](#commanderror) | A refusal of the command, with each failure in a sentence, which the command throws to refuse from its preflight(), prepare() or run(), as where its args place a block that the board does not hold. The command registry rejects with the refusal as it is, and logs no line of it, as for its own refusals. It logs at error whatever else the command’s own code throws. | [srcts/commands/commands.ts:95](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L95) |

------------------------------------------------------------------------

## CommandError

Defined in:
[srcts/commands/commands.ts:250](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L250)

What the command registry rejects with, whatever stopped a command that
it runs or plans, alone or as one of a batch. It names the command by
its id, says in [`by`](#property-commanderrorby) what stopped it, and
gives each failure in a sentence. Its message says the same: a first
line that names the command and what stopped it, then a line for each
failure.

### Extends

- [`Error`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Error)

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `command?` | `readonly` | [`CommandId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#commandid) | The id of the command that was stopped, such as { package: “blockr.core”, id: “remove_block” }. It is left out only where the store refused a batch as a whole, after the dry run of each command’s deltas had passed, which the first line says. There, a plugin class’s afterStep failed, or returned what the store refuses, and the failures name the class. | [srcts/commands/commands.ts:259](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L259) |
|  `by` | `readonly` | `"code"` \| `"command"` \| `"preflight"` \| `"registry"` \| `"store"` | What stopped the command: - “registry”: the command registry refused to run it, as where no command has its id, its args fail their schema or the store holds no board. - “preflight”: its preflight() answered false. The assistant’s edit tool reads this to tell the model what to check. - “command”: the command refused, throwing the refusal() of its context. - “code”: the command’s own preflight(), prepare() or run() threw anything else. That is the cause, and the command registry has logged it at error. - “store”: the store refused its deltas. The [StoreError](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeerror) is the cause. | [srcts/commands/commands.ts:272](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L272) |
|  `failures` | `readonly` | readonly `string`\[\] | Each failure, in a sentence. | [srcts/commands/commands.ts:274](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L274) |
|  `index?` | `readonly` | `number` | The command’s place in the batch that run() or plan() was given, counted from 0, where it was stopped as one of a batch. | [srcts/commands/commands.ts:279](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/commands/commands.ts#L279) |
