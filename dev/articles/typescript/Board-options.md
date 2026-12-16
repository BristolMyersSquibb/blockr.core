# Board options

Board options, which packages register in the client, and what the UI
module of a board option exports and gets.

Import them from `@blockr/core`.

## Option

Defined in:
[srcts/store/registrations.ts:332](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/store/registrations.ts#L332)

A board option, whose value the board holds under its package and its
id, while the package that ships it defines the rest. Where something
needs the board option and the board lacks its value, core adds it to
the board with its [`default`](#property-optiondefault): a value, or
what the function that is its default resolves with. A board option
whose [`scope`](#property-optionscope) is “user” keeps its value with
the user instead: no file saves it, and the browser keeps the user’s
pick. The guide to the UI modules of block classes and board options
shows how core’s board options n_rows and dark_mode define these members
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html>).

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `id` | `readonly` | [`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid) | Its id, as `{ package: "blockr.core", id: "n_rows" }`, under whose package and id the board holds its value. | [srcts/store/registrations.ts:337](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/store/registrations.ts#L337) |
|  `label` | `readonly` | `string` | What its UI’s label says, as “Preview rows”. | [srcts/store/registrations.ts:339](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/store/registrations.ts#L339) |
|  `category` | `readonly` | `string` | The category under which a frontend lists it, as “Table options”. | [srcts/store/registrations.ts:341](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/store/registrations.ts#L341) |
|  `schema` | `readonly` | [`JsonSchema`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#jsonschema) | The JSON Schema of its value, which core checks a value against. | [srcts/store/registrations.ts:343](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/store/registrations.ts#L343) |
|  `default` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) \| ((`core`) =\> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>) | A value, or a function that core calls with [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) where something needs the board option and the board lacks its value, such as one that reads a blockr option. | [srcts/store/registrations.ts:349](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/store/registrations.ts#L349) |
|  `ui` | `readonly` | [`OptionModule`](#optionmodule) | Its UI module, which core mounts with an [OptionHost](#optionhost). | [srcts/store/registrations.ts:351](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/store/registrations.ts#L351) |
|  `scope?` | `readonly` | `"board"` \| `"user"` | Where its value lasts: with the board, which saves it, as “board” or where it is left out, or with the user, as “user”, as Board options that stay with the user has it (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.13#board-options-that-stay-with-the-user>). The board holds the value of such a board option while the page runs, as it holds any other, and every reader reads it there, but no file saves it. Core keeps the user’s pick in the browser’s local storage instead, as anything but core’s own default sets the value, with the version of the value’s shape, and puts it on each board that opens in that browser, in place of the default. | [srcts/store/registrations.ts:364](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/store/registrations.ts#L364) |

### Methods

#### onChange()?

> `optional` **onChange**(`value`, `core`, `notify`): `void`

Defined in:
[srcts/store/registrations.ts:375](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/store/registrations.ts#L375)

What a new value does on the page, such as switching the theme. Core
calls it as each board opens, with the board’s value, and again as a
delta sets the value. Where the board lacks the value, core adds the
board option with its default first, or with the user’s pick, for a
board option that keeps its value with the user. Its `notify` raises a
notification of the board option’s, which concerns the board option
unless it names another board object, and holds until the function that
it returns runs or the next call returns.

##### Parameters

| Parameter | Type |
|----|----|
| `value` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |
| `core` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) |
| `notify` | (`notification`) =\> () =\> `void` |

##### Returns

`void`

#### migrate()?

> `optional` **migrate**(`value`, `version`):
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

Defined in:
[srcts/store/registrations.ts:385](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/store/registrations.ts#L385)

Converts the value, as a JSON board holds it, from the version of its
shape that the board records to the one that the board option’s entry in
its package’s listing gives in R, and returns it as the board then holds
it. The store calls it as it opens a board whose recorded version of the
value is below R’s, with that version, and core calls it so for a user’s
pick of a board option that keeps its value with the user.

##### Parameters

| Parameter | Type |
|----|----|
| `value` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |
| `version` | `number` |

##### Returns

[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

------------------------------------------------------------------------

## Options

Defined in:
[srcts/store/registrations.ts:389](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/store/registrations.ts#L389)

The board options packages define, by id, in the order registered.

### Methods

#### register()

> **register**(`option`): () =\> `void`

Defined in:
[srcts/store/registrations.ts:396](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/store/registrations.ts#L396)

Registers a board option, until the function that it returns runs. It
throws for a board option whose id is registered already, for one whose
default does not fit its schema, and for one whose members are of the
wrong kind, as a module written without types may give them.

##### Parameters

| Parameter | Type                |
|-----------|---------------------|
| `option`  | [`Option`](#option) |

##### Returns

() =\> `void`

#### registered()

> **registered**():
> `ReadonlyMap`\<[`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid),
> [`Option`](#option)\>

Defined in:
[srcts/store/registrations.ts:398](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/store/registrations.ts#L398)

The board options registered now, by their ids, in the order registered.

##### Returns

`ReadonlyMap`\<[`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid),
[`Option`](#option)\>

------------------------------------------------------------------------

## OptionModule

Defined in:
[srcts/types/hosts.ts:61](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L61)

What the UI module of a board option exports as its default, as
[`BlockModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockmodule)
has it for the UI module of a block class. A board option’s UI reads its
own board option’s value alone, so it names no board options. The guide
Mounting modules follows how core mounts it
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html>).

### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `V` *extends* [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

### Methods

#### render()

> **render**(`args`):
> [`Rendered`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#rendered)

Defined in:
[srcts/types/hosts.ts:66](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L66)

Draws the board option’s UI in `el`, and returns its cleanup, at once or
once it resolves.

##### Parameters

| Parameter | Type |
|----|----|
| `args` | { `el`: [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement); `host`: [`OptionHost`](#optionhost)\<`V`\>; `signal`: [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal); } |
| `args.el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `args.host` | [`OptionHost`](#optionhost)\<`V`\> |
| `args.signal` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) |

##### Returns

[`Rendered`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#rendered)

------------------------------------------------------------------------

## OptionHost

Defined in:
[srcts/types/hosts.ts:239](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L239)

What core gives the UI module of a board option: what concerns the board
option that it draws, and the
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
of its board as [`core`](#property-optionhostcore), as
[`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost)
has it for a block. The guide Core API and the hosts follows what each
host gives, and how long it stays bound to its board
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html>).

### Extended by

- [`StubOptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#stuboptionhost-2)

### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `V` *extends* [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `option` | `readonly` | [`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid) | The board option’s id. | [srcts/types/hosts.ts:241](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L241) |
|  `log` | `readonly` | [`Log`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#log) | A log whose lines name the package that defines the board option. | [srcts/types/hosts.ts:275](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L275) |
|  `core` | `readonly` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) | The [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) of the board that the host was made on, as frontends and plugins get it, for what the module reads or does beyond its own board option. | [srcts/types/hosts.ts:281](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L281) |

### Methods

#### value()

> **value**(): `V`

Defined in:
[srcts/types/hosts.ts:247](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L247)

The board option’s value in the board, which core adds to the board with
the board option’s default before it calls render(), where the board
lacks it. The host announces each change of it through “value”.

##### Returns

`V`

#### on()

> **on**(`event`, `fn`): () =\> `void`

Defined in:
[srcts/types/hosts.ts:252](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L252)

Calls `fn` whenever the board option’s value changes, as “value”
announces, until the function that it returns runs.

##### Parameters

| Parameter | Type          |
|-----------|---------------|
| `event`   | `"value"`     |
| `fn`      | () =\> `void` |

##### Returns

() =\> `void`

#### submit()

> **submit**(`value`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/types/hosts.ts:261](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L261)

Runs core’s command that sets a board option. It rejects with what
refused it, which core also raises, about the board option, unless the
notifier in `opts` takes it, as for a block’s submit(). The guide
Editing the board follows a submit through the command registry and the
store
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/editing-the-board.html>).

##### Parameters

| Parameter        | Type                                      |
|------------------|-------------------------------------------|
| `value`          | `V`                                       |
| `opts?`          | { `notifier?`(`notifications`): `void`; } |
| `opts.notifier?` | (`notifications`) =\> `void`              |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

#### request()

> **request**\<`T`\>(`name`, `args?`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
> \| `T`\>

Defined in:
[srcts/types/hosts.ts:263](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L263)

A request of the board option, never kept.

##### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `T` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

##### Parameters

| Parameter | Type |
|----|----|
| `name` | `string` |
| `args?` | [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\> |
| `opts?` | [`HostRequestOpts`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Requests.html#hostrequestopts) |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
\| `T`\>

#### notify()

> **notify**(`notification`): () =\> `void`

Defined in:
[srcts/types/hosts.ts:273](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L273)

Raises a notification of the module’s, which concerns the board option
unless it names another board object, and holds until the function that
it returns runs or the mount ends.

##### Parameters

| Parameter | Type |
|----|----|
| `notification` | [`Raised`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#raised) |

##### Returns

() =\> `void`
