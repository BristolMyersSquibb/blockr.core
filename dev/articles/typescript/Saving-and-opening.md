# Saving and opening

A board as the client saves and opens it: the JSON board, what opening
it migrates and drops, and the storage plugin that keeps it.

Import them from `@blockr/core`.

## JSON boards

### JsonBoard

Defined in:
[srcts/types/board.ts:206](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L206)

A JSON board, the one format of a board outside the store: the board,
the version of the format, and the version of every package that the
board’s block classes, plugin classes and board options come from, which
names what to install. The client saves a board as one, and R writes the
opening board that an app script built as one, with every id. The board
records the version of each shape that a definition outside core gives
it, beside what it holds in that shape, and migrations key on those
versions, while the format versions core’s own.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `format` | `readonly` | `number` | The version of the format. | [srcts/types/board.ts:208](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L208) |
|  `packages` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, `string`\>\> | The version of each package that the board’s block classes, plugin classes and board options come from, by the package’s name. | [srcts/types/board.ts:213](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L213) |
|  `board` | `readonly` | [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board), `"blocks"` \| `"options"` \| `"plugins"`\> & `object` | The board, with each block, board option and plugin as a JSON board holds it. | [srcts/types/board.ts:218](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L218) |

------------------------------------------------------------------------

### JsonBlock

Defined in:
[srcts/types/board.ts:240](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L240)

A block as a JSON board holds it, with the version of its class’s state,
which the class’s entry in the block registry gives.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block),
  `"registry_id"`\>

#### Properties

| Property | Modifier | Type | Description | Inherited from | Defined in |
|----|----|----|----|----|----|
|  `state` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | Its block state: its values for the formals of its class’s `expr`, as `{ n: 6 }`. | [`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block).[`state`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#property-blockstate) | [srcts/types/board.ts:153](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L153) |
|  `name` | `readonly` | `string` | Its name, as the user sees it, as “Head”. | [`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block).[`name`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#property-blockname) | [srcts/types/board.ts:155](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L155) |
|  `locked` | `readonly` | `boolean` \| `null` | Its lock, which fixes its state where the board lock is on: true locks the block, false leaves it open, and null follows the board lock, so that the board lock locks the block. The store’s locked() says which blocks a lock fixes, so that no frontend reads null as open. | [`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block).[`locked`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#property-blocklocked) | [srcts/types/board.ts:162](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L162) |
|  `registry_id` | `readonly` | `object` | Its class’s registry id, as a plain record, as `{ package: "blockr.core", id: "head_block" }`. | \- | [srcts/types/board.ts:245](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L245) |
| `registry_id.package` | `readonly` | `string` \| `null` | The package of its class, or null for a class that an app script defines. | \- | [srcts/types/board.ts:249](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L249) |
| `registry_id.id` | `readonly` | `string` | The id of its class within the package. | \- | [srcts/types/board.ts:251](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L251) |
|  `version` | `readonly` | `number` | The version of its class’s state. | \- | [srcts/types/board.ts:254](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L254) |

------------------------------------------------------------------------

### JsonOption

Defined in:
[srcts/types/board.ts:262](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L262)

A board option’s value as a JSON board holds it, under the package and
the id of the board option, with the version of the value’s shape, which
the board option’s entry in its package’s listing gives in R.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `value` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | The board option’s value. | [srcts/types/board.ts:264](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L264) |
|  `version` | `readonly` | `number` | The version of the value’s shape. | [srcts/types/board.ts:266](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L266) |

------------------------------------------------------------------------

### JsonPlugin

Defined in:
[srcts/types/board.ts:274](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L274)

A plugin’s state as a JSON board holds it, under the package and the id
of the plugin’s class, with the version of the state’s shape, which R’s
[`plugin_version()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
gives for the class.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `state` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | The plugin’s state. | [srcts/types/board.ts:276](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L276) |
|  `version` | `readonly` | `number` | The version of the state’s shape. | [srcts/types/board.ts:278](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L278) |

## Opening

### Migration

> **Migration** = (`state`, `version`) =\>
> [`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block)\[`"state"`\]

Defined in:
[srcts/store/registrations.ts:415](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L415)

A block class’s migration, which converts a block’s state, as a JSON
board holds it, from the version of the class’s state that the block
records to the one that the class’s entry in the block registry gives,
which R’s
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
takes. The class’s UI module exports it as `migrate`, and the store
calls it as it opens a board, for each block of the class whose version
is below the class’s, with that version. A migration converts what older
versions of its class wrote into today’s shape, so that a board saved
and opened again comes back as it was. What a board reads where nothing
set a value comes from what packages register instead, a plugin class’s
default state and a board option’s `default`.

#### Parameters

| Parameter | Type |
|----|----|
| `state` | [`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block)\[`"state"`\] |
| `version` | `number` |

#### Returns

[`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block)\[`"state"`\]

------------------------------------------------------------------------

### Dropped

Defined in:
[srcts/store/open.ts:75](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/open.ts#L75)

What the store names of what it dropped as it opened a board, so that
the user learns what to install.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `about` | `readonly` | { `package`: `string`; `version`: `string`; } \| { `block`: `string`; `name`: `string`; `registry_id`: [`RegistryId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#registryid); } \| { `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); } \| { `option`: [`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid); `scope?`: `"user"`; } | What the store dropped, as a notification’s `about` names a board object, such as `{ block: "a" }`, with what only its kind of record has. | [srcts/store/open.ts:80](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/open.ts#L80) |
|  `package` | `readonly` | `string` \| `null` | The package that what the store dropped comes from: the package itself, or the package of a block’s class, of a plugin’s class or of a board option, which their ids hold. It is null where nothing names one, as for a block class that an app script defines, whose id holds no package. | [srcts/store/open.ts:127](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/open.ts#L127) |

## Storage plugins

### Storage

Defined in:
[srcts/store/registrations.ts:189](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L189)

What a storage plugin gives every frontend, as Storage has it
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#storage>):
its storage controls, which each frontend draws with its own components,
so that they look like the rest of that frontend, whichever package
gives the plugin. The controls save and open boards themselves. A
control hands the text that core.store.save() writes to where the plugin
keeps boards, and opens the text of a board with core.store.open(). A
control such as New opens the board that R sent with core.store.open()
given no text, which needs no text of that board. The controls leave out
what a lock fixes, such as opening another board under the load lock,
since controls() reads core.lock. The guide Storage shows which plugin
is the app’s storage plugin, how core’s basic frontend draws and runs
the controls, and what core does as a control saves or opens a board
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.html>).

#### Methods

##### controls()

> **controls**(`args`): readonly [`StorageControl`](#storagecontrol)\[\]

Defined in:
[srcts/store/registrations.ts:198](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L198)

The storage controls, in the order in which a frontend draws them. A
frontend calls it with its
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
and the id of the storage plugin’s class as it draws, and again whenever
subscribe() calls back. The plugin raises the failures of its controls
under that id, through core.notifications.notify(), since it alone knows
its backend and when a failure is over.

###### Parameters

| Parameter | Type |
|----|----|
| `args` | { `core`: [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi); `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); } |
| `args.core` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) |
| `args.plugin` | [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid) |

###### Returns

readonly [`StorageControl`](#storagecontrol)\[\]

##### subscribe()?

> `optional` **subscribe**(`listener`): () =\> `void`

Defined in:
[srcts/store/registrations.ts:203](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L203)

Calls the listener whenever controls() would give something else, such
as another save status, until the cleanup that it returns runs.

###### Parameters

| Parameter  | Type          |
|------------|---------------|
| `listener` | () =\> `void` |

###### Returns

() =\> `void`

##### load()?

> `optional` **load**(`args`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<{
> `text`: `string`; `loaded?`(`opened`): `void`; } \| `undefined`\>

Defined in:
[srcts/store/registrations.ts:228](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L228)

The board to open in place of the one that R sent, such as the board
that the page’s URL names for the storage plugin of blockr.storage, or
undefined for R’s. Core calls it once, as the page starts, with
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
the id of the plugin’s class and a signal that aborts as the page stops,
and not under the load lock, which fixes the app to the board that R
sent. No board is open yet, but
[`CoreApi.request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapirequest)
sends the plugin’s requests to R, as the storage plugin of
blockr.storage asks R which backend to use. It refuses a request that
reads blocks until the board opens. It resolves with an object that
holds the board’s text in `text`, and a function `loaded` if the plugin
needs to know whether that board opened. Core calls `loaded` once the
store has opened a board, before the frontend draws the board and before
core calls the start of each plugin. It passes true if the board that
opened is the one that load() gave, and false if core opened the board
that R sent instead. So the storage plugin of blockr.storage holds the
record that the page’s URL names as open only if core passes it true.
The board may still lack board options that the frontend and the plugins
require, since core adds those later, before the frontend draws the
board. The guide Starting the page shows the steps that core takes
before and after these calls, and what core does if load() fails or
`loaded` throws
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html>).

###### Parameters

| Parameter | Type |
|----|----|
| `args` | { `core`: [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi); `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); `signal`: [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal); } |
| `args.core` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) |
| `args.plugin` | [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid) |
| `args.signal` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<{
`text`: `string`; `loaded?`(`opened`): `void`; } \| `undefined`\>

------------------------------------------------------------------------

### StorageControl

> **StorageControl** = { `kind`: `"button"`; `id`: `string`; `label`:
> `string`; `tooltip?`: `string`; `shortcut?`: `string`; `disabled?`:
> `boolean`; `run`():
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>;
> } \| { `kind`: `"menu"`; `id`: `string`; `label`: `string`; `items`:
> readonly [`StorageControl`](#storagecontrol)\[\]; } \| { `kind`:
> `"status"`; `id`: `string`; `text`: `string`; `tooltip?`: `string`; }

Defined in:
[srcts/store/registrations.ts:257](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L257)

A storage control: a button, a menu or a status, which a frontend draws
each in its own look. Its id names it within its list, the controls() or
the items of a menu, and a frontend may place a control of the top list
by its id apart from the rest. The guide Storage shows how core’s basic
frontend draws each kind, and binds the shortcut of each button
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.html>).

#### Union Members

##### Type Literal

{ `kind`: `"button"`; `id`: `string`; `label`: `string`; `tooltip?`:
`string`; `shortcut?`: `string`; `disabled?`: `boolean`; `run`():
[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>;
}

| Name | Type | Description | Defined in |
|----|----|----|----|
| `kind` | `"button"` | That the control is a button. | [srcts/store/registrations.ts:260](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L260) |
| `id` | `string` | Its id within its list. | [srcts/store/registrations.ts:262](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L262) |
| `label` | `string` | What the button says. | [srcts/store/registrations.ts:264](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L264) |
| `tooltip?` | `string` | What shows as the pointer rests on the button. | [srcts/store/registrations.ts:266](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L266) |
| `shortcut?` | `string` | Written as a command’s shortcut is, such as “Mod+S”, which a frontend binds, for a button inside a menu too. | [srcts/store/registrations.ts:271](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L271) |
| `disabled?` | `boolean` | Whether the button runs nothing for now, false unless given. | [srcts/store/registrations.ts:273](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L273) |
| `run` | () =\> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\> | What the button does. The plugin tells the user why it failed, through a notification of its own. A frontend logs a run() that rejects, as a fault of the plugin. | [srcts/store/registrations.ts:279](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L279) |

------------------------------------------------------------------------

##### Type Literal

{ `kind`: `"menu"`; `id`: `string`; `label`: `string`; `items`: readonly
[`StorageControl`](#storagecontrol)\[\]; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `kind` | `"menu"` | That the control is a menu. | [srcts/store/registrations.ts:283](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L283) |
| `id` | `string` | Its id within its list. | [srcts/store/registrations.ts:285](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L285) |
| `label` | `string` | What the menu’s button says. | [srcts/store/registrations.ts:287](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L287) |
| `items` | readonly [`StorageControl`](#storagecontrol)\[\] | What opens from it: buttons, statuses and further menus. | [srcts/store/registrations.ts:289](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L289) |

------------------------------------------------------------------------

##### Type Literal

{ `kind`: `"status"`; `id`: `string`; `text`: `string`; `tooltip?`:
`string`; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `kind` | `"status"` | That the control is a status. | [srcts/store/registrations.ts:293](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L293) |
| `id` | `string` | Its id within its list. | [srcts/store/registrations.ts:295](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L295) |
| `text` | `string` | Text that runs nothing, such as “Saved”. | [srcts/store/registrations.ts:297](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L297) |
| `tooltip?` | `string` | What shows as the pointer rests on the status. | [srcts/store/registrations.ts:299](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/store/registrations.ts#L299) |
