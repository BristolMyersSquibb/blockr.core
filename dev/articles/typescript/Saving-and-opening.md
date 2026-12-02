# Saving and opening

A board as the client saves and opens it: the JSON board, what opening
it migrates and drops, and the storage plugin that keeps it.

## JSON boards

### JsonBoard

Defined in:
[srcts/types/board.ts:195](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L195)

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
|  `format` | `readonly` | `number` | The version of the format. | [srcts/types/board.ts:197](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L197) |
|  `packages` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, `string`\>\> | The version of each package that the board’s block classes, plugin classes and board options come from, by the package’s name. | [srcts/types/board.ts:202](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L202) |
|  `board` | `readonly` | [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board), `"blocks"` \| `"options"` \| `"plugins"`\> & `object` | The board, with each block, board option and plugin as a JSON board holds it. | [srcts/types/board.ts:207](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L207) |

------------------------------------------------------------------------

### JsonBlock

Defined in:
[srcts/types/board.ts:225](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L225)

A block as a JSON board holds it, with the version of its class’s state,
which the class’s entry in the block registry gives.

#### Extends

- [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block),
  `"registry_id"`\>

#### Properties

| Property | Modifier | Type | Description | Inherited from | Defined in |
|----|----|----|----|----|----|
|  `state` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | Its block state: its values for the formals of its class’s `expr`, as `{ n: 6 }`. | [`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block).[`state`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#property-blockstate) | [srcts/types/board.ts:142](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L142) |
|  `name` | `readonly` | `string` | Its name, as the user sees it, as “Head”. | [`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block).[`name`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#property-blockname) | [srcts/types/board.ts:144](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L144) |
|  `locked` | `readonly` | `boolean` \| `null` | Its lock, which fixes its state where the board lock is on: true locks the block, false leaves it open, and null follows the board lock, so that the board lock locks the block. The store’s locked() says which blocks a lock fixes, so that no frontend reads null as open. | [`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block).[`locked`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#property-blocklocked) | [srcts/types/board.ts:151](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L151) |
|  `registry_id` | `readonly` | `object` | Its class’s registry id, as a plain record, as `{ package: "blockr.core", id: "head_block" }`. | \- | [srcts/types/board.ts:230](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L230) |
| `registry_id.package` | `readonly` | `string` \| `null` | The package of its class, or null for a class that an app script defines. | \- | [srcts/types/board.ts:234](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L234) |
| `registry_id.id` | `readonly` | `string` | The id of its class within the package. | \- | [srcts/types/board.ts:236](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L236) |
|  `version` | `readonly` | `number` | The version of its class’s state. | \- | [srcts/types/board.ts:239](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L239) |

------------------------------------------------------------------------

### JsonOption

Defined in:
[srcts/types/board.ts:251](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L251)

A board option’s value as a JSON board holds it, with the version of the
value’s shape, which R’s
[`board_option_version()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_option_version.md)
gives, and the package that lists the board option, or null where no
package lists it. A board option’s id holds no package, unlike the id of
a block’s class or of a plugin’s class, which holds the package beside
the id within it. So the JSON board records the package here, and a
board that opens without the package names it.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `value` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | The board option’s value. | [srcts/types/board.ts:253](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L253) |
|  `version` | `readonly` | `number` | The version of the value’s shape. | [srcts/types/board.ts:255](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L255) |
|  `package` | `readonly` | `string` \| `null` | The package that lists the board option, or null where no package lists it. | [srcts/types/board.ts:259](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L259) |

------------------------------------------------------------------------

### JsonPlugin

Defined in:
[srcts/types/board.ts:267](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L267)

A plugin’s state as a JSON board holds it, under the package and the id
of the plugin’s class, with the version of the state’s shape, which R’s
[`plugin_version()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
gives for the class.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `state` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | The plugin’s state. | [srcts/types/board.ts:269](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L269) |
|  `version` | `readonly` | `number` | The version of the state’s shape. | [srcts/types/board.ts:271](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/types/board.ts#L271) |

## Opening

### Migration

> **Migration** = (`state`, `version`) =\>
> [`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block)\$\$\`"state"\`\$\$

Defined in:
[srcts/store/registrations.ts:343](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L343)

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
| `state` | [`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block)\$\$\`"state"\`\$\$ |
| `version` | `number` |

#### Returns

[`Block`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#block)\$\$\`"state"\`\$\$

------------------------------------------------------------------------

### Dropped

Defined in:
[srcts/store/open.ts:75](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/open.ts#L75)

What the store names of what it dropped as it opened a board, so that
the user learns what to install.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `about` | `readonly` | { `package`: `string`; `version`: `string`; } \| { `block`: `string`; `name`: `string`; `registry_id`: [`RegistryId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#registryid); } \| { `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); } \| { `option`: `string`; `scope?`: `"user"`; } | What the store dropped, as a notification’s `about` names a board object, such as `{ block: "a" }`, with what only its kind of record has. | [srcts/store/open.ts:80](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/open.ts#L80) |
|  `package` | `readonly` | `string` \| `null` | The package that what the store dropped comes from: the package itself, the package of a block’s class or of a plugin’s class, which their ids hold, or the package that the JSON board records beside a board option’s value. It is null where nothing names one, as for a block class that an app script defines, whose id holds no package, or for a board option that no package listed where the board was written. | [srcts/store/open.ts:129](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/open.ts#L129) |

## Storage plugins

### Storage

Defined in:
[srcts/store/registrations.ts:166](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L166)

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
since controls() reads core.lock.

#### Methods

##### controls()

> **controls**(`args`): readonly [`StorageControl`](#storagecontrol)\[\]

Defined in:
[srcts/store/registrations.ts:175](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L175)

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
[srcts/store/registrations.ts:180](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L180)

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
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`string`
> \| `undefined`\>

Defined in:
[srcts/store/registrations.ts:188](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L188)

The text of a board to open in place of the one that R sent, such as the
board that the page’s URL names for session management, or undefined for
R’s. Core calls it once, as the page starts, with
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
the id of the plugin’s class and a signal that aborts as the page stops,
and not under the load lock, which fixes the app to the board that R
sent.

###### Parameters

| Parameter | Type |
|----|----|
| `args` | { `core`: [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi); `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); `signal`: [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal); } |
| `args.core` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) |
| `args.plugin` | [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid) |
| `args.signal` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`string`
\| `undefined`\>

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
[srcts/store/registrations.ts:198](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L198)

A storage control: a button, a menu or a status, which a frontend draws
each in its own look. Its id names it within its list, the controls() or
the items of a menu, and a frontend may place a control of the top list
by its id apart from the rest.

#### Union Members

##### Type Literal

{ `kind`: `"button"`; `id`: `string`; `label`: `string`; `tooltip?`:
`string`; `shortcut?`: `string`; `disabled?`: `boolean`; `run`():
[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>;
}

| Name | Type | Description | Defined in |
|----|----|----|----|
| `kind` | `"button"` | That the control is a button. | [srcts/store/registrations.ts:201](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L201) |
| `id` | `string` | Its id within its list. | [srcts/store/registrations.ts:203](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L203) |
| `label` | `string` | What the button says. | [srcts/store/registrations.ts:205](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L205) |
| `tooltip?` | `string` | What shows as the pointer rests on the button. | [srcts/store/registrations.ts:207](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L207) |
| `shortcut?` | `string` | Written as a command’s shortcut is, such as “Mod+S”, which a frontend binds, for a button inside a menu too. | [srcts/store/registrations.ts:212](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L212) |
| `disabled?` | `boolean` | Whether the button runs nothing for now, false unless given. | [srcts/store/registrations.ts:214](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L214) |
| `run()` | () =\> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\> | What the button does. The plugin tells the user why it failed, through a notification of its own. A frontend logs a run() that rejects, as a fault of the plugin. | [srcts/store/registrations.ts:220](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L220) |

------------------------------------------------------------------------

##### Type Literal

{ `kind`: `"menu"`; `id`: `string`; `label`: `string`; `items`: readonly
[`StorageControl`](#storagecontrol)\[\]; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `kind` | `"menu"` | That the control is a menu. | [srcts/store/registrations.ts:224](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L224) |
| `id` | `string` | Its id within its list. | [srcts/store/registrations.ts:226](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L226) |
| `label` | `string` | What the menu’s button says. | [srcts/store/registrations.ts:228](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L228) |
| `items` | readonly [`StorageControl`](#storagecontrol)\[\] | What opens from it: buttons, statuses and further menus. | [srcts/store/registrations.ts:230](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L230) |

------------------------------------------------------------------------

##### Type Literal

{ `kind`: `"status"`; `id`: `string`; `text`: `string`; `tooltip?`:
`string`; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `kind` | `"status"` | That the control is a status. | [srcts/store/registrations.ts:234](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L234) |
| `id` | `string` | Its id within its list. | [srcts/store/registrations.ts:236](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L236) |
| `text` | `string` | Text that runs nothing, such as “Saved”. | [srcts/store/registrations.ts:238](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L238) |
| `tooltip?` | `string` | What shows as the pointer rests on the status. | [srcts/store/registrations.ts:240](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/store/registrations.ts#L240) |
