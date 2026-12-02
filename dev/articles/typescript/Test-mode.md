# Test mode

What the page gives end-to-end tests in Shiny’s test mode.

## blockr-test

What the page gives end-to-end tests in Shiny’s test mode, as shinytest2
starts an app
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#testing>).
The client holds the board and each block’s status. Core holds, for the
page, which block has focus, which blocks and plugins are on screen and
the notifications. These are what a frontend offers other plugins,
beside showing a block or a plugin
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#what-a-frontend-offers-other-plugins>).
So in test mode, the script that R writes for the page imports
`blockrTest()` from this module, beside startPage() from core’s runtime,
and puts what it returns on `window` as `blockrTest`, for
`AppDriver$get_js()` to read, as in
`app$get_js("blockrTest.statuses()")`. A browser test reaches core only
through this object, so the object gives each part of what a frontend
offers other plugins. A page outside test mode loads none of this
module. R exports each block’s latest result itself, through
`exportTestValues()`.

### BlockrTest

Defined in:
[srcts/modules/blockr-test/index.ts:41](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L41)

What [`blockrTest()`](#blockr-test-blockrtest-1) returns, which the page
puts on `window` as [`blockrTest`](#blockr-test-blockrtest-1), for
`AppDriver$get_js()` to read, as in
`app$get_js("blockrTest.statuses()")`.

#### Methods

##### board()

> **board**():
> [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board)
> \| `null`

Defined in:
[srcts/modules/blockr-test/index.ts:45](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L45)

A copy of the board that the store holds now, or null while core starts.

###### Returns

[`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board)
\| `null`

##### statuses()

> **statuses**():
> [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<[`BlockId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#blockid),
> [`BlockStatus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#blockstatus)\>

Defined in:
[srcts/modules/blockr-test/index.ts:51](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L51)

A copy of each block’s status now, by block id, for the blocks of the
board that the store holds, as the scheduler gives them. It holds none
while core starts.

###### Returns

[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<[`BlockId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#blockid),
[`BlockStatus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#blockstatus)\>

##### focus()

> **focus**(): `string` \| `null`

Defined in:
[srcts/modules/blockr-test/index.ts:53](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L53)

The block that has focus now, or null for none, as while core starts.

###### Returns

`string` \| `null`

##### onScreen()

> **onScreen**(): { `blocks`: readonly `string`\[\]; `plugins`: readonly
> [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid)\[\];
> } \| `null`

Defined in:
[srcts/modules/blockr-test/index.ts:58](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L58)

A copy of the blocks and plugins on screen now, as the frontend set
them, or null where the frontend has set none, as while core starts.

###### Returns

###### Type Literal

{ `blocks`: readonly `string`\[\]; `plugins`: readonly
[`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid)\[\];
}

| Name | Type | Description | Defined in |
|----|----|----|----|
| `blocks` | readonly `string`\[\] | The blocks on screen, by their ids. | [srcts/types/core-api.ts:825](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/types/core-api.ts#L825) |
| `plugins` | readonly [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid)\[\] | The plugins on screen, by the ids of their classes. | [srcts/types/core-api.ts:827](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/types/core-api.ts#L827) |

------------------------------------------------------------------------

`null`

##### notifications()

> **notifications**(): readonly
> [`Notification`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notification)\[\]

Defined in:
[srcts/modules/blockr-test/index.ts:63](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L63)

A copy of each notification that holds now, in the order they came. It
holds none while core starts.

###### Returns

readonly
[`Notification`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notification)\[\]

##### show()

> **show**(`object`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/modules/blockr-test/index.ts:70](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L70)

Has the frontend show the block or the plugin given, as
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
show() does, and resolves once the frontend has. It rejects while core
starts, and where
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
show() refuses the block or the plugin.

###### Parameters

| Parameter | Type |
|----|----|
| `object` | { `block`: `string`; } \| { `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); } |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

------------------------------------------------------------------------

### BlockrTestCore

Defined in:
[srcts/modules/blockr-test/index.ts:77](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L77)

What the object reads of the
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
of the board that is open, and the show() that it calls.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `store` | `readonly` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)\$\$\`"store"\`\$\$, `"board"` \| `"hasBoard"`\> | The store, whose board the object copies. | [srcts/modules/blockr-test/index.ts:79](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L79) |
|  `scheduler` | `readonly` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)\$\$\`"scheduler"\`\$\$, `"status"`\> | The scheduler, whose statuses the object copies. | [srcts/modules/blockr-test/index.ts:81](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L81) |
|  `focus` | `readonly` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)\$\$\`"focus"\`\$\$, `"get"`\> | Which block has focus. | [srcts/modules/blockr-test/index.ts:83](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L83) |
|  `onScreen` | `readonly` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`OnScreen`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#onscreen), `"get"`\> | Which blocks and plugins are on screen. | [srcts/modules/blockr-test/index.ts:85](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L85) |
|  `notifications` | `readonly` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)\$\$\`"notifications"\`\$\$, `"get"`\> | The notifications that hold. | [srcts/modules/blockr-test/index.ts:87](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L87) |
|  `show` | `readonly` | (`object`) =\> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\> | Has the frontend show a block or a plugin. | [srcts/modules/blockr-test/index.ts:89](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L89) |

------------------------------------------------------------------------

### blockrTest()

> **blockrTest**(`core`): [`BlockrTest`](#blockr-test-blockrtest)

Defined in:
[srcts/modules/blockr-test/index.ts:96](https://github.com/BristolMyersSquibb/blockr.core/blob/77f088bca641835996b375f4d25572e90be0ff78/srcts/modules/blockr-test/index.ts#L96)

The object, on the
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
of the board that is open, which `core` gives, and which is undefined
while core starts.

#### Parameters

| Parameter | Type |
|----|----|
| `core` | () =\> [`BlockrTestCore`](#blockr-test-blockrtestcore) \| `undefined` |

#### Returns

[`BlockrTest`](#blockr-test-blockrtest)
