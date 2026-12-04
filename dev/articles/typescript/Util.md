# Util

What core ships to packages as `@blockr/core/util`: its general helpers.
They are helpers for plain data, for errors and for the text of
messages, two helpers that move a JSON file between the page and the
user’s disk, and one that names a board’s file. Core’s own code uses
them too.

The page’s import map serves them, so that every module imports the one
copy, core’s runtime too. None of them needs `core`, so code that gets
no `core` uses them as well, such as a package’s build script, or the
code of a plugin’s class that reads the plugin’s state. Two of them need
a page: [`download()`](#download) and [`pickFile()`](#pickfile). They
reach for its document only as they run, so a build script, which runs
in Node, may still import this entry.

The guide to the React SDK, the binding and the controls covers these
helpers beside the other entries that a module imports
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html>).

## own()

> **own**\<`T`\>(`record`, `key`): `T` \| `undefined`

Defined in:
[srcts/util/index.ts:34](https://github.com/BristolMyersSquibb/blockr.core/blob/a651724de390084f5bd0ca87178572ad483fed62/srcts/util/index.ts#L34)

The value that `record` holds under `key` itself, or undefined, so that
a key such as “constructor”, as an id may be, is never read off the
prototype.

### Type Parameters

| Type Parameter |
|----------------|
|  `T`           |

### Parameters

| Parameter | Type |
|----|----|
| `record` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, `T`\>\> |
| `key` | `string` |

### Returns

`T` \| `undefined`

------------------------------------------------------------------------

## isObject()

### Call Signature

> **isObject**(`x`): `x is Readonly<Record<string, Json>>`

Defined in:
[srcts/util/index.ts:61](https://github.com/BristolMyersSquibb/blockr.core/blob/a651724de390084f5bd0ca87178572ad483fed62/srcts/util/index.ts#L61)

Whether a JSON value is an object, which an array is not, so that its
values are JSON values too.

#### Parameters

| Parameter | Type |
|----|----|
| `x` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) \| `undefined` |

#### Returns

`x is Readonly<Record<string, Json>>`

### Call Signature

> **isObject**(`x`): `x is Readonly<Record<string, unknown>>`

Defined in:
[srcts/util/index.ts:63](https://github.com/BristolMyersSquibb/blockr.core/blob/a651724de390084f5bd0ca87178572ad483fed62/srcts/util/index.ts#L63)

Whether `x` is an object, which neither an array nor null is.

#### Parameters

| Parameter | Type      |
|-----------|-----------|
| `x`       | `unknown` |

#### Returns

`x is Readonly<Record<string, unknown>>`

------------------------------------------------------------------------

## jsonEqual()

> **jsonEqual**(`a`, `b`): `boolean`

Defined in:
[srcts/util/index.ts:73](https://github.com/BristolMyersSquibb/blockr.core/blob/a651724de390084f5bd0ca87178572ad483fed62/srcts/util/index.ts#L73)

Whether two values are equal as JSON values are: the same scalar, arrays
of equal values in the same order, or objects of equal values under the
same keys, in any order.

### Parameters

| Parameter | Type      |
|-----------|-----------|
| `a`       | `unknown` |
| `b`       | `unknown` |

### Returns

`boolean`

------------------------------------------------------------------------

## errorMessage()

> **errorMessage**(`error`): `string`

Defined in:
[srcts/util/index.ts:45](https://github.com/BristolMyersSquibb/blockr.core/blob/a651724de390084f5bd0ca87178572ad483fed62/srcts/util/index.ts#L45)

What an error says, without the name of its class: the message of an
Error, or a thrown value that is no Error as a string.

### Parameters

| Parameter | Type      |
|-----------|-----------|
| `error`   | `unknown` |

### Returns

`string`

------------------------------------------------------------------------

## asError()

> **asError**(`error`):
> [`Error`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Error)

Defined in:
[srcts/util/index.ts:53](https://github.com/BristolMyersSquibb/blockr.core/blob/a651724de390084f5bd0ca87178572ad483fed62/srcts/util/index.ts#L53)

What was thrown, as an Error. A value that is no Error, such as a
string, becomes an Error that says it.

### Parameters

| Parameter | Type      |
|-----------|-----------|
| `error`   | `unknown` |

### Returns

[`Error`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Error)

------------------------------------------------------------------------

## listing()

> **listing**(`items`): `string`

Defined in:
[srcts/util/index.ts:93](https://github.com/BristolMyersSquibb/blockr.core/blob/a651724de390084f5bd0ca87178572ad483fed62/srcts/util/index.ts#L93)

A list in prose: “a”, “a and b”, “a, b and c”.

### Parameters

| Parameter | Type                  |
|-----------|-----------------------|
| `items`   | readonly `string`\[\] |

### Returns

`string`

------------------------------------------------------------------------

## asNumber()

> **asNumber**(`text`): `number`

Defined in:
[srcts/util/index.ts:103](https://github.com/BristolMyersSquibb/blockr.core/blob/a651724de390084f5bd0ca87178572ad483fed62/srcts/util/index.ts#L103)

The number that text holds, such as an environment variable’s value, or
NaN where it holds no finite number, as ““,”a” and “Inf” do, while
Number() reads “” as 0.

### Parameters

| Parameter | Type     |
|-----------|----------|
| `text`    | `string` |

### Returns

`number`

------------------------------------------------------------------------

## asLogical()

> **asLogical**(`text`): `boolean` \| `undefined`

Defined in:
[srcts/util/index.ts:113](https://github.com/BristolMyersSquibb/blockr.core/blob/a651724de390084f5bd0ca87178572ad483fed62/srcts/util/index.ts#L113)

A logical from text, such as an environment variable’s value, as R’s
as.logical() reads the text without the spaces around it, or undefined
where R reads NA.

### Parameters

| Parameter | Type     |
|-----------|----------|
| `text`    | `string` |

### Returns

`boolean` \| `undefined`

------------------------------------------------------------------------

## download()

> **download**(`text`, `name`, `doc?`): `void`

Defined in:
[srcts/util/index.ts:125](https://github.com/BristolMyersSquibb/blockr.core/blob/a651724de390084f5bd0ca87178572ad483fed62/srcts/util/index.ts#L125)

Has the browser download the text as a JSON file of the name given, as
the Save of core’s storage plugin downloads a board. It reaches for
`doc`, the page’s document unless given, only as it runs.

### Parameters

| Parameter | Type | Default value |
|----|----|----|
| `text` | `string` | `undefined` |
| `name` | `string` | `undefined` |
| `doc?` | [`Document`](https://developer.mozilla.org/docs/Web/API/Document) | `document` |

### Returns

`void`

------------------------------------------------------------------------

## pickFile()

> **pickFile**(`doc?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`string`
> \| `null`\>

Defined in:
[srcts/util/index.ts:149](https://github.com/BristolMyersSquibb/blockr.core/blob/a651724de390084f5bd0ca87178572ad483fed62/srcts/util/index.ts#L149)

Asks the user for a JSON file, and resolves with its text, or with null
where the user picks none. It rejects where the browser cannot read the
file. A browser shows its file picker only within the user’s click or
key press. So a caller calls it before it awaits anything, as the Open
of core’s storage plugin does. It reaches for `doc`, the page’s document
unless given, only as it runs.

### Parameters

| Parameter | Type | Default value |
|----|----|----|
| `doc?` | [`Document`](https://developer.mozilla.org/docs/Web/API/Document) | `document` |

### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`string`
\| `null`\>

------------------------------------------------------------------------

## fileName()

> **fileName**(`board`, `now?`): `string`

Defined in:
[srcts/util/index.ts:185](https://github.com/BristolMyersSquibb/blockr.core/blob/a651724de390084f5bd0ca87178572ad483fed62/srcts/util/index.ts#L185)

The name of a board’s file, as today’s stack names it: the board’s id
and the local time of `now`, as “brisk_otter_2026-11-06_14-03-09.json”.
Unless given, `now` is the time of the call. The Save of core’s storage
plugin calls it, and another storage plugin may call it too, so that
both name a board’s file alike.

### Parameters

| Parameter | Type |
|----|----|
| `board` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board), `"id"`\> |
| `now?` | [`Date`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Date) |

### Returns

`string`
