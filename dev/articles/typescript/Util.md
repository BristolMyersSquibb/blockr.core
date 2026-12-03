# Util

What core ships to packages as `@blockr/core/util`: its helpers for
plain data, for errors and for the text of messages, which core’s own
code uses too.

The page’s import map serves them, so that every module imports the one
copy, core’s runtime too. None of them needs `core`, so code that gets
no `core` uses them as well, such as a package’s build script, or the
code of a plugin’s class that reads the plugin’s state.

The guide to the React SDK, the binding and the controls covers these
helpers beside the other entries that a module imports
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html>).

## own()

> **own**\<`T`\>(`record`, `key`): `T` \| `undefined`

Defined in:
[srcts/util/index.ts:28](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/util/index.ts#L28)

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
[srcts/util/index.ts:55](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/util/index.ts#L55)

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
[srcts/util/index.ts:57](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/util/index.ts#L57)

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
[srcts/util/index.ts:67](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/util/index.ts#L67)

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
[srcts/util/index.ts:39](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/util/index.ts#L39)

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
[srcts/util/index.ts:47](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/util/index.ts#L47)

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
[srcts/util/index.ts:87](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/util/index.ts#L87)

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
[srcts/util/index.ts:97](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/util/index.ts#L97)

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
[srcts/util/index.ts:107](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/util/index.ts#L107)

A logical from text, such as an environment variable’s value, as R’s
as.logical() reads the text without the spaces around it, or undefined
where R reads NA.

### Parameters

| Parameter | Type     |
|-----------|----------|
| `text`    | `string` |

### Returns

`boolean` \| `undefined`
