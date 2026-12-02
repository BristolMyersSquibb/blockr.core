# Ids

What core ships for the ids of what packages define, beside
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
id(), which makes one, as `@blockr/core/ids`: how a message names an id,
and whether a value holds one as JSON holds one.

The page’s import map serves them, so that every module imports the one
copy, core’s runtime too. Neither keeps a table of ids, so code that
gets no `core` uses them as well, such as the code of a plugin’s class
that reads the plugin’s state.

## idText()

> **idText**(`x`): `string`

Defined in:
[srcts/ids/index.ts:19](https://github.com/BristolMyersSquibb/blockr.core/blob/879e60219ed7a8f142b1d55717d2bd755aef0d75/srcts/ids/index.ts#L19)

How a message names an id, as “head_block of blockr.core”, or by the id
alone for what an app script defines.

### Parameters

| Parameter   | Type                                               |
|-------------|----------------------------------------------------|
| `x`         | { `package`: `string` \| `null`; `id`: `string`; } |
| `x.package` | `string` \| `null`                                 |
| `x.id`      | `string`                                           |

### Returns

`string`

------------------------------------------------------------------------

## isIdRecord()

### Call Signature

> **isIdRecord**(`x`, `nullable?`):
> `x is { package: string; id: string }`

Defined in:
[srcts/ids/index.ts:29](https://github.com/BristolMyersSquibb/blockr.core/blob/879e60219ed7a8f142b1d55717d2bd755aef0d75/srcts/ids/index.ts#L29)

Whether `x` holds a package and an id as an id does, as JSON gives one:
an object of exactly `package`, a non-empty string, or null where
`nullable` is true, and
[`id`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#id),
a non-empty string. These are the pairs that
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
id() takes.

#### Parameters

| Parameter   | Type      |
|-------------|-----------|
| `x`         | `unknown` |
| `nullable?` | `false`   |

#### Returns

`x is { package: string; id: string }`

### Call Signature

> **isIdRecord**(`x`, `nullable`): x is { package: string \| null; id:
> string }

Defined in:
[srcts/ids/index.ts:42](https://github.com/BristolMyersSquibb/blockr.core/blob/879e60219ed7a8f142b1d55717d2bd755aef0d75/srcts/ids/index.ts#L42)

Whether `x` holds a package and an id, or null and an id, where
`nullable` is true.

#### Parameters

| Parameter  | Type      |
|------------|-----------|
| `x`        | `unknown` |
| `nullable` | `true`    |

#### Returns

x is { package: string \| null; id: string }
