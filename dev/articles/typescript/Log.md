# Log

The log through which the client’s code writes log lines.

Import them from `@blockr/core`.

## Log

Defined in:
[srcts/types/log.ts:30](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/log.ts#L30)

A log whose lines name a package, as
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
log() and the `log` of each host give one. Each method writes a line at
its level, with the attributes given, which the line’s record holds
beside its message, such as the id of a block, as `blockr.block.id`.
Core names the package and the session in the record itself. So it drops
an attribute named `blockr.package.name` or `session.id`. The guide
Logging and tracing shows how the page writes the lines out, to the
console or to a collector, and what it does with the lines logged before
it has set its logger up
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/logging-and-tracing.html>).

### Methods

#### error()

> **error**(`message`, `attributes?`): `void`

Defined in:
[srcts/types/log.ts:32](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/log.ts#L32)

An error, which an Error gives with its stack.

##### Parameters

| Parameter | Type |
|----|----|
| `message` | `string` \| [`Error`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Error) |
| `attributes?` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> |

##### Returns

`void`

#### warn()

> **warn**(`message`, `attributes?`): `void`

Defined in:
[srcts/types/log.ts:34](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/log.ts#L34)

A warning: something went wrong, but what was asked goes on.

##### Parameters

| Parameter | Type |
|----|----|
| `message` | `string` |
| `attributes?` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> |

##### Returns

`void`

#### info()

> **info**(`message`, `attributes?`): `void`

Defined in:
[srcts/types/log.ts:36](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/log.ts#L36)

Something that happened that is worth knowing as the app runs.

##### Parameters

| Parameter | Type |
|----|----|
| `message` | `string` |
| `attributes?` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> |

##### Returns

`void`

#### debug()

> **debug**(`message`, `attributes?`): `void`

Defined in:
[srcts/types/log.ts:38](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/log.ts#L38)

A detail that helps find the cause of a problem.

##### Parameters

| Parameter | Type |
|----|----|
| `message` | `string` |
| `attributes?` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> |

##### Returns

`void`

#### trace()

> **trace**(`message`, `attributes?`): `void`

Defined in:
[srcts/types/log.ts:40](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/log.ts#L40)

A step of what the code does, finer than debug.

##### Parameters

| Parameter | Type |
|----|----|
| `message` | `string` |
| `attributes?` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> |

##### Returns

`void`

------------------------------------------------------------------------

## LogLine

Defined in:
[srcts/types/log.ts:47](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/log.ts#L47)

A log line as a logger writes it out, and as the stubs of the hosts hold
what a module logs.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `level` | `readonly` | [`LogLevel`](#loglevel) | The line’s level. | [srcts/types/log.ts:49](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/log.ts#L49) |
|  `message` | `readonly` | `string` | The line’s message. | [srcts/types/log.ts:51](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/log.ts#L51) |
|  `package` | `readonly` | `string` \| `null` | The package that wrote it, or null for a module of a block class that is defined outside a package. | [srcts/types/log.ts:56](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/log.ts#L56) |
|  `error?` | `readonly` | [`Error`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Error) | The Error that an error was logged with, whose stack goes with it. | [srcts/types/log.ts:58](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/log.ts#L58) |
|  `attributes` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | What the line’s record holds beside its message, such as the id of a block, as `blockr.block.id`. | [srcts/types/log.ts:63](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/log.ts#L63) |
|  `time` | `readonly` | `number` | When it was logged, in milliseconds since the epoch, since the page may write it out later, once it knows its logger. | [srcts/types/log.ts:68](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/log.ts#L68) |

------------------------------------------------------------------------

## LogLevel

> **LogLevel** = `"error"` \| `"warn"` \| `"info"` \| `"debug"` \|
> `"trace"`

Defined in:
[srcts/types/log.ts:15](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/log.ts#L15)

The levels of a log line, from the most severe. They are R’s but for
fatal, which stops R and has nothing to stop in the client.
