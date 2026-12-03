# Log

The log through which the client’s code writes log lines.

## Log

Defined in:
[srcts/types/log.ts:24](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/types/log.ts#L24)

A log whose lines name a package, as
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
log() and the `log` of each host give one. Each method writes a line at
its level, with the attributes given, which the line’s record holds
beside its message, such as the id of a block, as `blockr.block.id`.

### Methods

#### error()

> **error**(`message`, `attributes?`): `void`

Defined in:
[srcts/types/log.ts:26](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/types/log.ts#L26)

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
[srcts/types/log.ts:28](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/types/log.ts#L28)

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
[srcts/types/log.ts:30](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/types/log.ts#L30)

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
[srcts/types/log.ts:32](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/types/log.ts#L32)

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
[srcts/types/log.ts:34](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/types/log.ts#L34)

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
[srcts/types/log.ts:41](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/types/log.ts#L41)

A log line as a logger writes it out, and as the stubs of the hosts hold
what a module logs.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `level` | `readonly` | [`LogLevel`](#loglevel) | The line’s level. | [srcts/types/log.ts:43](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/types/log.ts#L43) |
|  `message` | `readonly` | `string` | The line’s message. | [srcts/types/log.ts:45](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/types/log.ts#L45) |
|  `package` | `readonly` | `string` \| `null` | The package that wrote it, or null for a module of a block class that is defined outside a package. | [srcts/types/log.ts:50](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/types/log.ts#L50) |
|  `error?` | `readonly` | [`Error`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Error) | The Error that an error was logged with, whose stack goes with it. | [srcts/types/log.ts:52](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/types/log.ts#L52) |
|  `attributes` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | What the line’s record holds beside its message, such as the id of a block, as `blockr.block.id`. | [srcts/types/log.ts:57](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/types/log.ts#L57) |
|  `time` | `readonly` | `number` | When it was logged, in milliseconds since the epoch, since the page may write it out later, once it knows its logger. | [srcts/types/log.ts:62](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/types/log.ts#L62) |

------------------------------------------------------------------------

## LogLevel

> **LogLevel** = `"error"` \| `"warn"` \| `"info"` \| `"debug"` \|
> `"trace"`

Defined in:
[srcts/types/log.ts:15](https://github.com/BristolMyersSquibb/blockr.core/blob/d11e6bc89fa43b197fd7e3007fdb75e769229512/srcts/types/log.ts#L15)

The levels of a log line, from the most severe. They are R’s but for
fatal, which stops R and has nothing to stop in the client.
