# Log

The log through which the client’s code writes log lines.

## Log

Defined in:
[srcts/types/log.ts:26](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/log.ts#L26)

A log whose lines name a package, as
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
log() and the `log` of each host give one. Each method writes a line at
its level, with the attributes given, which the line’s record holds
beside its message, such as the id of a block, as `blockr.block.id`.
Core names the package and the session in the record itself. So it drops
an attribute named `blockr.package.name` or `session.id`.

### Methods

#### error()

> **error**(`message`, `attributes?`): `void`

Defined in:
[srcts/types/log.ts:28](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/log.ts#L28)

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
[srcts/types/log.ts:30](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/log.ts#L30)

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
[srcts/types/log.ts:32](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/log.ts#L32)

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
[srcts/types/log.ts:34](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/log.ts#L34)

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
[srcts/types/log.ts:36](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/log.ts#L36)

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
[srcts/types/log.ts:43](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/log.ts#L43)

A log line as a logger writes it out, and as the stubs of the hosts hold
what a module logs.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `level` | `readonly` | [`LogLevel`](#loglevel) | The line’s level. | [srcts/types/log.ts:45](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/log.ts#L45) |
|  `message` | `readonly` | `string` | The line’s message. | [srcts/types/log.ts:47](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/log.ts#L47) |
|  `package` | `readonly` | `string` \| `null` | The package that wrote it, or null for a module of a block class that is defined outside a package. | [srcts/types/log.ts:52](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/log.ts#L52) |
|  `error?` | `readonly` | [`Error`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Error) | The Error that an error was logged with, whose stack goes with it. | [srcts/types/log.ts:54](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/log.ts#L54) |
|  `attributes` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | What the line’s record holds beside its message, such as the id of a block, as `blockr.block.id`. | [srcts/types/log.ts:59](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/log.ts#L59) |
|  `time` | `readonly` | `number` | When it was logged, in milliseconds since the epoch, since the page may write it out later, once it knows its logger. | [srcts/types/log.ts:64](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/log.ts#L64) |

------------------------------------------------------------------------

## LogLevel

> **LogLevel** = `"error"` \| `"warn"` \| `"info"` \| `"debug"` \|
> `"trace"`

Defined in:
[srcts/types/log.ts:15](https://github.com/BristolMyersSquibb/blockr.core/blob/fcd98ee37bdc9a314b1d9b517c61fd76ee8be2b5/srcts/types/log.ts#L15)

The levels of a log line, from the most severe. They are R’s but for
fatal, which stops R and has nothing to stop in the client.
