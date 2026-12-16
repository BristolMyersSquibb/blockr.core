# Evaluation

The scheduler, which has R evaluate what is demanded, and the status
that it keeps of each block.

Import them from `@blockr/core`.

## Scheduler

Defined in:
[srcts/scheduler/scheduler.ts:86](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/scheduler.ts#L86)

The scheduler, which tracks what the client knows about evaluation, and
which frontends, plugins and packages ask for evaluations, as Evaluation
in the client has it
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10>). It
does three things: - It keeps a revision for each block. The revision
goes up whenever the block’s recipe changes or something invalidates the
block. - It has R evaluate what is demanded, with everything upstream of
it. Evaluations go by the evaluation priority each demand gives, and in
topological order within one priority. - It keeps each block’s status
from R’s replies, and from the evaluations that the transport could not
send. There is one scheduler per board. Core creates it beside the store
and hands it to frontends and plugins through
[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
which gives them some of its methods, and ends it as another board
opens. The guide Evaluating a block follows a demand through the
scheduler until core mounts the block’s output, and explains how the
scheduler decides what to send
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html>).

### Methods

#### demand()

> **demand**(`owner`, `blocks`, `options?`): [`Demand`](#demand)

Defined in:
[srcts/scheduler/scheduler.ts:96](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/scheduler.ts#L96)

Keeps the blocks evaluated, with everything upstream of them, until the
returned demand is released. The blocks are a set, such as what a view
shows, or a function of the board. The scheduler calls such a function
again after every change to the board. The evaluation priority is 0
unless given. The owner, such as “blockr.dock”, says whose demand it is.
The scheduler names the owner where needed, as when a function of the
board throws.

##### Parameters

| Parameter | Type |
|----|----|
| `owner` | `string` |
| `blocks` | [`Iterable`](https://www.typescriptlang.org/docs/handbook/iterators-and-generators.html#iterable-interface)\<`string`, `any`, `any`\> \| ((`board`) =\> [`Iterable`](https://www.typescriptlang.org/docs/handbook/iterators-and-generators.html#iterable-interface)\<`string`\>) |
| `options?` | { `priority?`: `number`; } |
| `options.priority?` | `number` |

##### Returns

[`Demand`](#demand)

#### evaluate()

> **evaluate**(`blocks`, `params?`, `options?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`,
> [`BlockStatus`](#blockstatus)\>\>

Defined in:
[srcts/scheduler/scheduler.ts:118](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/scheduler.ts#L118)

A one-time evaluation. It brings the blocks and their upstream up to
date without keeping them so. It resolves with each block’s status by id
once none of the blocks reads stale or unevaluated, at whatever revision
each has by then. A block that leaves the board meanwhile is left out.
The evaluation rejects once it is left with no block, or when the
scheduler ends as another board opens. It stops once the signal aborts.

With parameters, it evaluates each block once, whether the block is
stale or not. R passes the parameters to the block’s block_eval()
method. Each evaluation goes once R holds what the block reads, at the
revision the block has then. Once sent, it is never cancelled. The
evaluation resolves with the statuses R’s replies give. It rejects where
an input or a block upstream keeps a block waiting, as the block’s
status says in `keptWaiting`, since no result is in sight. A block that
R says waits goes to R, as for its save button.

##### Parameters

| Parameter | Type |
|----|----|
| `blocks` | [`Iterable`](https://www.typescriptlang.org/docs/handbook/iterators-and-generators.html#iterable-interface)\<`string`\> |
| `params?` | [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\> |
| `options?` | { `priority?`: `number`; `signal?`: [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal); } |
| `options.priority?` | `number` |
| `options.signal?` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`,
[`BlockStatus`](#blockstatus)\>\>

#### invalidate()

> **invalidate**(`id`): `void`

Defined in:
[srcts/scheduler/scheduler.ts:128](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/scheduler.ts#L128)

Gives the block and every block downstream of it a new revision. They
evaluate again where something demands them, and turn stale where
nothing does. A block that the board lacks is passed over.

##### Parameters

| Parameter | Type     |
|-----------|----------|
| `id`      | `string` |

##### Returns

`void`

#### status()

> **status**(`id`): [`BlockStatus`](#blockstatus) \| `undefined`

Defined in:
[srcts/scheduler/scheduler.ts:133](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/scheduler.ts#L133)

The block’s status now, or undefined for a block that the board lacks.
It is the same object until subscribe() announces that it changed.

##### Parameters

| Parameter | Type     |
|-----------|----------|
| `id`      | `string` |

##### Returns

[`BlockStatus`](#blockstatus) \| `undefined`

#### subscribe()

> **subscribe**(`fn`): () =\> `void`

Defined in:
[srcts/scheduler/scheduler.ts:135](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/scheduler.ts#L135)

Calls `fn` after statuses change, with the blocks whose status changed.

##### Parameters

| Parameter | Type                   |
|-----------|------------------------|
| `fn`      | (`changed`) =\> `void` |

##### Returns

() =\> `void`

#### request()

> **request**(`request`, `options?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<{
> `reply`:
> [`Reply`](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/inst/protocol/README.md#messages);
> `body`: [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) \|
> `null`; }\>

Defined in:
[srcts/scheduler/scheduler.ts:152](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/scheduler.ts#L152)

Sends an output or a request to R through the client, as the client’s
own request() does. This way the scheduler sees everything R is asked to
run. When the session ends before R replies, it sends an output, an
output class’s request and a block class’s request to the next session
again. It rejects an action, a board option’s request and a plugin’s
with the SessionEndedError, since they may have run. Once the scheduler
has ended, it rejects every request. A reply of `missing` goes back to
the caller. The caller asks again once the blocks are evaluated at their
current revisions. Only a fault in R makes R lack a result that reads
ready at the block’s current revision. The scheduler then invalidates
that block first.

##### Parameters

| Parameter | Type |
|----|----|
| `request` | [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`BlockClassRequest`](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/inst/protocol/README.md#requests), `"id"` \| `"body"` \| `"traceparent"`\> \| [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`BoardOptionRequest`](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/inst/protocol/README.md#requests), `"id"` \| `"body"` \| `"traceparent"`\> \| [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`PluginRequest`](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/inst/protocol/README.md#requests), `"id"` \| `"body"` \| `"traceparent"`\> \| [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`OutputClassRequest`](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/inst/protocol/README.md#requests), `"id"` \| `"body"` \| `"traceparent"`\> \| [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`RendererRequest`](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/inst/protocol/README.md#requests), `"id"` \| `"body"` \| `"traceparent"`\> \| [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`OutputRequest`](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/inst/protocol/README.md#outputs), `"id"` \| `"body"` \| `"traceparent"`\> |
| `options?` | `RequestOptions` |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<{
`reply`:
[`Reply`](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/inst/protocol/README.md#messages);
`body`: [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) \|
`null`; }\>

#### inputs()

> **inputs**(`id`): `Inputs` \| `undefined`

Defined in:
[srcts/scheduler/scheduler.ts:168](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/scheduler.ts#L168)

The inputs of the block’s recipe, in the order of its class’s inputs,
each with the upstream block that feeds it, or none where R binds it,
and the inputs that no link feeds. It is undefined for a block that the
board lacks. A block’s UI module reads its inputs and has its requests
read them through this.

##### Parameters

| Parameter | Type     |
|-----------|----------|
| `id`      | `string` |

##### Returns

`Inputs` \| `undefined`

#### start()

> **start**(): `void`

Defined in:
[srcts/scheduler/scheduler.ts:173](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/scheduler.ts#L173)

Lets the scheduler send evaluations. It holds them from its creation
until then. Core calls it once the frontend’s render() has returned.

##### Returns

`void`

#### session()

> **session**(): `void`

Defined in:
[srcts/scheduler/scheduler.ts:179](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/scheduler.ts#L179)

Hears that R answered the hello of a new session. That session holds no
results, so every block gets a new revision. Every block then reads
stale until it is evaluated again.

##### Returns

`void`

------------------------------------------------------------------------

## Demand

Defined in:
[srcts/scheduler/scheduler.ts:183](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/scheduler.ts#L183)

A demand that demand() returns. Only its holder replaces or releases it.

### Methods

#### set()

> **set**(`blocks`, `options?`): `void`

Defined in:
[srcts/scheduler/scheduler.ts:187](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/scheduler.ts#L187)

Replaces the blocks it demands, and its evaluation priority where given.

##### Parameters

| Parameter | Type |
|----|----|
| `blocks` | [`Iterable`](https://www.typescriptlang.org/docs/handbook/iterators-and-generators.html#iterable-interface)\<`string`, `any`, `any`\> \| ((`board`) =\> [`Iterable`](https://www.typescriptlang.org/docs/handbook/iterators-and-generators.html#iterable-interface)\<`string`\>) |
| `options?` | { `priority?`: `number`; } |
| `options.priority?` | `number` |

##### Returns

`void`

#### release()

> **release**(): `void`

Defined in:
[srcts/scheduler/scheduler.ts:195](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/scheduler.ts#L195)

Ends the demand, after which the scheduler keeps none of its blocks
evaluated for it.

##### Returns

`void`

------------------------------------------------------------------------

## BlockStatus

Defined in:
[srcts/scheduler/status.ts:50](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L50)

A block’s status, as the scheduler keeps it for whatever draws the
block.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `status` | `readonly` | [`Status`](#status) | What the block reads, as [`Status`](#status) has it. | [srcts/scheduler/status.ts:52](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L52) |
|  `revision` | `readonly` | `number` | The block’s current revision. | [srcts/scheduler/status.ts:54](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L54) |
|  `evaluated` | `readonly` | `number` \| `null` | The revision that R’s latest reply for it was for, null before its first. | [srcts/scheduler/status.ts:58](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L58) |
|  `running` | `readonly` | `boolean` | Whether an evaluation of it is sent and not yet answered. | [srcts/scheduler/status.ts:60](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L60) |
|  `conditions` | `readonly` | readonly [`Condition`](#condition)\[\] | From the latest reply, which replaces those of the reply before. A block that an input or a block upstream keeps waiting has none, and so has a block whose latest evaluation the transport could not send. | [srcts/scheduler/status.ts:66](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L66) |
|  `stdout` | `readonly` | `string` | Its standard output, from the latest reply. | [srcts/scheduler/status.ts:68](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L68) |
|  `stderr` | `readonly` | `string` | Its standard error, from the latest reply. | [srcts/scheduler/status.ts:70](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L70) |
|  `summary` | `readonly` | `string` \| `null` | The result’s summary from that reply, as “\<data.frame\> \[150 × 7\]”. | [srcts/scheduler/status.ts:72](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L72) |
|  `reason` | `readonly` | `string` \| `null` | Why the block is invalid or waiting, from that reply, as R sends it. Where an input or a block upstream keeps the block waiting, the scheduler writes it, naming what the block waits for. | [srcts/scheduler/status.ts:78](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L78) |
|  `keptWaiting` | `readonly` | [`KeptWaiting`](#keptwaiting) \| `null` | What keeps the block waiting, where an input or a block upstream does, as { unlinked: \[“data”\] } or { upstream: \[“u”\] }. No result is in sight then, so the block’s evaluation with parameters is not sent. It is null for any other block. That includes a block for which R replied `waiting`, which runs once an evaluation with parameters asks, as its save button does. | [srcts/scheduler/status.ts:86](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L86) |
|  `unsent` | `readonly` | `string` \| `null` | Why the transport could not send the block’s latest evaluation, as “The evaluation could not be sent to R: The transport is closed.”. It holds until R next replies for the block. R never got that evaluation, so this is no condition. | [srcts/scheduler/status.ts:93](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L93) |

------------------------------------------------------------------------

## Status

> **Status** = `"unevaluated"` \| `"stale"` \| `"waiting"` \|
> `"invalid"` \| `"ready"` \| `"failed"`

Defined in:
[srcts/scheduler/status.ts:27](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L27)

A block’s status is the first of these that holds: - It reads `waiting`
while an input or a block upstream keeps it from running, as its
`keptWaiting` says. - It reads `failed` while the transport could not
send the evaluation of its revision, and `stale` once the revision moves
on, until R replies. - It reads `unevaluated` before its first reply. -
It reads `stale` while its revision is newer than its latest reply’s. -
Otherwise it reads what that reply says: `ready` for ok, `failed` for
error, `invalid` for invalid and `waiting` for waiting, which R replies
for a block that runs only once asked, such as by its save button.

------------------------------------------------------------------------

## KeptWaiting

> **KeptWaiting** = { `unlinked`: readonly `string`\[\]; } \| {
> `upstream`: readonly
> [`BlockId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#blockid)\[\];
> }

Defined in:
[srcts/scheduler/status.ts:39](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L39)

What keeps a block from running: the inputs that no link feeds, or else
the blocks upstream that read failed, invalid or waiting.

### Union Members

#### Type Literal

{ `unlinked`: readonly `string`\[\]; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `unlinked` | readonly `string`\[\] | The data inputs that no link feeds. | [srcts/scheduler/status.ts:42](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L42) |

------------------------------------------------------------------------

#### Type Literal

{ `upstream`: readonly
[`BlockId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#blockid)\[\];
}

| Name | Type | Description | Defined in |
|----|----|----|----|
| `upstream` | readonly [`BlockId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#blockid)\[\] | The blocks upstream that read failed, invalid or waiting. | [srcts/scheduler/status.ts:46](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/scheduler/status.ts#L46) |

------------------------------------------------------------------------

## Condition

Defined in:
[srcts/protocol/messages.ts:248](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/protocol/messages.ts#L248)

A condition that R raised for what the client asked of it, as R’s reply
holds it.

### Properties

| Property | Type | Description | Defined in |
|----|----|----|----|
|  `severity` | `"error"` \| `"message"` \| `"warning"` | Whether it is an error, a warning or a message. | [srcts/protocol/messages.ts:250](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/protocol/messages.ts#L250) |
|  `class` | `string`\[\] | The class vector it has in R, as \[“simpleWarning”, “warning”, “condition”\]. | [srcts/protocol/messages.ts:254](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/protocol/messages.ts#L254) |
|  `phase?` | [`Phase`](#phase) | What raised it. A condition that R raises itself, such as for an evaluation that a lock refuses, has none. | [srcts/protocol/messages.ts:259](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/protocol/messages.ts#L259) |
|  `message` | `string` | Its message, as conditionMessage() gives it in R. | [srcts/protocol/messages.ts:261](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/protocol/messages.ts#L261) |

------------------------------------------------------------------------

## Phase

> **Phase** = `"expr"` \| `"inputs"` \| `"block_eval"` \|
> `"result_summary"` \| `"output"` \| `"request"`

Defined in:
[srcts/protocol/messages.ts:265](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/protocol/messages.ts#L265)

What raised a condition in R.
