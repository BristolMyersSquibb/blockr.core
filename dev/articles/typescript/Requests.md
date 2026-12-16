# Requests

What a module asks of R beside an evaluation: the options of a request,
and why a request rejects.

Import them from `@blockr/core`.

## RequestOpts

Defined in:
[srcts/types/core-api.ts:939](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/core-api.ts#L939)

The options of a request that a plugin makes of R, through
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
request().

### Properties

| Property | Type | Description | Defined in |
|----|----|----|----|
|  `reads?` | `string`\[\] | The blocks it reads, which core has evaluated first. | [srcts/types/core-api.ts:941](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/core-api.ts#L941) |
|  `signal?` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) | Gives it up, as a cancel does on the wire. | [srcts/types/core-api.ts:943](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/core-api.ts#L943) |
|  `file?` | [`File`](https://developer.mozilla.org/docs/Web/API/File) | A file it sends, which R hands the request’s function in its argument `file`, and a block class’s request in the argument that its [`new_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md) names. | [srcts/types/core-api.ts:949](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/core-api.ts#L949) |
|  `progress?` | (`note`) =\> `void` | Hears each progress note that R sends for it. | [srcts/types/core-api.ts:951](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/core-api.ts#L951) |
|  `notifier?` | [`Notifier`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notifier) | Takes the notifications of each of R’s replies to it, ok or error, one for each condition of the reply, and none for a reply without conditions, as [`Notifier`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notifier) has it. A reply of error still rejects with its conditions. A plugin passes it only for a request of its own, since core cannot tell which plugin calls. | [srcts/types/core-api.ts:960](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/core-api.ts#L960) |

------------------------------------------------------------------------

## HostRequestOpts

> **HostRequestOpts** =
> [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`RequestOpts`](#requestopts),
> `"reads"`\>

Defined in:
[srcts/types/hosts.ts:217](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L217)

The options of a host’s request, such as the file of an upload or the
bitmap of a chart. The host fills in the blocks it reads, from the
block’s inputs or the output it holds. The conditions of R’s reply raise
notifications about the module’s block or board option, which the
frontend shows, as on the block’s card, unless the module takes them
through the request’s notifier, as a module that shows them itself does.

------------------------------------------------------------------------

## OutputRequestOpts

Defined in:
[srcts/types/hosts.ts:222](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L222)

The options of an output’s request: as a host’s, with the request’s
scope.

### Extends

- [`HostRequestOpts`](#hostrequestopts)

### Properties

| Property | Type | Description | Inherited from | Defined in |
|----|----|----|----|----|
|  `signal?` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) | Gives it up, as a cancel does on the wire. | [`RequestOpts`](#requestopts).[`signal`](#property-requestoptssignal) | [srcts/types/core-api.ts:943](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/core-api.ts#L943) |
|  `file?` | [`File`](https://developer.mozilla.org/docs/Web/API/File) | A file it sends, which R hands the request’s function in its argument `file`, and a block class’s request in the argument that its [`new_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md) names. | [`RequestOpts`](#requestopts).[`file`](#property-requestoptsfile) | [srcts/types/core-api.ts:949](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/core-api.ts#L949) |
|  `progress?` | (`note`) =\> `void` | Hears each progress note that R sends for it. | [`RequestOpts`](#requestopts).[`progress`](#property-requestoptsprogress) | [srcts/types/core-api.ts:951](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/core-api.ts#L951) |
|  `notifier?` | [`Notifier`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notifier) | Takes the notifications of each of R’s replies to it, ok or error, one for each condition of the reply, and none for a reply without conditions, as [`Notifier`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notifier) has it. A reply of error still rejects with its conditions. A plugin passes it only for a request of its own, since core cannot tell which plugin calls. | [`RequestOpts`](#requestopts).[`notifier`](#property-requestoptsnotifier) | [srcts/types/core-api.ts:960](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/core-api.ts#L960) |
|  `scope?` | `"renderer"` \| `"class"` | The scope of the request: “class” for one of the output class, as unless given, or “renderer” for one of the renderer’s own, which the host sends naming the renderer. | \- | [srcts/types/hosts.ts:228](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/types/hosts.ts#L228) |

------------------------------------------------------------------------

## RequestError

Defined in:
[srcts/mount/requests.ts:45](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/mount/requests.ts#L45)

Why a request rejects. Where R replied, the error holds the status and
the conditions of R’s reply. Where the request did not go to R, it holds
what kept the request from R, in
[`notReady`](#property-requesterrornotready) and
[`unlinked`](#property-requesterrorunlinked).

### Extends

- [`Error`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Error)

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `status` | `readonly` | `"error"` \| `"invalid"` \| `"waiting"` \| `"cancelled"` \| `"missing"` \| `null` | The status of R’s reply, or null where the request did not go to R. | [srcts/mount/requests.ts:47](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/mount/requests.ts#L47) |
|  `conditions` | `readonly` | readonly [`Condition`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#condition)\[\] | The conditions of R’s reply, none where the request did not go to R. | [srcts/mount/requests.ts:49](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/mount/requests.ts#L49) |
|  `notReady` | `readonly` | readonly `object`\[\] | Each block that the request reads and that is not ready, with its status, whatever the type of the request. The request of an output reads the block of the output, which is not ready where no result of it is in sight. | [srcts/mount/requests.ts:56](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/mount/requests.ts#L56) |
|  `unlinked` | `readonly` | readonly `string`\[\] | Each input that the request reads and that no link feeds. Only a block class’s request reads inputs, so only it fills `unlinked`. | [srcts/mount/requests.ts:71](https://github.com/BristolMyersSquibb/blockr.core/blob/621c84a30c3ec5c904563e9d2beca062e011da7a/srcts/mount/requests.ts#L71) |
