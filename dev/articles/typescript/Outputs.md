# Outputs

The outputs of core’s output classes, what a renderer of them exports
and gets, and the fixtures that renderers are tested on.

Import them from `@blockr/core`.

## Output classes

### BlockOutput

Defined in:
[srcts/types/outputs.ts:11](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L11)

What every output holds, whatever its class.

#### Extended by

- [`PlotOutput`](#plotoutput)
- [`TableOutput`](#tableoutput)
- [`TextOutput`](#textoutput)

#### Properties

| Property | Type | Description | Defined in |
|----|----|----|----|
|  `renderer` | `object` | The renderer that draws the output, which R adds to every output it sends, as the method of the output’s class gives it in R, so that the client loads the renderer the first time that an output names it. | [srcts/types/outputs.ts:17](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L17) |
| `renderer.package` | `string` \| `null` | The renderer’s package, or null for one whose module an app script serves. | [srcts/types/outputs.ts:22](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L22) |
| `renderer.id` | `string` | The renderer’s id within its package, its name, which a request of its own names. | [srcts/types/outputs.ts:27](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L27) |
| `renderer.module` | `string` | Where R serves the renderer’s module. | [srcts/types/outputs.ts:29](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L29) |
| `renderer.css?` | `string` | Where R serves the stylesheet beside the module, where it has one. | [srcts/types/outputs.ts:31](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L31) |

------------------------------------------------------------------------

### OutputRenderer

> **OutputRenderer** = [`BlockOutput`](#blockoutput)\[`"renderer"`\]

Defined in:
[srcts/types/outputs.ts:36](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L36)

The renderer of an output, as R sends it in the output.

------------------------------------------------------------------------

### TableOutput

Defined in:
[srcts/types/outputs.ts:44](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L44)

A table output: a table’s columns, the rows of one page, the total row
count, and which page it shows of how many rows. Its family reads the
board option n_rows, the rows of a page, by which R pages the table, so
that no renderer of table outputs reads it.

#### Extends

- [`BlockOutput`](#blockoutput)

#### Properties

| Property | Type | Description | Inherited from | Defined in |
|----|----|----|----|----|
|  `renderer` | `object` | The renderer that draws the output, which R adds to every output it sends, as the method of the output’s class gives it in R, so that the client loads the renderer the first time that an output names it. | [`BlockOutput`](#blockoutput).[`renderer`](#property-blockoutputrenderer) | [srcts/types/outputs.ts:17](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L17) |
| `renderer.package` | `string` \| `null` | The renderer’s package, or null for one whose module an app script serves. | \- | [srcts/types/outputs.ts:22](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L22) |
| `renderer.id` | `string` | The renderer’s id within its package, its name, which a request of its own names. | \- | [srcts/types/outputs.ts:27](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L27) |
| `renderer.module` | `string` | Where R serves the renderer’s module. | \- | [srcts/types/outputs.ts:29](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L29) |
| `renderer.css?` | `string` | Where R serves the stylesheet beside the module, where it has one. | \- | [srcts/types/outputs.ts:31](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L31) |
|  `columns` | [`TableColumn`](#tablecolumn)\[\] | The table’s columns, in R’s order, so that names such as “2019” and duplicates keep their places. | \- | [srcts/types/outputs.ts:49](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L49) |
|  `rows` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\[\]\[\] | One page of rows, each in the order of columns. A cell holds the value as JSON has it, a factor’s label, the text R formats another class of value with, and for a list-column the summary of the cell, such as “” or “\<data.frame\> \[3 × 2\]”. | \- | [srcts/types/outputs.ts:56](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L56) |
|  `total` | `number` \| `null` | The total row count, or null where it is unknown, as for a lazy table, whose count would run its whole query. The renderer then shows no page count, and a page with fewer rows than a page holds is the last. | \- | [srcts/types/outputs.ts:62](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L62) |
|  `page` | `number` | The page that [`rows`](#property-tableoutputrows) holds, from 1, by which a renderer draws its pager. | \- | [srcts/types/outputs.ts:66](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L66) |
|  `page_size` | `number` | How many rows a page holds, by which a renderer draws its pager. | \- | [srcts/types/outputs.ts:68](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L68) |

------------------------------------------------------------------------

### TableColumn

Defined in:
[srcts/types/outputs.ts:72](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L72)

A column of a table output.

#### Properties

| Property | Type | Description | Defined in |
|----|----|----|----|
|  `name` | `string` | The column’s name. | [srcts/types/outputs.ts:74](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L74) |
|  `class` | `string` | The column’s first class in R, such as “numeric”, “factor” or “list”. | [srcts/types/outputs.ts:76](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L76) |

------------------------------------------------------------------------

### TableParams

Defined in:
[srcts/types/outputs.ts:82](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L82)

The parameters that a renderer of table outputs keeps and the coercion
reads.

#### Properties

| Property | Type | Description | Defined in |
|----|----|----|----|
|  `page?` | `number` | The page to show, 1 unless the renderer pages. | [srcts/types/outputs.ts:84](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L84) |
|  `page_size?` | `number` | The rows of a page, n_rows unless the renderer sets one. | [srcts/types/outputs.ts:86](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L86) |
|  `sort?` | `object` | The column by which R sorts the rows, unsorted unless given. | [srcts/types/outputs.ts:88](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L88) |
| `sort.column` | `string` | The column’s name. | [srcts/types/outputs.ts:90](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L90) |
| `sort.desc?` | `boolean` | Whether the rows go from the largest value, false unless given. | [srcts/types/outputs.ts:92](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L92) |

------------------------------------------------------------------------

### TextOutput

Defined in:
[srcts/types/outputs.ts:100](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L100)

A text output: a result as print() shows it, at R’s own width, which the
renderer scrolls.

#### Extends

- [`BlockOutput`](#blockoutput)

#### Properties

| Property | Type | Description | Inherited from | Defined in |
|----|----|----|----|----|
|  `renderer` | `object` | The renderer that draws the output, which R adds to every output it sends, as the method of the output’s class gives it in R, so that the client loads the renderer the first time that an output names it. | [`BlockOutput`](#blockoutput).[`renderer`](#property-blockoutputrenderer) | [srcts/types/outputs.ts:17](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L17) |
| `renderer.package` | `string` \| `null` | The renderer’s package, or null for one whose module an app script serves. | \- | [srcts/types/outputs.ts:22](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L22) |
| `renderer.id` | `string` | The renderer’s id within its package, its name, which a request of its own names. | \- | [srcts/types/outputs.ts:27](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L27) |
| `renderer.module` | `string` | Where R serves the renderer’s module. | \- | [srcts/types/outputs.ts:29](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L29) |
| `renderer.css?` | `string` | Where R serves the stylesheet beside the module, where it has one. | \- | [srcts/types/outputs.ts:31](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L31) |
|  `text` | `string` | The text that print() shows. | \- | [srcts/types/outputs.ts:102](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L102) |

------------------------------------------------------------------------

### PlotOutput

Defined in:
[srcts/types/outputs.ts:106](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L106)

A plot output, whose PNG travels as the output’s binary body.

#### Extends

- [`BlockOutput`](#blockoutput)

#### Properties

| Property | Type | Description | Inherited from | Defined in |
|----|----|----|----|----|
|  `renderer` | `object` | The renderer that draws the output, which R adds to every output it sends, as the method of the output’s class gives it in R, so that the client loads the renderer the first time that an output names it. | [`BlockOutput`](#blockoutput).[`renderer`](#property-blockoutputrenderer) | [srcts/types/outputs.ts:17](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L17) |
| `renderer.package` | `string` \| `null` | The renderer’s package, or null for one whose module an app script serves. | \- | [srcts/types/outputs.ts:22](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L22) |
| `renderer.id` | `string` | The renderer’s id within its package, its name, which a request of its own names. | \- | [srcts/types/outputs.ts:27](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L27) |
| `renderer.module` | `string` | Where R serves the renderer’s module. | \- | [srcts/types/outputs.ts:29](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L29) |
| `renderer.css?` | `string` | Where R serves the stylesheet beside the module, where it has one. | \- | [srcts/types/outputs.ts:31](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L31) |
|  `width` | `number` | The width it was drawn at, from the output’s info, in CSS pixels. | \- | [srcts/types/outputs.ts:108](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L108) |
|  `height` | `number` | The height it was drawn at, from the output’s info, in CSS pixels. | \- | [srcts/types/outputs.ts:110](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L110) |

## Renderers

### OutputModule

Defined in:
[srcts/types/hosts.ts:76](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L76)

What a renderer exports as its default, as
[`BlockModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockmodule)
has it for the UI module of a block class. The guide Mounting modules
follows when core mounts a renderer within the mount of a block’s output
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html>).

#### Methods

##### render()

> **render**(`args`):
> [`Rendered`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#rendered)

Defined in:
[srcts/types/hosts.ts:81](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L81)

Draws the output that the host holds in `el`, and returns its cleanup,
at once or once it resolves.

###### Parameters

| Parameter | Type |
|----|----|
| `args` | { `el`: [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement); `host`: [`OutputHost`](#outputhost); `signal`: [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal); } |
| `args.el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `args.host` | [`OutputHost`](#outputhost) |
| `args.signal` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) |

###### Returns

[`Rendered`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#rendered)

------------------------------------------------------------------------

### OutputHost

Defined in:
[srcts/types/hosts.ts:291](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L291)

What core gives a renderer: what concerns the output of one block, and
the
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
of its board as [`core`](#property-outputhostcore), as
[`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost)
has it for the UI module of a block class. The guide Core API and the
hosts follows what each host gives
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html>).

#### Extended by

- [`StubOutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#stuboutputhost-2)

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `block` | `readonly` | `string` | The id of the block whose output it holds. | [srcts/types/hosts.ts:293](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L293) |
|  `log` | `readonly` | [`Log`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#log) | A log whose lines name the package of the renderer. | [srcts/types/hosts.ts:366](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L366) |
|  `core` | `readonly` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) | The [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) of the board that the host was made on, as frontends and plugins get it, for what the renderer reads or does beyond the output it draws. | [srcts/types/hosts.ts:372](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L372) |

#### Methods

##### output()

> **output**():
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

Defined in:
[srcts/types/hosts.ts:298](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L298)

The output it holds, which its block class’s coercion made from the
block’s result.

###### Returns

[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

##### body()

> **body**(): [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
> \| `null`

Defined in:
[srcts/types/hosts.ts:300](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L300)

The binary body it came with, if any, such as a plot’s PNG.

###### Returns

[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) \| `null`

##### params()

> **params**():
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

Defined in:
[srcts/types/hosts.ts:305](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L305)

The parameters that the output it holds was made with, such as a table’s
page and sort.

###### Returns

[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

##### option()

> **option**(`id`):
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

Defined in:
[srcts/types/hosts.ts:312](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L312)

The value of a board option that the output family of its block’s class
names for its outputs, as the output it holds was asked with. It throws
for any other id, a misspelled one included, naming the block’s class,
the renderer and the id.

###### Parameters

| Parameter | Type |
|----|----|
| `id` | [`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid) |

###### Returns

[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)

##### id()

> **id**\<`P`\>(`pkg`, `id`):
> [`Id`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#id)\<`P`\>

Defined in:
[srcts/types/hosts.ts:318](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L318)

The id of what a package defines, as
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
id() gives it, for the renderer’s calls that take one, as
`option(host.id("blockr.core", "n_rows"))`.

###### Type Parameters

| Type Parameter                    |
|-----------------------------------|
|  `P` *extends* `string` \| `null` |

###### Parameters

| Parameter | Type     |
|-----------|----------|
| `pkg`     | `P`      |
| `id`      | `string` |

###### Returns

[`Id`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#id)\<`P`\>

##### loading()

> **loading**(): `boolean`

Defined in:
[srcts/types/hosts.ts:320](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L320)

Whether core is asking R for a newer output.

###### Returns

`boolean`

##### error()

> **error**():
> [`Condition`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#condition)
> \|
> [`CoreFailure`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#corefailure)
> \| `null`

Defined in:
[srcts/types/hosts.ts:327](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L327)

Why the latest ask failed, while output() keeps what it held: R’s
condition where R’s error reply holds one, and core’s failure otherwise.
Core raises it as a notification about the block too, which the frontend
places, so a renderer need not show it.

###### Returns

[`Condition`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#condition)
\|
[`CoreFailure`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#corefailure)
\| `null`

##### on()

> **on**(`event`, `fn`): () =\> `void`

Defined in:
[srcts/types/hosts.ts:334](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L334)

Calls `fn` whenever what the host gives changes: the output, its body
and its parameters, whether core is asking R for a newer output, or why
the latest ask failed, as “output” announces, until the function that it
returns runs.

###### Parameters

| Parameter | Type          |
|-----------|---------------|
| `event`   | `"output"`    |
| `fn`      | () =\> `void` |

###### Returns

() =\> `void`

##### setParams()

> **setParams**(`params`): `void`

Defined in:
[srcts/types/hosts.ts:339](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L339)

Asks R for an output made with these, which params() returns once it
arrives.

###### Parameters

| Parameter | Type |
|----|----|
| `params` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

###### Returns

`void`

##### request()

> **request**\<`T`\>(`name`, `args?`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
> \| `T`\>

Defined in:
[srcts/types/hosts.ts:348](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L348)

A request of its output class, or with the scope “renderer” one of the
renderer’s own, which R runs with the result that the output was made
from. The host holds it while the block reads stale or unevaluated,
sends it for the output of the block’s current revision once core holds
that output, and rejects it at once where the block reads failed,
invalid or waiting, with the block’s status.

###### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `T` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

###### Parameters

| Parameter | Type |
|----|----|
| `name` | `string` |
| `args?` | [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\> |
| `opts?` | [`OutputRequestOpts`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Requests.html#outputrequestopts) |

###### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
\| `T`\>

##### emit()

> **emit**(`name`, `payload`): `void`

Defined in:
[srcts/types/hosts.ts:357](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L357)

Reports what the user did on the output, such as a selection, for a
plugin to act on.

###### Parameters

| Parameter | Type |
|----|----|
| `name` | `string` |
| `payload` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

###### Returns

`void`

##### notify()

> **notify**(`notification`): () =\> `void`

Defined in:
[srcts/types/hosts.ts:364](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/hosts.ts#L364)

Raises a notification of the renderer’s, which comes from the block,
naming the renderer, concerns the block unless it names another board
object, and holds until the function that it returns runs or the
renderer is unmounted.

###### Parameters

| Parameter | Type |
|----|----|
| `notification` | [`Raised`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#raised) |

###### Returns

() =\> `void`

------------------------------------------------------------------------

### OutputInfo

Defined in:
[srcts/protocol/messages.ts:399](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/protocol/messages.ts#L399)

What the client measured for the output’s element: its size in CSS
pixels, pixel ratio, colours and font.

#### Properties

| Property | Type | Description | Defined in |
|----|----|----|----|
|  `width` | `number` | The element’s width, in CSS pixels. | [srcts/protocol/messages.ts:401](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/protocol/messages.ts#L401) |
|  `height` | `number` | The element’s height, in CSS pixels. | [srcts/protocol/messages.ts:403](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/protocol/messages.ts#L403) |
|  `pixel_ratio` | `number` | The display’s pixel ratio, as the browser’s devicePixelRatio gives it. | [srcts/protocol/messages.ts:405](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/protocol/messages.ts#L405) |
|  `bg` | `string` | The colour of the element’s background, as a hex colour, such as “#ffffff”. | [srcts/protocol/messages.ts:409](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/protocol/messages.ts#L409) |
|  `fg` | `string` | The colour of the element’s text, as a hex colour. | [srcts/protocol/messages.ts:411](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/protocol/messages.ts#L411) |
|  `accent` | `string` | The brand colour of the page’s theme, as a hex colour. | [srcts/protocol/messages.ts:413](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/protocol/messages.ts#L413) |
|  `font` | `string` | The element’s font, as CSS’s font-family gives it. | [srcts/protocol/messages.ts:415](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/protocol/messages.ts#L415) |

------------------------------------------------------------------------

### OutputEvents

Defined in:
[srcts/types/core-api.ts:1001](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L1001)

What renderers report that the user did, such as a selection, for
plugins to act on.

#### Methods

##### subscribe()

> **subscribe**(`fn`): () =\> `void`

Defined in:
[srcts/types/core-api.ts:1003](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L1003)

Calls `fn` with each event that a renderer emits.

###### Parameters

| Parameter | Type                 |
|-----------|----------------------|
| `fn`      | (`event`) =\> `void` |

###### Returns

() =\> `void`

## Fixtures

### OutputFixtures

Defined in:
[srcts/types/outputs.ts:117](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L117)

The sample outputs of an output class, which every renderer of the class
is tested on. R writes them, as core’s are in inst/outputs/fixtures.

#### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `T` *extends* [`BlockOutput`](#blockoutput) | [`BlockOutput`](#blockoutput) |

#### Properties

| Property | Type | Description | Defined in |
|----|----|----|----|
|  `description` | `string` | What the sample outputs show. | [srcts/types/outputs.ts:119](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L119) |
|  `outputs` | [`OutputFixture`](#outputfixture)\<`T`\>\[\] | The sample outputs. | [srcts/types/outputs.ts:121](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L121) |

------------------------------------------------------------------------

### OutputFixture

Defined in:
[srcts/types/outputs.ts:125](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L125)

One sample output of an output class, with what it was asked with.

#### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `T` *extends* [`BlockOutput`](#blockoutput) | [`BlockOutput`](#blockoutput) |

#### Properties

| Property | Type | Description | Defined in |
|----|----|----|----|
|  `description` | `string` | What the sample output shows. | [srcts/types/outputs.ts:127](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L127) |
|  `options` | [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | The values of the board options that the output was asked with, by the package of each board option and then by its id. | [srcts/types/outputs.ts:132](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L132) |
|  `params` | [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\> | The parameters that the output was asked with. | [srcts/types/outputs.ts:134](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L134) |
|  `output` | `T` | The output. | [srcts/types/outputs.ts:136](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L136) |
|  `body?` | `object` | The output’s binary body, where it has one, as a reply announces it. | [srcts/types/outputs.ts:138](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L138) |
| `body.type` | `string` | The body’s MIME type, as “image/png”. | [srcts/types/outputs.ts:140](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L140) |
| `body.name?` | `string` | The file name of a body that the user downloads. | [srcts/types/outputs.ts:142](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L142) |
|  `body_file?` | `string` | The file beside the fixture that holds the bytes of the output’s body. | [srcts/types/outputs.ts:145](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/outputs.ts#L145) |
