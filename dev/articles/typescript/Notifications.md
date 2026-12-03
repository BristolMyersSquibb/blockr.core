# Notifications

The messages, warnings and errors that the user should see, and who
raised each.

## Notifications

### Notification

Defined in:
[srcts/types/core-api.ts:479](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L479)

A message, warning or error that the user should see, whoever raised it.
It says who raised it and what it concerns apart, so that a frontend
places it by either as it chooses: on the card of the block it concerns,
next to the plugin that raised it, or as a toast whatever it concerns.
The browser has a global of the same name, for desktop notifications,
whose constructor a module that imports this type still calls as
`new Notification()`, since the type has no value.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `id` | `readonly` | `string` | The same while it holds, so that a frontend knows which it has shown. | [srcts/types/core-api.ts:481](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L481) |
|  `severity` | `readonly` | [`Severity`](#severity) | How serious it is. | [srcts/types/core-api.ts:483](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L483) |
|  `message` | `readonly` | `string` | What the user reads. | [srcts/types/core-api.ts:485](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L485) |
|  `source` | `readonly` | [`NotificationSource`](#notificationsource) | Who raised it. | [srcts/types/core-api.ts:487](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L487) |
|  `about?` | `readonly` | [`BoardObject`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#boardobject) | The board object that it concerns, or none for the board as a whole. | [srcts/types/core-api.ts:489](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L489) |

------------------------------------------------------------------------

### Raised

Defined in:
[srcts/types/core-api.ts:713](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L713)

What a package’s module gives to raise a notification, from which core
makes the notification, naming who raised it.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `severity` | `readonly` | [`Severity`](#severity) | How serious it is. | [srcts/types/core-api.ts:715](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L715) |
|  `message` | `readonly` | `string` | What the user reads. | [srcts/types/core-api.ts:717](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L717) |
|  `code` | `readonly` | `string` | The package’s own code for what it is of, as “render_failed”, by which a frontend that knows the package draws it. | [srcts/types/core-api.ts:722](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L722) |
|  `about?` | `readonly` | [`BoardObject`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#boardobject) \| `null` | The board object that it concerns: the one whose module raises it unless given, or null for the board as a whole. | [srcts/types/core-api.ts:727](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L727) |

------------------------------------------------------------------------

### Severity

> **Severity** = `"message"` \| `"warning"` \| `"error"`

Defined in:
[srcts/types/core-api.ts:493](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L493)

How serious a notification is: a message, a warning or an error.

------------------------------------------------------------------------

### Notifier

> **Notifier** = (`notifications`) =\> `void`

Defined in:
[srcts/types/core-api.ts:924](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L924)

Takes the notifications that a call would raise, for a caller that shows
the user why the call failed itself, or hands that on, as the assistant
hands it to the model, so that the user is told once
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#taking-a-calls-notifications>).
A caller passes it in the options of a request, of an edit through the
store or the command registry, of the store’s open() or read(), or of a
host’s submit(). Core then raises none of those notifications, and
leaves those that earlier calls raised as they are, since another caller
may have made those calls. Core hands it the notifications of each reply
to a request, and the notification of a refused edit or board before the
call rejects or throws, which it still does. It hands it the
notification of what the store’s read() left out of a board before
read() resolves. Core logs what a notifier throws, and the call ends as
it would have.

#### Parameters

| Parameter       | Type                                         |
|-----------------|----------------------------------------------|
| `notifications` | readonly [`Notification`](#notification)\[\] |

#### Returns

`void`

## Sources

### NotificationSource

> **NotificationSource** = [`RSource`](#rsource) \|
> [`CoreSource`](#coresource) \| [`ModuleSource`](#modulesource)

Defined in:
[srcts/types/core-api.ts:527](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L527)

Who raised a notification: R, core or a package’s module in the client.
Each kind names the package’s module behind the notification in
`module`, where a module is behind it, so that a frontend reads which
module a notification is of in one way, whoever raised it.

------------------------------------------------------------------------

### RSource

Defined in:
[srcts/types/core-api.ts:571](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L571)

R, in a condition of its reply to what core asked of it for the board
object that the notification concerns.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `kind` | `readonly` | `"r"` | That R raised it. | [srcts/types/core-api.ts:573](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L573) |
|  `class` | `readonly` | readonly `string`\[\] | The condition’s class vector, as \[“simpleWarning”, “warning”, “condition”\]. | [srcts/types/core-api.ts:577](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L577) |
|  `request` | `readonly` | [`RRequest`](#rrequest) | What core asked of R. | [srcts/types/core-api.ts:579](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L579) |
|  `module?` | `readonly` | [`SourceModule`](#sourcemodule) | The module that made the request, for a request: - Of a block class, the block’s UI module. - Of an output class or of a renderer, the renderer of the block’s output. - Of a board option, the board option’s own module or the renderer that draws it. - Of a plugin, the plugin class’s module. An evaluation and an output have none, since core asks R for them. | [srcts/types/core-api.ts:589](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L589) |

------------------------------------------------------------------------

### RRequest

> **RRequest** = { `type`: `"evaluate"`; `phase?`:
> [`EvaluatePhase`](#evaluatephase); } \| { `type`: `"output"`; } \| {
> `type`: `"block_class"` \| `"output_class"` \| `"renderer"` \|
> `"option"` \| `"plugin"`; `name`: `string`; }

Defined in:
[srcts/types/core-api.ts:597](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L597)

What core asked of R: a block’s evaluation or its output, or a request,
by its type and name. The module of the source names the renderer of a
renderer’s own request.

#### Union Members

##### Type Literal

{ `type`: `"evaluate"`; `phase?`: [`EvaluatePhase`](#evaluatephase); }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `type` | `"evaluate"` | A block’s evaluation. | [srcts/types/core-api.ts:600](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L600) |
| `phase?` | [`EvaluatePhase`](#evaluatephase) | The phase that raised the condition, which a condition that R raises itself lacks, as for an evaluation that a lock refuses. | [srcts/types/core-api.ts:605](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L605) |

------------------------------------------------------------------------

##### Type Literal

{ `type`: `"output"`; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `type` | `"output"` | A block’s output. | [srcts/types/core-api.ts:609](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L609) |

------------------------------------------------------------------------

##### Type Literal

{ `type`: `"block_class"` \| `"output_class"` \| `"renderer"` \|
`"option"` \| `"plugin"`; `name`: `string`; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `type` | `"block_class"` \| `"output_class"` \| `"renderer"` \| `"option"` \| `"plugin"` | A request of a block class, of an output class, of a renderer, of a board option or of a plugin. | [srcts/types/core-api.ts:616](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L616) |
| `name` | `string` | The request’s name. | [srcts/types/core-api.ts:618](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L618) |

------------------------------------------------------------------------

### EvaluatePhase

> **EvaluatePhase** =
> [`Extract`](https://www.typescriptlang.org/docs/handbook/utility-types.html#extracttype-union)\<[`Phase`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#phase),
> `"expr"` \| `"inputs"` \| `"block_eval"` \| `"result_summary"`\>

Defined in:
[srcts/types/core-api.ts:625](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L625)

The phases of a block’s evaluation, of which R names one in each
condition it raises there.

------------------------------------------------------------------------

### CoreSource

Defined in:
[srcts/types/core-api.ts:631](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L631)

Core, where it fails at something that the user asked for or that the
board needs.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `kind` | `readonly` | `"core"` | That core raised it. | [srcts/types/core-api.ts:633](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L633) |
|  `code` | `readonly` | [`CoreCode`](#corecode) | What it is of. | [srcts/types/core-api.ts:635](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L635) |
|  `module?` | `readonly` | [`SourceModule`](#sourcemodule) | The module whose code failed, where a module’s code failed: - A module that cannot load or draw. - The board option’s own module, whose default failed or does not fit its schema, or whose onChange() threw. - The plugin class’s module, whose start threw, or the run of whose board action failed. - The storage plugin’s module, whose load() failed or named a board that does not open. | [srcts/types/core-api.ts:646](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L646) |

------------------------------------------------------------------------

### CoreCode

> **CoreCode** = `"module_failed"` \| `"board_option_failed"` \|
> `"on_change_failed"` \| `"plugin_start_failed"` \|
> `"board_open_failed"` \| `"board_edit_failed"` \|
> `"board_action_failed"` \| `"board_objects_dropped"` \|
> `"page_reload_needed"` \| `"evaluation_unsent"` \|
> `"output_unanswered"` \| `"copy_failed"`

Defined in:
[srcts/types/core-api.ts:650](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L650)

What core’s own notification is of.

------------------------------------------------------------------------

### CoreFailure

Defined in:
[srcts/types/core-api.ts:686](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L686)

Why core could not get or draw a block’s output where R gave no error,
as the output host’s error() gives it in place of R’s condition. Its
code is that of the notification that core raises for the same failure:
output_unanswered for an ask that got no reply or an error reply that
holds no error, and board_option_failed where a board option of the
block’s outputs does not go onto the board.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `kind` | `readonly` | `"core"` | That core failed, where R gave no error. | [srcts/types/core-api.ts:688](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L688) |
|  `code` | `readonly` | `"board_option_failed"` \| `"output_unanswered"` | What it is of. | [srcts/types/core-api.ts:690](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L690) |
|  `message` | `readonly` | `string` | What the notification of the same failure says. | [srcts/types/core-api.ts:692](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L692) |

------------------------------------------------------------------------

### ModuleSource

Defined in:
[srcts/types/core-api.ts:700](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L700)

A package’s module in the client: a plugin class’s, one that core mounts
for a block or a board option, its UI module or a renderer, or a board
option’s, whose onChange() raises it.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `kind` | `readonly` | `"module"` | That a package’s module raised it. | [srcts/types/core-api.ts:702](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L702) |
|  `module` | `readonly` | [`SourceModule`](#sourcemodule) | The module that raised it. | [srcts/types/core-api.ts:704](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L704) |
|  `code` | `readonly` | `string` | The package’s own code for what it is of, as “render_failed”. | [srcts/types/core-api.ts:706](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L706) |

------------------------------------------------------------------------

### SourceModule

Defined in:
[srcts/types/core-api.ts:536](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L536)

A package’s module in the client, as a notification’s source names it: a
plugin class’s module, or one that core mounts for a block or a board
option. A block has two modules, the UI module of its class and the
renderer of its output. A board option has two as well: its own module,
and the renderer that the app may name to draw its value in place of its
UI.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `object` | `readonly` | { `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); } \| { `block`: `string`; } \| { `option`: [`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid); } | The board object whose module it is: a plugin, a block or a board option. | [srcts/types/core-api.ts:540](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L540) |
|  `renderer?` | `readonly` | [`RendererId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#rendererid) | The renderer, by its id, where the module is the renderer of the block’s output or the renderer that draws the board option. A module without it is the block’s UI module, the board option’s own module or the plugin class’s module. | [srcts/types/core-api.ts:559](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L559) |
|  `package?` | `readonly` | `string` | The module’s package, where core knows it, which it does but for a block class defined outside a package. | [srcts/types/core-api.ts:564](https://github.com/BristolMyersSquibb/blockr.core/blob/b218d015c88ba81c490fccdf455b14037f8e8533/srcts/types/core-api.ts#L564) |
