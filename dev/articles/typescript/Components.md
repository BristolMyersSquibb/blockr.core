# Components

The components that core offers modules written in React, which core
ships to packages as `@blockr/core/components`.

They are what core draws, such as the list in which a UI shows
notifications, as useNotified() of core’s React SDK gives them, the
block icon of a block class, the status dot of a block and the field
that renames in place. The entry also holds the toasts of a frontend,
createToasts(), whose queue is blockr.ui’s, and what a toast names,
concerned() and isReload(). Core’s React SDK, `@blockr/core/react`,
holds what draws nothing, so that a page whose UIs use its hooks alone
loads nothing that core draws
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-bundle>).

The guide to the React SDK, the binding and the controls says what each
component draws and what it reads
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html>).

## NotificationList()

> **NotificationList**(`__namedParameters`):
> [`ReactElement`](https://react.dev/learn/typescript)\<`unknown`,
> `string` \|
> [`JSXElementConstructor`](https://react.dev/learn/typescript)\<`any`\>\>
> \| `null`

Defined in:
[srcts/components/notifications.tsx:37](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/notifications.tsx#L37)

The list of notifications that core offers a UI, in the message style of
blockr.ui’s design system
(<https://github.com/BristolMyersSquibb/blockr.ui/blob/e14e8310481e98b156871bf96669b41cb88c8435/vignettes/articles/design-system.Rmd#L1374-L1377>).
A UI hands it the notifications as useNotified() gives them. The UI
places the list, and wraps it in what it needs, such as a live region or
a fold. - The list holds an item for each notification, in the order
given. Each item holds the notification’s severity in `data-severity`,
and its message as text. - An error takes the colour of an error,
`destructive`: its text, `destructive-text`, on a tint of the colour at
10%, with an edge of the colour at 35%. A warning takes the colour of a
warning, `warning`, in the same way, with an edge at 45%. The design
system gives a message no colour, so a message takes neutral colours:
the text around it on the quiet fill `muted`, with an edge of
`border`. - Each item is 13px, with a radius of 6px. It keeps the
message’s line breaks, and wraps a long word, such as a path. - The
caller names the list, as “Errors”. - Where no notification is given,
the list draws nothing.

### Parameters

| Parameter           | Type                                              |
|---------------------|---------------------------------------------------|
| `__namedParameters` | [`NotificationListProps`](#notificationlistprops) |

### Returns

[`ReactElement`](https://react.dev/learn/typescript)\<`unknown`,
`string` \|
[`JSXElementConstructor`](https://react.dev/learn/typescript)\<`any`\>\>
\| `null`

------------------------------------------------------------------------

## NotificationListProps

Defined in:
[srcts/components/notifications.tsx:7](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/notifications.tsx#L7)

What [NotificationList](#notificationlist) takes.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `notifications` | `readonly` | readonly [`Notification`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notification)\[\] | The notifications, in the order to show them in. | [srcts/components/notifications.tsx:9](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/notifications.tsx#L9) |
|  `aria-label?` | `readonly` | `string` | The name by which a screen reader reads the list. | [srcts/components/notifications.tsx:11](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/notifications.tsx#L11) |

------------------------------------------------------------------------

## createToasts()

> **createToasts**(`notifications`, `toasted`): [`Toasts`](#toasts)

Defined in:
[srcts/components/toasts.ts:70](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/toasts.ts#L70)

The toasts of the notifications for which `toasted` holds, the
frontend’s rule for which notifications show as toasts, as a queue that
blockr.ui’s ToastRegion draws. It follows the notifications that
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
holds, and applies the rule as one comes or goes. A rule that reads more
than the notification, such as the view that the page shows, has the
frontend call update() as what it reads changes. - A message’s toast
fades after five seconds, while a warning’s or an error’s toast stays
until the user closes it. - A toast goes as soon as core withdraws its
notification, or the rule no longer holds for it, and comes back, as the
latest toast, where the rule holds for it again. - A toast that faded or
that the user closed does not come back while its notification holds.

### Parameters

| Parameter | Type |
|----|----|
| `notifications` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)\$\$\`"notifications"\`\$\$, `"get"` \| `"subscribe"`\> |
| `toasted` | (`notification`) =\> `boolean` |

### Returns

[`Toasts`](#toasts)

------------------------------------------------------------------------

## Toasts

Defined in:
[srcts/components/toasts.ts:39](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/toasts.ts#L39)

The toasts of a frontend, which createToasts() gives.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `queue` | `readonly` | `ToastQueue`\<[`Notification`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notification)\> | The queue of the toasts, which blockr.ui’s ToastRegion draws, each holding its notification. | [srcts/components/toasts.ts:44](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/toasts.ts#L44) |
|  `update` | `readonly` | () =\> `void` | Applies the rule again to the notifications that hold, as after a change to what the rule reads, such as the view that the page shows. | [srcts/components/toasts.ts:49](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/toasts.ts#L49) |
|  `stop` | `readonly` | () =\> `void` | Stops following the notifications. | [srcts/components/toasts.ts:51](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/toasts.ts#L51) |

------------------------------------------------------------------------

## concerned()

> **concerned**(`about`, `core`, `board`): `string`

Defined in:
[srcts/components/toasts.ts:134](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/toasts.ts#L134)

What the first line of a toast names: the board object that its
notification concerns, by the name that the page shows for it, or the
board for none. A board object that core no longer knows goes by its id,
as core’s messages name an id. Beside it, a toast names the package of
the module that the notification’s source names,
`notification.source.module?.package`, where it names one.

### Parameters

| Parameter | Type |
|----|----|
| `about` | [`BoardObject`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#boardobject) \| `undefined` |
| `core` | { `options`: [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)\$\$\`"options"\`\$\$, `"registered"`\>; `plugins`: [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)\$\$\`"plugins"\`\$\$, `"appPlugins"`\>; } |
| `core.options` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)\$\$\`"options"\`\$\$, `"registered"`\> |
| `core.plugins` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)\$\$\`"plugins"\`\$\$, `"appPlugins"`\> |
| `board` | [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board) |

### Returns

`string`

------------------------------------------------------------------------

## isReload()

> **isReload**(`notification`): `boolean`

Defined in:
[srcts/components/toasts.ts:158](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/toasts.ts#L158)

Whether the notification is core’s request to reload the page, whose
toast offers a button that reloads it. Core raises it where R runs other
versions of packages than the page loaded. A module’s notification is
never one, whatever its code.

### Parameters

| Parameter | Type |
|----|----|
| `notification` | [`Notification`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notification) |

### Returns

`boolean`

------------------------------------------------------------------------

## BlockIcon()

> **BlockIcon**(`__namedParameters`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/components/block-icon.tsx:61](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/block-icon.tsx#L61)

The block icon, which core offers every plugin that draws a block or a
list of block classes, so that each draws a class’s block icon alike, as
core’s basic frontend, the dock’s cards and the DAG’s nodes do
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#the-block-icon-and-the-status-dot>).
The plugin places the block icon. - The block icon is a square in the
colour of the class’s category, with the class’s icon in that colour on
a tint of it at 18%. The class’s entry in the block registry holds the
icon as SVG markup, which R makes with bsicons, and which the block icon
draws as it is, since the registry is the app’s own. The tint is
translucent, so the square sits at 18% on whatever is under it. - It
comes in the sizes of the design system: 32px in a card’s header, 24px
in a row of a list, 20px in a compact header and 16px in a tab. The
class’s icon is half the square plus 2px, and the corners round by a
quarter of the square, as blockr.ui’s block_mark() drew them on main
(<https://github.com/BristolMyersSquibb/blockr.ui/blob/e14e8310481e98b156871bf96669b41cb88c8435/R/block-mark.R#L1-L7>). -
The colour of a category is core’s, the same under every theme and in
both modes. R writes it into the page’s head as a CSS variable, as
`--bc-color-category-input`, from the blockr option category_colors. A
category that has no variable takes the colour of uncategorized, as one
outside suggested_categories() does unless category_colors names it. - A
class that the registry lacks takes the colour of uncategorized, and no
icon. - With `tooltip`, a tooltip of blockr.ui names the class: the
entry’s name, with the package of its registry id after it as a badge,
as “head/tail block · blockr.core”, or the registry id’s own id for a
class that the registry lacks. A screen reader reads the same as the
block icon’s name. The block icon then takes the focus, as blockr.ui’s
Tooltip asks of the element that it names, so that the user reaches the
tooltip with the keyboard too. Without it, the block icon is hidden from
a screen reader, as where the class’s name shows beside it.

### Parameters

| Parameter           | Type                                |
|---------------------|-------------------------------------|
| `__namedParameters` | [`BlockIconProps`](#blockiconprops) |

### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

## BlockIconProps

Defined in:
[srcts/components/block-icon.tsx:9](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/block-icon.tsx#L9)

What [BlockIcon](#blockicon) takes.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `core` | `readonly` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi), `"blockRegistry"`\> | What the block icon reads of [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi): the block registry, which holds the class. | [srcts/components/block-icon.tsx:14](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/block-icon.tsx#L14) |
|  `registryId` | `readonly` | [`RegistryId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#registryid) | The registry id of the class, as a block’s registry_id gives it. | [srcts/components/block-icon.tsx:16](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/block-icon.tsx#L16) |
|  `size` | `readonly` | `16` \| `20` \| `24` \| `32` | The side of the block icon, in pixels. | [srcts/components/block-icon.tsx:18](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/block-icon.tsx#L18) |
|  `tooltip?` | `readonly` | `boolean` | Whether the block icon names the class in a tooltip. | [srcts/components/block-icon.tsx:20](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/block-icon.tsx#L20) |
|  `className?` | `readonly` | `string` | Classes of the plugin’s, such as those that place the block icon. | [srcts/components/block-icon.tsx:22](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/block-icon.tsx#L22) |

------------------------------------------------------------------------

## StatusDot()

> **StatusDot**(`__namedParameters`):
> [`ReactElement`](https://react.dev/learn/typescript)\<`unknown`,
> `string` \|
> [`JSXElementConstructor`](https://react.dev/learn/typescript)\<`any`\>\>
> \| `null`

Defined in:
[srcts/components/status-dot.tsx:57](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/status-dot.tsx#L57)

The status dot of a block, which core offers every plugin that draws a
block, so that each draws a block’s status alike, as core’s basic
frontend, the dock’s cards and the DAG’s nodes do
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#the-block-icon-and-the-status-dot>).
The plugin places the dot, as the dock’s card puts it on the lower right
corner of the block icon. - The dot reads the block’s status from the
scheduler, except that it reads failed while an error about the block’s
output concerns the block: R’s, of the request output, or core’s, of the
code output_unanswered. So the dot of a block whose output R could not
make reads failed, though the block’s status is ready. - A stale block
is the exception, since its errors were raised for inputs that it no
longer has. - The dot is 8px across, filled, or a ring of 1.5px for a
block that is waiting or unevaluated. So the two grey dots differ by
shape, as the two amber ones do. - It draws in the theme variable that
core maps the status onto, as ready onto success. The statuses have no
colours of their own, so an app’s theme restyles the dot through those
variables. - An edge of 2px in the colour of a card sets the dot off
from what it sits on, such as the block icon. - A tooltip of blockr.ui
says what the status means, and a screen reader reads the same as the
dot’s name. The dot takes the focus, as blockr.ui’s Tooltip asks of the
element that it names, so that the user reaches the tooltip with the
keyboard too. - The dot shows no evaluation that is running. - While the
scheduler holds no status of the block, the dot draws nothing.

### Parameters

| Parameter           | Type                                |
|---------------------|-------------------------------------|
| `__namedParameters` | [`StatusDotProps`](#statusdotprops) |

### Returns

[`ReactElement`](https://react.dev/learn/typescript)\<`unknown`,
`string` \|
[`JSXElementConstructor`](https://react.dev/learn/typescript)\<`any`\>\>
\| `null`

------------------------------------------------------------------------

## StatusDotProps

Defined in:
[srcts/components/status-dot.tsx:11](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/status-dot.tsx#L11)

What [StatusDot](#statusdot) takes.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `core` | `readonly` | `object` | What the dot reads of [CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi): the status of the block, and the notifications about it. | [srcts/components/status-dot.tsx:16](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/status-dot.tsx#L16) |
| `core.scheduler` | `readonly` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`Scheduler`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#scheduler), `"status"` \| `"subscribe"`\> | The scheduler, which holds the block’s status. | [srcts/components/status-dot.tsx:18](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/status-dot.tsx#L18) |
| `core.notifications` | `readonly` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)\$\$\`"notifications"\`\$\$, `"get"` \| `"subscribe"`\> | The notifications, of which the dot reads those about the block. | [srcts/components/status-dot.tsx:20](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/status-dot.tsx#L20) |
|  `block` | `readonly` | `string` | The block whose status the dot shows. | [srcts/components/status-dot.tsx:23](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/status-dot.tsx#L23) |
|  `className?` | `readonly` | `string` | Classes of the plugin’s, such as those that place the dot. | [srcts/components/status-dot.tsx:25](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/status-dot.tsx#L25) |

------------------------------------------------------------------------

## NameField()

> **NameField**(`__namedParameters`):
> [`ReactElement`](https://react.dev/learn/typescript)

Defined in:
[srcts/components/name-field.tsx:55](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/name-field.tsx#L55)

A field that edits a name in place, blockr.ui’s TextField, which core
offers every frontend and plugin that renames something, so that each
renames alike, as core’s basic frontend renames the board. - The field
takes the focus as it shows, with the name selected, without scrolling
the page, through React Aria’s autoFocus. React Aria takes the focus in
an effect, so the field takes it after a menu that opened it has closed,
and has freed the rest of the page, as well. - Enter, or the field
losing the focus, submits what it holds, unless it is the name that the
field showed. Escape gives up the edit. - Enter refuses an empty name,
or one of spaces alone: the field stays, and says below itself that a
name cannot be empty, until the user types a name. The field losing the
focus gives up such a name. - An Enter or an Escape that ends the
composition of an input method, as for Japanese text, ends no edit. -
Neither Enter nor Escape goes on to the elements around the field, so
that a menu or a dialog that holds it stays open, and neither does its
default. So no form that holds the field submits, and no keypress that
follows the Enter clicks the control that takes the focus back from the
field.

### Parameters

| Parameter           | Type                                |
|---------------------|-------------------------------------|
| `__namedParameters` | [`NameFieldProps`](#namefieldprops) |

### Returns

[`ReactElement`](https://react.dev/learn/typescript)

------------------------------------------------------------------------

## NameFieldProps

Defined in:
[srcts/components/name-field.tsx:9](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/name-field.tsx#L9)

What [NameField](#namefield) takes.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label` | `readonly` | `string` | What the field edits, which names it for a screen reader, as “Board name”. | [srcts/components/name-field.tsx:11](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/name-field.tsx#L11) |
|  `name` | `readonly` | `string` | The name that the field holds as it shows. | [srcts/components/name-field.tsx:13](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/name-field.tsx#L13) |
|  `className?` | `readonly` | `string` | Classes of the field in place of its own, which make it at least 10rem wide. The field keeps the look of blockr.ui’s text field. | [srcts/components/name-field.tsx:18](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/name-field.tsx#L18) |
|  `onSubmit` | `readonly` | (`name`) =\> `void` | Called with the new name, trimmed, where the edit ends with a name that is neither empty nor the name that the field showed. | [srcts/components/name-field.tsx:23](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/name-field.tsx#L23) |
|  `onDone` | `readonly` | (`keyboard`) =\> `void` | Called once as the edit ends, whether or not the field submitted, with whether the keyboard ended it, by Enter or Escape, rather than the field losing the focus. Where the keyboard ended it, the caller gives the focus back to the control that opened the field, since the focus would otherwise fall to the page’s body as the field goes. | [srcts/components/name-field.tsx:32](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/components/name-field.tsx#L32) |
