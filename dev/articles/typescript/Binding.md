# Binding

The binding of a control to one value, which core ships to packages as
`@blockr/core/binding`, and the requests that follow what they read.

A binding ties a control to a block’s state arg, a board option’s value
or a value that a function reads from a block’s state, needing neither
the DOM nor React.

The guide to the React SDK, the binding and the controls follows a
binding from what the user types to the submit
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html>).

## bind()

### Call Signature

> **bind**\<`S`\>(`host`, `key`, `show`, `options?`):
> [`Binding`](#binding)

Defined in:
[srcts/binding/binding.ts:187](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L187)

Binds a control to the value under the key, calling `show` with the
value now and whenever it changes, but while the user is typing in the
control.

#### Type Parameters

| Type Parameter |
|----|
|  `S` *extends* [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> |

#### Parameters

| Parameter | Type |
|----|----|
| `host` | [`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost)\<`S`\> |
| `key` | [`Extract`](https://www.typescriptlang.org/docs/handbook/utility-types.html#extracttype-union)\<keyof `S`, `string`\> |
| `show` | [`Show`](#show) |
| `options?` | [`BindOptions`](#bindoptions) |

#### Returns

[`Binding`](#binding)

### Call Signature

> **bind**\<`S`\>(`host`, `read`, `change`, `show`, `options?`):
> [`Binding`](#binding)

Defined in:
[srcts/binding/binding.ts:202](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L202)

Binds a control to the value that `read` reads from the block’s state,
such as the join that two state args make, or one condition of a list.
The binding calls `change` only as it submits a value, with the state as
the host holds it then, for the change of the state that it submits,
such as both state args of the join, or the list with that condition
replaced.

#### Type Parameters

| Type Parameter |
|----|
|  `S` *extends* [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> |

#### Parameters

| Parameter | Type |
|----|----|
| `host` | [`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost)\<`S`\> |
| `read` | [`Read`](#read)\<`S`\> |
| `change` | [`Change`](#change)\<`S`\> |
| `show` | [`Show`](#show) |
| `options?` | [`BindOptions`](#bindoptions) |

#### Returns

[`Binding`](#binding)

### Call Signature

> **bind**\<`V`\>(`host`, `key`, `show`, `options?`):
> [`Binding`](#binding)

Defined in:
[srcts/binding/binding.ts:213](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L213)

A board option’s host holds one value, under the board option’s id, as
the host gives it in `option`.

#### Type Parameters

| Type Parameter |
|----|
|  `V` *extends* [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

#### Parameters

| Parameter | Type |
|----|----|
| `host` | [`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost)\<`V`\> |
| `key` | [`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid) |
| `show` | [`Show`](#show) |
| `options?` | [`BindOptions`](#bindoptions) |

#### Returns

[`Binding`](#binding)

------------------------------------------------------------------------

## BindOptions

Defined in:
[srcts/binding/binding.ts:101](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L101)

What bind() takes beside the host, the value that it binds and `show`.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `settled?` | `readonly` | (`error`) =\> `void` | Hears how each submit ended: null where the host took it, and otherwise what refused it, or what the second of two functions threw. | [srcts/binding/binding.ts:106](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L106) |
|  `notifier?` | `readonly` | [`Notifier`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notifier) | Takes the notification of each submit that the host refuses, which core then does not raise, for a control that shows why itself, through `settled`. The binding passes it to the host’s submit(). Given one, the binding raises no notification either where the second of two functions fails to build a change. | [srcts/binding/binding.ts:114](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L114) |

------------------------------------------------------------------------

## Binding

Defined in:
[srcts/binding/binding.ts:61](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L61)

The binding of a control to one value that the host holds: a state arg
of a block, by its name, the value of a board option, by the board
option’s id, or a value that a function reads from a block’s state, for
a control that sets several state args or edits part of one, such as the
join that two state args make, or one condition of a list. It needs
neither the DOM nor React, so that any widget meets the contract of a
block’s UI once it is bound
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract>),
whether core’s React inputs, a module’s own or blockr.ui’s: - A binding
shows the value as the host holds it, and shows it again whenever it
changes, since undo, the assistant and plugins change it too, but not
while the user is typing in the control. - A binding submits only when
the user acts, never to fill in a value once data arrives. A pick, such
as in a select, it submits at once, and so it unsets a state arg that
the user clears. Typing, which changes the control with every keystroke,
it submits once the user pauses, presses Enter or leaves the control, so
that a burst of typing is one edit and one undo step, and typing still
pending as the binding ends it submits then. That suits a control whose
text is the start of what the user means while the user types, such as a
text field. A control whose value passes through wrong values as the
user types, as a number passes through 15 on the way to 150, hands the
binding nothing until the user ends the edit by pressing Enter or
leaving the control, so that no pause submits a wrong value. Such a
control drops an edit that the user has not ended as its binding ends. -
A binding builds each change that it submits from the state as the host
holds it then, after the pause for typing too, so that a control that
edits part of a state arg, such as one condition of a list, keeps an
edit made in the meantime, such as a condition that the assistant added.
It submits nothing that the host holds already. - Where the host refuses
a submit, core tells the user why through a notification about the block
or the board option, unless the binding passes the host a notifier, as
one does for a control that shows why itself, as core’s inputs do below
themselves. Where the second of two functions fails to build a change,
which no host then sees, the binding tells the user why itself in the
same way, and logs what the function threw.

### Methods

#### get()

> **get**():
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
> \| `undefined`

Defined in:
[srcts/binding/binding.ts:63](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L63)

The value as the host holds it now.

##### Returns

[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
\| `undefined`

#### commit()

> **commit**(`value`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

Defined in:
[srcts/binding/binding.ts:71](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L71)

Submits a value that the user picked, at once, unless the host holds it
already, and resolves with whether the host took it. Where the host
refused it, the control is shown the value the host holds again.

##### Parameters

| Parameter | Type |
|----|----|
| `value` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

#### unset()

> **unset**():
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

Defined in:
[srcts/binding/binding.ts:80](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L80)

Unsets the state arg, as the user clears an arg without a default, at
once, unless the host holds no value under it already, and resolves with
whether the host took it, as commit() does. A binding made with two
functions submits the change that the second builds from undefined. A
board option always holds a value, so that of a board option refuses.

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

#### type()

> **type**(`value`): `void`

Defined in:
[srcts/binding/binding.ts:87](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L87)

Takes what the user typed, which it submits once the user pauses, unless
the user types on. Until then, the control is shown nothing the host
announces. Given undefined, as for a number out of range, it submits
nothing.

##### Parameters

| Parameter | Type |
|----|----|
| `value` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) \| `undefined` |

##### Returns

`void`

#### flush()

> **flush**(): `void`

Defined in:
[srcts/binding/binding.ts:92](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L92)

Submits what the user typed at once, as on Enter or as the user leaves
the control.

##### Returns

`void`

#### release()

> **release**(): `void`

Defined in:
[srcts/binding/binding.ts:97](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L97)

Submits what the user typed, and stops following the host, as the
control goes.

##### Returns

`void`

------------------------------------------------------------------------

## Read

> **Read**\<`S`\> = (`state`) =\>
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
> \| `undefined`

Defined in:
[srcts/binding/binding.ts:149](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L149)

The first of the two functions that bind(), the controls and useValue()
take in place of a state arg’s name: it reads the value that the control
shows from the block’s state, such as the join that two state args make.

### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `S` *extends* [`State`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#state) | [`State`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#state) |

### Parameters

| Parameter | Type |
|-----------|------|
| `state`   | `S`  |

### Returns

[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
\| `undefined`

------------------------------------------------------------------------

## Change

> **Change**\<`S`\> = (`value`, `state`) =\>
> [`Partial`](https://www.typescriptlang.org/docs/handbook/utility-types.html#partialtype)\<`S`\>

Defined in:
[srcts/binding/binding.ts:157](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L157)

The second of the two functions that bind(), the controls and useValue()
take in place of a state arg’s name: it builds the change of the state
that the control submits, from the value and from the state as the host
holds it then, such as both state args of the join.

### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `S` *extends* [`State`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#state) | [`State`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#state) |

### Parameters

| Parameter | Type |
|----|----|
| `value` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) \| `undefined` |
| `state` | `S` |

### Returns

[`Partial`](https://www.typescriptlang.org/docs/handbook/utility-types.html#partialtype)\<`S`\>

------------------------------------------------------------------------

## Show

> **Show** = (`value`) =\> `void`

Defined in:
[srcts/binding/binding.ts:164](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L164)

What draws the value in a control, which the binding calls with the
value as the host holds it now, and again whenever it changes, but while
the user is typing in the control.

### Parameters

| Parameter | Type |
|----|----|
| `value` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) \| `undefined` |

### Returns

`void`

------------------------------------------------------------------------

## follow()

> **follow**(`host`, `name`, `options`): [`Followed`](#followed)

Defined in:
[srcts/binding/binding.ts:352](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L352)

Follows a request of the block’s class or of the board option, asked now
and again whenever what it reads changes, giving the last one asked up,
and calls `loading` each time it asks.

### Parameters

| Parameter | Type |
|----|----|
| `host` | [`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost)\<[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\> \| [`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost)\<[`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\>\> |
| `name` | `string` |
| `options` | [`FollowOptions`](#followoptions) |

### Returns

[`Followed`](#followed)

------------------------------------------------------------------------

## FollowOptions

Defined in:
[srcts/binding/binding.ts:118](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L118)

What follow() takes beside the host and the request’s name.

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `args?` | `readonly` | () =\> [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | The args that the request passes. The request is asked again whenever they change, or what `reads` gives, or the revisions of a block’s linked data inputs. | [srcts/binding/binding.ts:124](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L124) |
|  `reads?` | `readonly` | () =\> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | What else the request reads, such as a state arg that its function names. | [srcts/binding/binding.ts:128](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L128) |
|  `loading?` | `readonly` | () =\> `void` | What it does each time it asks, until that ask answers or fails, such as keep a module’s inputs from marking the state against the last answer, which is for older data meanwhile. | [srcts/binding/binding.ts:134](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L134) |
|  `answer` | `readonly` | (`answer`) =\> `void` | What it does with an answer. | [srcts/binding/binding.ts:136](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L136) |
|  `failed?` | `readonly` | (`error`) =\> `void` | What it does with why a request failed, where it does more than keep the last answer it had. | [srcts/binding/binding.ts:141](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L141) |

------------------------------------------------------------------------

## Followed

Defined in:
[srcts/binding/binding.ts:175](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L175)

A request that follow() follows. A followed request is asked again
whenever what it reads changes, the revisions of a block’s linked data
inputs among them, and hands on only the answer of the latest request
asked. It says each time that it asks, so that a module can tell that
the last answer it got is for older data until that ask answers or
fails.

### Methods

#### refresh()

> **refresh**(): `void`

Defined in:
[srcts/binding/binding.ts:177](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L177)

Asks again, as after the user acted, such as by opening a directory.

##### Returns

`void`

#### release()

> **release**(): `void`

Defined in:
[srcts/binding/binding.ts:179](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L179)

Gives up the request in flight, and stops following the host.

##### Returns

`void`

------------------------------------------------------------------------

## PAUSE

> `const` **PAUSE**: `500` = `500`

Defined in:
[srcts/binding/binding.ts:14](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L14)

How long a binding waits after the last keystroke before it submits, in
milliseconds.

------------------------------------------------------------------------

## strings()

> **strings**(`value`): readonly `string`\[\]

Defined in:
[srcts/binding/binding.ts:498](https://github.com/BristolMyersSquibb/blockr.core/blob/a726d6362a33f48f7278b50bf5dc3475cd02786b/srcts/binding/binding.ts#L498)

The strings in an array, such as the answer of a request that R writes
from a character vector, or none where it is no array.

### Parameters

| Parameter | Type      |
|-----------|-----------|
| `value`   | `unknown` |

### Returns

readonly `string`\[\]
