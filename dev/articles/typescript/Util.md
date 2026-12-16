# Util

What core ships to packages as `@blockr/core/util`: its general helpers.
They are helpers for plain data, for errors and for the text of
messages, helpers for keyboard shortcuts as core writes them, such as
“Mod+S”, and two helpers that move a file between the page and the
user’s disk. Core’s own code uses them too.

The page’s import map serves them, so that every module imports the one
copy, core’s runtime too. None of them needs `core`, so code that gets
no `core` uses them as well, such as a package’s build script, or the
code of a plugin’s class that reads the plugin’s state. Two of them need
a page: [`download()`](#download) and [`pickFile()`](#pickfile). They
reach for its document only as they run, so a build script, which runs
in Node, may still import this entry. The helper [`onMac()`](#onmac)
reads the window that it is given.

The guide to the React SDK, the binding and the controls covers these
helpers beside the other entries that a module imports
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html>).

## own()

> **own**\<`T`\>(`record`, `key`): `T` \| `undefined`

Defined in:
[srcts/util/index.ts:36](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/index.ts#L36)

The value that `record` holds under `key` itself, or undefined, so that
a key such as “constructor”, as an id may be, is never read off the
prototype.

### Type Parameters

| Type Parameter |
|----------------|
|  `T`           |

### Parameters

| Parameter | Type |
|----|----|
| `record` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, `T`\>\> |
| `key` | `string` |

### Returns

`T` \| `undefined`

------------------------------------------------------------------------

## isObject()

### Call Signature

> **isObject**(`x`): `x is Readonly<Record<string, Json>>`

Defined in:
[srcts/util/index.ts:63](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/index.ts#L63)

Whether a JSON value is an object, which an array is not, so that its
values are JSON values too.

#### Parameters

| Parameter | Type |
|----|----|
| `x` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) \| `undefined` |

#### Returns

`x is Readonly<Record<string, Json>>`

### Call Signature

> **isObject**(`x`): `x is Readonly<Record<string, unknown>>`

Defined in:
[srcts/util/index.ts:65](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/index.ts#L65)

Whether `x` is an object, which neither an array nor null is.

#### Parameters

| Parameter | Type      |
|-----------|-----------|
| `x`       | `unknown` |

#### Returns

`x is Readonly<Record<string, unknown>>`

------------------------------------------------------------------------

## jsonEqual()

> **jsonEqual**(`a`, `b`): `boolean`

Defined in:
[srcts/util/index.ts:75](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/index.ts#L75)

Whether two values are equal as JSON values are: the same scalar, arrays
of equal values in the same order, or objects of equal values under the
same keys, in any order.

### Parameters

| Parameter | Type      |
|-----------|-----------|
| `a`       | `unknown` |
| `b`       | `unknown` |

### Returns

`boolean`

------------------------------------------------------------------------

## errorMessage()

> **errorMessage**(`error`): `string`

Defined in:
[srcts/util/index.ts:47](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/index.ts#L47)

What an error says, without the name of its class: the message of an
Error, or a thrown value that is no Error as a string.

### Parameters

| Parameter | Type      |
|-----------|-----------|
| `error`   | `unknown` |

### Returns

`string`

------------------------------------------------------------------------

## asError()

> **asError**(`error`):
> [`Error`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Error)

Defined in:
[srcts/util/index.ts:55](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/index.ts#L55)

What was thrown, as an Error. A value that is no Error, such as a
string, becomes an Error that says it.

### Parameters

| Parameter | Type      |
|-----------|-----------|
| `error`   | `unknown` |

### Returns

[`Error`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Error)

------------------------------------------------------------------------

## listing()

> **listing**(`items`): `string`

Defined in:
[srcts/util/index.ts:95](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/index.ts#L95)

A list in prose: “a”, “a and b”, “a, b and c”.

### Parameters

| Parameter | Type                  |
|-----------|-----------------------|
| `items`   | readonly `string`\[\] |

### Returns

`string`

------------------------------------------------------------------------

## asNumber()

> **asNumber**(`text`): `number`

Defined in:
[srcts/util/index.ts:105](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/index.ts#L105)

The number that text holds, such as an environment variable’s value, or
NaN where it holds no finite number, as ““,”a” and “Inf” do, while
Number() reads “” as 0.

### Parameters

| Parameter | Type     |
|-----------|----------|
| `text`    | `string` |

### Returns

`number`

------------------------------------------------------------------------

## asLogical()

> **asLogical**(`text`): `boolean` \| `undefined`

Defined in:
[srcts/util/index.ts:115](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/index.ts#L115)

A logical from text, such as an environment variable’s value, as R’s
as.logical() reads the text without the spaces around it, or undefined
where R reads NA.

### Parameters

| Parameter | Type     |
|-----------|----------|
| `text`    | `string` |

### Returns

`boolean` \| `undefined`

------------------------------------------------------------------------

## download()

> **download**(`file`, `name`, `doc?`): `void`

Defined in:
[srcts/util/index.ts:129](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/index.ts#L129)

Has the browser download a file of the name given. It downloads text as
a JSON file, as the Save of core’s storage plugin downloads a board. It
downloads a Blob as it is, such as a zip file. It reaches for `doc`, the
page’s document unless given, only as it runs.

### Parameters

| Parameter | Type | Default value |
|----|----|----|
| `file` | `string` \| [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) | `undefined` |
| `name` | `string` | `undefined` |
| `doc?` | [`Document`](https://developer.mozilla.org/docs/Web/API/Document) | `document` |

### Returns

`void`

------------------------------------------------------------------------

## pickFile()

> **pickFile**(`doc?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`string`
> \| `null`\>

Defined in:
[srcts/util/index.ts:154](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/index.ts#L154)

Asks the user for a JSON file, and resolves with its text, or with null
where the user picks none. It rejects where the browser cannot read the
file. A browser shows its file picker only within the user’s click or
key press. So a caller calls it before it awaits anything, as the Open
of core’s storage plugin does. It reaches for `doc`, the page’s document
unless given, only as it runs.

### Parameters

| Parameter | Type | Default value |
|----|----|----|
| `doc?` | [`Document`](https://developer.mozilla.org/docs/Web/API/Document) | `document` |

### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`string`
\| `null`\>

------------------------------------------------------------------------

## matchesShortcut()

> **matchesShortcut**(`text`, `event`): `boolean`

Defined in:
[srcts/util/shortcuts.ts:33](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/shortcuts.ts#L33)

Whether the key press is the one that the shortcut names, as “Mod+S”
names Ctrl+S and Cmd+S. A shortcut is written as a command’s is: the
names of its modifiers, then the name of its key, joined by “+”. The
modifiers are Mod, which is Ctrl or Cmd, Ctrl, Alt, Shift and Meta,
which is Cmd on a Mac. The key is named as the `key` of a key press
names it, as “S”, “Backspace” or “+”. Case does not matter in either. A
shortcut names each modifier once, and names neither Ctrl nor Meta
beside Mod. It gives false for a shortcut that breaks these rules, so
that a UI binds no such shortcut, and for a key press that names no key,
as one of the browser’s autofill.

### Parameters

| Parameter | Type |
|----|----|
| `text` | `string` |
| `event` | [`KeyboardEvent`](https://developer.mozilla.org/docs/Web/API/KeyboardEvent) |

### Returns

`boolean`

------------------------------------------------------------------------

## ariaShortcuts()

> **ariaShortcuts**(`texts`): `string` \| `undefined`

Defined in:
[srcts/util/shortcuts.ts:54](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/shortcuts.ts#L54)

The shortcuts as `aria-keyshortcuts` writes them, a shortcut or a list
of them, written as matchesShortcut() reads them. It gives “Control+S
Meta+S” for “Mod+S”, and “Control+Shift+Z Meta+Shift+Z Control+Y Meta+Y”
for “Mod+Shift+Z” and “Mod+Y”. It leaves out a shortcut that
matchesShortcut() cannot read, and gives undefined where none is left,
so that a button without a shortcut has no `aria-keyshortcuts`.

### Parameters

| Parameter | Type                                             |
|-----------|--------------------------------------------------|
| `texts`   | `string` \| readonly `string`\[\] \| `undefined` |

### Returns

`string` \| `undefined`

------------------------------------------------------------------------

## shortcutLabel()

> **shortcutLabel**(`text`, `mac`): `string` \| `undefined`

Defined in:
[srcts/util/shortcuts.ts:77](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/shortcuts.ts#L77)

The shortcut as a menu or a tooltip shows it, in the notation of
blockr.ui’s design system: glyphs run together on a Mac, as “⌘⇧Z”, and
words joined by “+” elsewhere, as “Ctrl+Shift+Z”, where Mod is Command
on a Mac and Ctrl elsewhere. It gives undefined for no shortcut, and for
one that matchesShortcut() cannot read, since a UI binds no such
shortcut. Where the page runs, onMac() says.

### Parameters

| Parameter | Type                    |
|-----------|-------------------------|
| `text`    | `string` \| `undefined` |
| `mac`     | `boolean`               |

### Returns

`string` \| `undefined`

------------------------------------------------------------------------

## onMac()

> **onMac**(`win`): `boolean`

Defined in:
[srcts/util/shortcuts.ts:103](https://github.com/BristolMyersSquibb/blockr.core/blob/a2f47cb5863bfc987b07f62bf53cfea1bed85dab/srcts/util/shortcuts.ts#L103)

Whether the page in the window runs on a Mac, where Mod is Command, as
its navigator’s platform says.

### Parameters

| Parameter | Type                                                          |
|-----------|---------------------------------------------------------------|
| `win`     | [`Window`](https://developer.mozilla.org/docs/Web/API/Window) |

### Returns

`boolean`
