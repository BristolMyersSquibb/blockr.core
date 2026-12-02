# Controls

Inputs for packages that write their modules without React, which core
ships to packages as `@blockr/core/controls`.

Each is bound to one value, a state arg of a block, a value that a
function reads from a block’s state, or the value of a board option, and
controls() draws them with blockr.ui’s inputs, on the one copy of React
on the page.

## Inputs

### controls()

#### Call Signature

> **controls**\<`S`\>(`host`, `signal`):
> [`BlockControls`](#blockcontrols)\<`S`\>

Defined in:
[srcts/controls/controls.tsx:253](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L253)

The controls of a block’s UI, bound to the block’s state args, or of a
board option’s UI, bound to the board option’s value under its id. The
module puts `el` in its element and returns `cleanup` from its render().

##### Type Parameters

| Type Parameter |
|----|
|  `S` *extends* [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> |

##### Parameters

| Parameter | Type |
|----|----|
| `host` | [`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost)\<`S`\> |
| `signal` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) |

##### Returns

[`BlockControls`](#blockcontrols)\<`S`\>

#### Call Signature

> **controls**\<`V`\>(`host`, `signal`): [`Controls`](#controls-3)

Defined in:
[srcts/controls/controls.tsx:255](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L255)

A board option’s controls take its id as their key.

##### Type Parameters

| Type Parameter |
|----|
|  `V` *extends* [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

##### Parameters

| Parameter | Type |
|----|----|
| `host` | [`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost)\<`V`\> |
| `signal` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) |

##### Returns

[`Controls`](#controls-3)

------------------------------------------------------------------------

### Controls

Defined in:
[srcts/controls/controls.tsx:142](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L142)

The controls of a module, by the keys of the values they bind: a block’s
state args, or the board option’s id.

#### Extended by

- [`BlockControls`](#blockcontrols)

#### Type Parameters

| Type Parameter          | Default type |
|-------------------------|--------------|
|  `K` *extends* `string` | `string`     |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `el` | `readonly` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) | The element that holds the controls in the order they were made, each of which says below itself why the host refused what it submitted, and below them the line that alert() fills. | [srcts/controls/controls.tsx:148](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L148) |
|  `cleanup` | `readonly` | () =\> `void` | Submits all typing still pending, gives up the requests in flight, stops following the host and empties `el`. The module returns it from its render(), for core to call as it unmounts the module, and the controls call it themselves as core aborts the signal. | [srcts/controls/controls.tsx:208](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L208) |

#### Methods

##### add()

> **add**(`node`): `void`

Defined in:
[srcts/controls/controls.tsx:150](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L150)

Puts an element that a module draws itself among the controls.

###### Parameters

| Parameter | Type                                                      |
|-----------|-----------------------------------------------------------|
| `node`    | [`Node`](https://developer.mozilla.org/docs/Web/API/Node) |

###### Returns

`void`

##### get()

> **get**(`key`):
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
> \| `undefined`

Defined in:
[srcts/controls/controls.tsx:152](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L152)

The value under the key as the host holds it now.

###### Parameters

| Parameter | Type |
|-----------|------|
| `key`     | `K`  |

###### Returns

[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
\| `undefined`

##### bind()

> **bind**(`key`, `show`):
> [`Binding`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#binding)

Defined in:
[srcts/controls/controls.tsx:160](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L160)

Binds a control of the module’s own to the value under the key, calling
`show` with the value now and whenever it changes, but while the user is
typing in the control. Why the host refused what it submitted shows in
the line below the controls.

###### Parameters

| Parameter | Type                 |
|-----------|----------------------|
| `key`     | `K`                  |
| `show`    | (`value`) =\> `void` |

###### Returns

[`Binding`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#binding)

##### text()

> **text**(`key`, `options`): `void`

Defined in:
[srcts/controls/controls.tsx:165](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L165)

A text field for a string, blockr.ui’s TextField, a text area where it
spans lines, whose spelling the browser does not check, as of code.

###### Parameters

| Parameter | Type                                    |
|-----------|-----------------------------------------|
| `key`     | `K`                                     |
| `options` | [`TextFieldOptions`](#textfieldoptions) |

###### Returns

`void`

##### number()

> **number**(`key`, `options`): [`NumberField`](#numberfield)

Defined in:
[srcts/controls/controls.tsx:172](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L172)

A number field for a number, blockr.ui’s [NumberField](#numberfield), no
smaller than `minValue`, and no larger than `maxValue` or the number
that setMaxValue() gives, but while setOutdated() says that it may be
for older data.

###### Parameters

| Parameter | Type                                        |
|-----------|---------------------------------------------|
| `key`     | `K`                                         |
| `options` | [`NumberFieldOptions`](#numberfieldoptions) |

###### Returns

[`NumberField`](#numberfield)

##### comboBox()

> **comboBox**(`key`, `options`): [`ComboBox`](#combobox)

Defined in:
[srcts/controls/controls.tsx:187](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L187)

A select, blockr.ui’s [ComboBox](#combobox), of one string, or of an
array of strings where its selectionMode is “multiple”, which shows
`placeholder` while nothing is picked. It takes no items until they are
given, here or through setItems(), and shows a value meanwhile as it is.
Once they are, it shows a value that they lack as missing, and marks
itself invalid, but not while setOutdated() says that they may be for
older data. So its items must hold every value it takes, not a part of
them. It submits one string as the user picks it, and several once, as
its list closes, after those the value holds, or where `ordered`, in the
order of the items.

###### Parameters

| Parameter | Type                                  |
|-----------|---------------------------------------|
| `key`     | `K`                                   |
| `options` | [`ComboBoxOptions`](#comboboxoptions) |

###### Returns

[`ComboBox`](#combobox)

##### checkbox()

> **checkbox**(`key`, `options`): `void`

Defined in:
[srcts/controls/controls.tsx:191](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L191)

A checkbox for a logical, blockr.ui’s Checkbox, with its label beside
it.

###### Parameters

| Parameter       | Type                   |
|-----------------|------------------------|
| `key`           | `K`                    |
| `options`       | { `label`: `string`; } |
| `options.label` | `string`               |

###### Returns

`void`

##### follow()

> **follow**(`name`, `options`):
> [`Followed`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#followed)

Defined in:
[srcts/controls/controls.tsx:196](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L196)

A request of the block’s class or of the board option, asked as the
module mounts and again whenever what it reads changes.

###### Parameters

| Parameter | Type |
|----|----|
| `name` | `string` |
| `options` | [`FollowOptions`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#followoptions) |

###### Returns

[`Followed`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#followed)

##### alert()

> **alert**(`error`): `void`

Defined in:
[srcts/controls/controls.tsx:201](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L201)

Says why something the user did failed, such as an upload, or clears the
line given null.

###### Parameters

| Parameter | Type      |
|-----------|-----------|
| `error`   | `unknown` |

###### Returns

`void`

------------------------------------------------------------------------

### BlockControls

Defined in:
[srcts/controls/controls.tsx:219](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L219)

The controls of a block’s UI, each of which takes two functions in place
of its key, as bind() does: the first reads the value that the control
shows from the block’s state, and the second builds the change that it
submits from a value and from the state as the host holds it then, as
for a select of the join that two state args make, or a text field of
one condition of a list.

#### Extends

- [`Controls`](#controls-3)\<[`Extract`](https://www.typescriptlang.org/docs/handbook/utility-types.html#extracttype-union)\<keyof
  `S`, `string`\>\>

#### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `S` *extends* [`State`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#state) | [`State`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#state) |

#### Properties

| Property | Modifier | Type | Description | Inherited from | Defined in |
|----|----|----|----|----|----|
|  `el` | `readonly` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) | The element that holds the controls in the order they were made, each of which says below itself why the host refused what it submitted, and below them the line that alert() fills. | [`Controls`](#controls-3).[`el`](#property-controlsel) | [srcts/controls/controls.tsx:148](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L148) |
|  `cleanup` | `readonly` | () =\> `void` | Submits all typing still pending, gives up the requests in flight, stops following the host and empties `el`. The module returns it from its render(), for core to call as it unmounts the module, and the controls call it themselves as core aborts the signal. | [`Controls`](#controls-3).[`cleanup`](#property-controlscleanup) | [srcts/controls/controls.tsx:208](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L208) |

#### Methods

##### add()

> **add**(`node`): `void`

Defined in:
[srcts/controls/controls.tsx:150](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L150)

Puts an element that a module draws itself among the controls.

###### Parameters

| Parameter | Type                                                      |
|-----------|-----------------------------------------------------------|
| `node`    | [`Node`](https://developer.mozilla.org/docs/Web/API/Node) |

###### Returns

`void`

###### Inherited from

[`Controls`](#controls-3).[`add`](#controlsadd)

##### get()

> **get**(`key`):
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
> \| `undefined`

Defined in:
[srcts/controls/controls.tsx:152](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L152)

The value under the key as the host holds it now.

###### Parameters

| Parameter | Type |
|----|----|
| `key` | [`Extract`](https://www.typescriptlang.org/docs/handbook/utility-types.html#extracttype-union) |

###### Returns

[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
\| `undefined`

###### Inherited from

[`Controls`](#controls-3).[`get`](#controlsget)

##### follow()

> **follow**(`name`, `options`):
> [`Followed`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#followed)

Defined in:
[srcts/controls/controls.tsx:196](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L196)

A request of the block’s class or of the board option, asked as the
module mounts and again whenever what it reads changes.

###### Parameters

| Parameter | Type |
|----|----|
| `name` | `string` |
| `options` | [`FollowOptions`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#followoptions) |

###### Returns

[`Followed`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#followed)

###### Inherited from

[`Controls`](#controls-3).[`follow`](#controlsfollow)

##### alert()

> **alert**(`error`): `void`

Defined in:
[srcts/controls/controls.tsx:201](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L201)

Says why something the user did failed, such as an upload, or clears the
line given null.

###### Parameters

| Parameter | Type      |
|-----------|-----------|
| `error`   | `unknown` |

###### Returns

`void`

###### Inherited from

[`Controls`](#controls-3).[`alert`](#controlsalert)

##### bind()

###### Call Signature

> **bind**(`key`, `show`):
> [`Binding`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#binding)

Defined in:
[srcts/controls/controls.tsx:220](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L220)

Binds a control of the module’s own to the value under the key, calling
`show` with the value now and whenever it changes, but while the user is
typing in the control. Why the host refused what it submitted shows in
the line below the controls.

###### Parameters

| Parameter | Type |
|----|----|
| `key` | [`Extract`](https://www.typescriptlang.org/docs/handbook/utility-types.html#extracttype-union)\<keyof `S`, `string`\> |
| `show` | [`Show`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#show) |

###### Returns

[`Binding`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#binding)

###### Overrides

[`Controls`](#controls-3).[`bind`](#controlsbind)

###### Call Signature

> **bind**(`read`, `change`, `show`):
> [`Binding`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#binding)

Defined in:
[srcts/controls/controls.tsx:221](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L221)

Binds a control of the module’s own to the value under the key, calling
`show` with the value now and whenever it changes, but while the user is
typing in the control. Why the host refused what it submitted shows in
the line below the controls.

###### Parameters

| Parameter | Type |
|----|----|
| `read` | [`Read`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#read)\<`S`\> |
| `change` | [`Change`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#change)\<`S`\> |
| `show` | [`Show`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#show) |

###### Returns

[`Binding`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#binding)

###### Overrides

`Controls.bind`

##### text()

###### Call Signature

> **text**(`key`, `options`): `void`

Defined in:
[srcts/controls/controls.tsx:222](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L222)

A text field for a string, blockr.ui’s TextField, a text area where it
spans lines, whose spelling the browser does not check, as of code.

###### Parameters

| Parameter | Type |
|----|----|
| `key` | [`Extract`](https://www.typescriptlang.org/docs/handbook/utility-types.html#extracttype-union)\<keyof `S`, `string`\> |
| `options` | [`TextFieldOptions`](#textfieldoptions) |

###### Returns

`void`

###### Overrides

[`Controls`](#controls-3).[`text`](#controlstext)

###### Call Signature

> **text**(`read`, `change`, `options`): `void`

Defined in:
[srcts/controls/controls.tsx:223](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L223)

A text field for a string, blockr.ui’s TextField, a text area where it
spans lines, whose spelling the browser does not check, as of code.

###### Parameters

| Parameter | Type |
|----|----|
| `read` | [`Read`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#read)\<`S`\> |
| `change` | [`Change`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#change)\<`S`\> |
| `options` | [`TextFieldOptions`](#textfieldoptions) |

###### Returns

`void`

###### Overrides

`Controls.text`

##### number()

###### Call Signature

> **number**(`key`, `options`): [`NumberField`](#numberfield)

Defined in:
[srcts/controls/controls.tsx:224](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L224)

A number field for a number, blockr.ui’s [NumberField](#numberfield), no
smaller than `minValue`, and no larger than `maxValue` or the number
that setMaxValue() gives, but while setOutdated() says that it may be
for older data.

###### Parameters

| Parameter | Type |
|----|----|
| `key` | [`Extract`](https://www.typescriptlang.org/docs/handbook/utility-types.html#extracttype-union)\<keyof `S`, `string`\> |
| `options` | [`NumberFieldOptions`](#numberfieldoptions) |

###### Returns

[`NumberField`](#numberfield)

###### Overrides

[`Controls`](#controls-3).[`number`](#controlsnumber)

###### Call Signature

> **number**(`read`, `change`, `options`): [`NumberField`](#numberfield)

Defined in:
[srcts/controls/controls.tsx:225](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L225)

A number field for a number, blockr.ui’s [NumberField](#numberfield), no
smaller than `minValue`, and no larger than `maxValue` or the number
that setMaxValue() gives, but while setOutdated() says that it may be
for older data.

###### Parameters

| Parameter | Type |
|----|----|
| `read` | [`Read`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#read)\<`S`\> |
| `change` | [`Change`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#change)\<`S`\> |
| `options` | [`NumberFieldOptions`](#numberfieldoptions) |

###### Returns

[`NumberField`](#numberfield)

###### Overrides

`Controls.number`

##### comboBox()

###### Call Signature

> **comboBox**(`key`, `options`): [`ComboBox`](#combobox)

Defined in:
[srcts/controls/controls.tsx:226](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L226)

A select, blockr.ui’s [ComboBox](#combobox), of one string, or of an
array of strings where its selectionMode is “multiple”, which shows
`placeholder` while nothing is picked. It takes no items until they are
given, here or through setItems(), and shows a value meanwhile as it is.
Once they are, it shows a value that they lack as missing, and marks
itself invalid, but not while setOutdated() says that they may be for
older data. So its items must hold every value it takes, not a part of
them. It submits one string as the user picks it, and several once, as
its list closes, after those the value holds, or where `ordered`, in the
order of the items.

###### Parameters

| Parameter | Type |
|----|----|
| `key` | [`Extract`](https://www.typescriptlang.org/docs/handbook/utility-types.html#extracttype-union)\<keyof `S`, `string`\> |
| `options` | [`ComboBoxOptions`](#comboboxoptions) |

###### Returns

[`ComboBox`](#combobox)

###### Overrides

[`Controls`](#controls-3).[`comboBox`](#controlscombobox)

###### Call Signature

> **comboBox**(`read`, `change`, `options`): [`ComboBox`](#combobox)

Defined in:
[srcts/controls/controls.tsx:227](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L227)

A select, blockr.ui’s [ComboBox](#combobox), of one string, or of an
array of strings where its selectionMode is “multiple”, which shows
`placeholder` while nothing is picked. It takes no items until they are
given, here or through setItems(), and shows a value meanwhile as it is.
Once they are, it shows a value that they lack as missing, and marks
itself invalid, but not while setOutdated() says that they may be for
older data. So its items must hold every value it takes, not a part of
them. It submits one string as the user picks it, and several once, as
its list closes, after those the value holds, or where `ordered`, in the
order of the items.

###### Parameters

| Parameter | Type |
|----|----|
| `read` | [`Read`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#read)\<`S`\> |
| `change` | [`Change`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#change)\<`S`\> |
| `options` | [`ComboBoxOptions`](#comboboxoptions) |

###### Returns

[`ComboBox`](#combobox)

###### Overrides

`Controls.comboBox`

##### checkbox()

###### Call Signature

> **checkbox**(`key`, `options`): `void`

Defined in:
[srcts/controls/controls.tsx:228](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L228)

A checkbox for a logical, blockr.ui’s Checkbox, with its label beside
it.

###### Parameters

| Parameter | Type |
|----|----|
| `key` | [`Extract`](https://www.typescriptlang.org/docs/handbook/utility-types.html#extracttype-union)\<keyof `S`, `string`\> |
| `options` | { `label`: `string`; } |
| `options.label` | `string` |

###### Returns

`void`

###### Overrides

[`Controls`](#controls-3).[`checkbox`](#controlscheckbox)

###### Call Signature

> **checkbox**(`read`, `change`, `options`): `void`

Defined in:
[srcts/controls/controls.tsx:229](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L229)

A checkbox for a logical, blockr.ui’s Checkbox, with its label beside
it.

###### Parameters

| Parameter | Type |
|----|----|
| `read` | [`Read`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#read)\<`S`\> |
| `change` | [`Change`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#change)\<`S`\> |
| `options` | { `label`: `string`; } |
| `options.label` | `string` |

###### Returns

`void`

###### Overrides

`Controls.checkbox`

------------------------------------------------------------------------

### TextFieldOptions

Defined in:
[srcts/controls/controls.tsx:77](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L77)

What a text field of the controls takes besides its key, by the names of
the props of blockr.ui’s TextField.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label` | `readonly` | `string` | The field’s label. | [srcts/controls/controls.tsx:79](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L79) |
|  `placeholder?` | `readonly` | `string` | What the field shows while it is empty. | [srcts/controls/controls.tsx:81](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L81) |
|  `description?` | `readonly` | `string` | What the field says below itself about what it takes. | [srcts/controls/controls.tsx:83](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L83) |
|  `lines?` | `readonly` | `number` | The rows of a text area, for text of several lines, where above 1. | [srcts/controls/controls.tsx:85](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L85) |

------------------------------------------------------------------------

### NumberFieldOptions

Defined in:
[srcts/controls/controls.tsx:92](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L92)

What a number field of the controls takes besides its key, by the names
of the props of blockr.ui’s [NumberField](#numberfield).

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label` | `readonly` | `string` | The field’s label. | [srcts/controls/controls.tsx:94](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L94) |
|  `description?` | `readonly` | `string` | What the field says below itself about what it takes. | [srcts/controls/controls.tsx:96](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L96) |
|  `minValue?` | `readonly` | `number` | The smallest number that the field takes. | [srcts/controls/controls.tsx:98](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L98) |
|  `maxValue?` | `readonly` | `number` | The largest number that the field takes, until setMaxValue() gives another. | [srcts/controls/controls.tsx:102](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L102) |
|  `step?` | `readonly` | `number` | The step of the number, which the field’s buttons and arrow keys move it by, and which the number must be on, counting from minValue: 1 for a whole number. | [srcts/controls/controls.tsx:108](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L108) |

------------------------------------------------------------------------

### NumberField

Defined in:
[srcts/controls/controls.tsx:34](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L34)

What a number field of the controls gives the module, which changes the
field after it is made.

#### Methods

##### setMaxValue()

> **setMaxValue**(`maxValue`): `void`

Defined in:
[srcts/controls/controls.tsx:36](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L36)

Sets the largest number the field takes, or none.

###### Parameters

| Parameter  | Type                    |
|------------|-------------------------|
| `maxValue` | `number` \| `undefined` |

###### Returns

`void`

##### setOutdated()

> **setOutdated**(`outdated`): `void`

Defined in:
[srcts/controls/controls.tsx:42](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L42)

Says whether the largest number may be for older data, as from the
option `loading` of follow() until the request answers. Meanwhile the
field submits a number above it, and marks none.

###### Parameters

| Parameter  | Type      |
|------------|-----------|
| `outdated` | `boolean` |

###### Returns

`void`

------------------------------------------------------------------------

### ComboBoxOptions

Defined in:
[srcts/controls/controls.tsx:115](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L115)

What a select of the controls takes besides its key, by the names of the
props of blockr.ui’s [ComboBox](#combobox).

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `label` | `readonly` | `string` | The select’s label. | [srcts/controls/controls.tsx:117](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L117) |
|  `placeholder?` | `readonly` | `string` | What the field shows while nothing is picked. | [srcts/controls/controls.tsx:119](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L119) |
|  `items?` | `readonly` | readonly [`Item`](#item)\[\] | The items, which the select filters by what the user types. | [srcts/controls/controls.tsx:121](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L121) |
|  `selectionMode?` | `readonly` | `"single"` \| `"multiple"` | Whether it picks one string, or an array of strings. | [srcts/controls/controls.tsx:123](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L123) |
|  `ordered?` | `readonly` | `boolean` | Where it picks several, whether it submits them in the order of the items, rather than in the order the user picked them. | [srcts/controls/controls.tsx:128](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L128) |
|  `isRequired?` | `readonly` | `boolean` | Whether it always holds a pick, so that its field offers no button that clears it. | [srcts/controls/controls.tsx:133](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L133) |
|  `renderEmptyState?` | `readonly` | () =\> `string` | What its list says once its items are known and there are none. | [srcts/controls/controls.tsx:135](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L135) |

------------------------------------------------------------------------

### ComboBox

Defined in:
[srcts/controls/controls.tsx:49](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L49)

What a select of the controls gives the module, which changes the select
after it is made.

#### Methods

##### setItems()

> **setItems**(`items`): `void`

Defined in:
[srcts/controls/controls.tsx:51](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L51)

Gives the select its items, in place of those that it held.

###### Parameters

| Parameter | Type                         |
|-----------|------------------------------|
| `items`   | readonly [`Item`](#item)\[\] |

###### Returns

`void`

##### setOutdated()

> **setOutdated**(`outdated`): `void`

Defined in:
[srcts/controls/controls.tsx:58](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L58)

Says whether the items may be for older data, as from the option
`loading` of follow() until the request answers. Meanwhile the select
keeps them, and shows a value that they lack as it is.

###### Parameters

| Parameter  | Type      |
|------------|-----------|
| `outdated` | `boolean` |

###### Returns

`void`

------------------------------------------------------------------------

### Item

Defined in:
[srcts/controls/controls.tsx:66](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L66)

An item of a select of the controls: the value it sets by its id, and
how it reads by its name, the id where it has none, as React Aria’s docs
write items.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `id` | `readonly` | `string` | The value that the item sets. | [srcts/controls/controls.tsx:68](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L68) |
|  `name?` | `readonly` | `string` | How the item reads, the id where it has none. | [srcts/controls/controls.tsx:70](https://github.com/BristolMyersSquibb/blockr.core/blob/6d67d36413d697cfa774f6560022e98aa69e68a8/srcts/controls/controls.tsx#L70) |

## From the binding

### Binding

Re-exports
[Binding](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#binding)

------------------------------------------------------------------------

### Read

Re-exports
[Read](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#read)

------------------------------------------------------------------------

### Change

Re-exports
[Change](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#change)

------------------------------------------------------------------------

### Show

Re-exports
[Show](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#show)

------------------------------------------------------------------------

### Followed

Re-exports
[Followed](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#followed)

------------------------------------------------------------------------

### FollowOptions

Re-exports
[FollowOptions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#followoptions)

------------------------------------------------------------------------

### PAUSE

Re-exports
[PAUSE](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#pause)

------------------------------------------------------------------------

### strings

Re-exports
[strings](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#strings)
