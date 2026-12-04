# React SDK

The React SDK, which core ships to packages as `@blockr/core/react`:
what core offers modules written in React, which core’s own UIs draw
with.

It holds what draws nothing: the hooks through which a component follows
its host or
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
among them useValue(), which binds a value for an input of blockr.ui,
and useHistory(), which follows the store’s undo history, runCommand(),
through which a UI runs an edit, and the helpers that make a module or a
renderer from a component. It imports React and nothing of blockr.ui, so
that a page whose UIs bind their values with the hooks, but draw neither
with blockr.ui’s components nor with React Aria’s, loads no React Aria
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-bundle>).
What core draws, such as the list in which a UI shows notifications, is
in `@blockr/core/components`. The components themselves are blockr.ui’s,
which a module imports as `@blockr/ui`
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.3>).

The guide to the React SDK, the binding and the controls explains how
the hooks and the helpers work inside
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html>).

## Modules

### reactModule()

> **reactModule**\<`P`\>(`Draw`): `object`

Defined in:
[srcts/react/module.tsx:47](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/module.tsx#L47)

A module drawn by a React component, of any kind: the UI of a block
class or of a board option, a renderer, or the `ui` of a plugin class.
Core’s render() call mounts the component in the element, drawing it
before it returns, and the cleanup unmounts it, which empties the
element. The component gets every argument of render() but the element:
`host` and `signal` for the UI of a block class or of a board option and
for a renderer, as [ModuleProps](#moduleprops) has them, and `core`,
`plugin` and `signal` for the `ui` of a plugin class, as in
`ui: reactModule(Panel)`, where Panel takes `{ core }`. The module’s
render() takes what the component takes, and `el`. A test that calls it
with every argument that core gives calls it through the type of the
module’s kind, as `const ui: PluginModule = reactModule(Panel)`.

#### Type Parameters

| Type Parameter          |
|-------------------------|
|  `P` *extends* `object` |

#### Parameters

| Parameter | Type                                                         |
|-----------|--------------------------------------------------------------|
| `Draw`    | [`ComponentType`](https://react.dev/learn/typescript)\<`P`\> |

#### Returns

| Name | Type | Description | Defined in |
|----|----|----|----|
| `render()` | (`args`) =\> () =\> `void` | Mounts the component in `el`, drawing it before it returns, and returns the cleanup, which unmounts it. | [srcts/react/module.tsx:52](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/module.tsx#L52) |

------------------------------------------------------------------------

### ModuleProps

Defined in:
[srcts/react/module.tsx:25](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/module.tsx#L25)

What a module that reactModule() makes hands its component, where the
module is the UI of a block class or of a board option, or a renderer:
the host that core mounts the module with, and the signal that core
aborts as it unmounts the module.

#### Type Parameters

| Type Parameter |
|----------------|
|  `H`           |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `host` | `readonly` | `H` | The host that core mounts the module with. | [srcts/react/module.tsx:27](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/module.tsx#L27) |
|  `signal` | `readonly` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) | The signal that core aborts as it unmounts the module. | [srcts/react/module.tsx:29](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/module.tsx#L29) |

------------------------------------------------------------------------

### outputRenderer()

> **outputRenderer**\<`O`, `P`\>(`Draw`):
> [`OutputModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputmodule)

Defined in:
[srcts/react/module.tsx:108](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/module.tsx#L108)

A renderer of an output class, drawn by a React component, which gets
the output as its class’s contract types it, since R writes every output
by its class’s schema. Around the component, the renderer does two
things: - It marks itself busy and dims what the component drew while
core asks R for a newer output. - It draws nothing in place of a
component that throws, and raises why through the host’s notify(), with
the code “render_failed”, until the component draws another output or
the renderer is unmounted. It logs what the component threw through the
host’s log, at error. It draws nothing of why the latest ask failed,
which the component gets as `error`, since core raises it as a
notification about the block, which the frontend places.

#### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `O` *extends* [`BlockOutput`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#blockoutput) | [`BlockOutput`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#blockoutput) |
|  `P` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

#### Parameters

| Parameter | Type |
|----|----|
| `Draw` | [`ComponentType`](https://react.dev/learn/typescript)\<[`OutputProps`](#outputprops)\<`O`, `P`\>\> |

#### Returns

[`OutputModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputmodule)

------------------------------------------------------------------------

### OutputProps

Defined in:
[srcts/react/module.tsx:72](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/module.tsx#L72)

What outputRenderer() hands a renderer’s component: what its output host
holds, with the output and its parameters typed by the output class’s
contract, and the host itself.

#### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `O` *extends* [`BlockOutput`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#blockoutput) | [`BlockOutput`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#blockoutput) |
|  `P` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `output` | `readonly` | `O` | The output that the host holds, typed by the output class’s contract. | [srcts/react/module.tsx:74](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/module.tsx#L74) |
|  `body` | `readonly` | [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) \| `null` | The output’s binary body, such as a plot’s PNG. | [srcts/react/module.tsx:76](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/module.tsx#L76) |
|  `params` | `readonly` | `P` | The parameters that the output was asked with. | [srcts/react/module.tsx:78](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/module.tsx#L78) |
|  `loading` | `readonly` | `boolean` | Whether core is asking R for a newer output. | [srcts/react/module.tsx:80](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/module.tsx#L80) |
|  `error` | `readonly` | [`Condition`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#condition) \| [`CoreFailure`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#corefailure) \| `null` | Why the latest ask failed, which core raises as a notification about the block too. | [srcts/react/module.tsx:85](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/module.tsx#L85) |
|  `host` | `readonly` | [`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost) | The host itself, through which the renderer reads the board options of its output family, asks for other parameters, calls requests and reports what the user did. | [srcts/react/module.tsx:91](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/module.tsx#L91) |

## Hooks

### useValue()

#### Call Signature

> **useValue**\<`S`\>(`host`, `key`): `Bound`

Defined in:
[srcts/react/hooks.ts:98](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L98)

Binds a block’s state arg by its name, or a board option’s value, for as
long as the component is mounted. It gives the input that shows the
value a Bound, the interface that blockr.ui defines. Given two functions
in place of the name, it binds the value that the first reads from the
block’s state, and submits the change that the second builds, as bind()
does with them, for an input that sets several state args or edits part
of one. The binding takes the notification of each submit that the host
refuses, so that core raises none, since the component shows why as
`error`.

##### Type Parameters

| Type Parameter |
|----|
|  `S` *extends* [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> |

##### Parameters

| Parameter | Type |
|----|----|
| `host` | [`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost)\<`S`\> |
| `key` | [`Extract`](https://www.typescriptlang.org/docs/handbook/utility-types.html#extracttype-union)\<keyof `S`, `string`\> |

##### Returns

`Bound`

#### Call Signature

> **useValue**\<`S`\>(`host`, `read`, `change`): `Bound`

Defined in:
[srcts/react/hooks.ts:99](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L99)

Binds a block’s state arg by its name, or a board option’s value, for as
long as the component is mounted. It gives the input that shows the
value a Bound, the interface that blockr.ui defines. Given two functions
in place of the name, it binds the value that the first reads from the
block’s state, and submits the change that the second builds, as bind()
does with them, for an input that sets several state args or edits part
of one. The binding takes the notification of each submit that the host
refuses, so that core raises none, since the component shows why as
`error`.

##### Type Parameters

| Type Parameter |
|----|
|  `S` *extends* [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> |

##### Parameters

| Parameter | Type |
|----|----|
| `host` | [`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost)\<`S`\> |
| `read` | [`Read`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#read)\<`S`\> |
| `change` | [`Change`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#change)\<`S`\> |

##### Returns

`Bound`

#### Call Signature

> **useValue**\<`V`\>(`host`): `Bound`

Defined in:
[srcts/react/hooks.ts:100](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L100)

Binds a block’s state arg by its name, or a board option’s value, for as
long as the component is mounted. It gives the input that shows the
value a Bound, the interface that blockr.ui defines. Given two functions
in place of the name, it binds the value that the first reads from the
block’s state, and submits the change that the second builds, as bind()
does with them, for an input that sets several state args or edits part
of one. The binding takes the notification of each submit that the host
refuses, so that core raises none, since the component shows why as
`error`.

##### Type Parameters

| Type Parameter |
|----|
|  `V` *extends* [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

##### Parameters

| Parameter | Type |
|----|----|
| `host` | [`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost)\<`V`\> |

##### Returns

`Bound`

------------------------------------------------------------------------

### useRequest()

#### Call Signature

> **useRequest**\<`S`\>(`host`, `name`, `options?`):
> [`Answered`](#answered)

Defined in:
[srcts/react/hooks.ts:194](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L194)

Follows a request of the block’s class or of the board option, asked
again whenever its parameters, what it reads or the revisions of the
block’s linked data inputs change.

##### Type Parameters

| Type Parameter |
|----|
|  `S` *extends* [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> |

##### Parameters

| Parameter | Type |
|----|----|
| `host` | [`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost)\<`S`\> |
| `name` | `string` |
| `options?` | [`RequestOptions`](#requestoptions) |

##### Returns

[`Answered`](#answered)

#### Call Signature

> **useRequest**\<`V`\>(`host`, `name`, `options?`):
> [`Answered`](#answered)

Defined in:
[srcts/react/hooks.ts:195](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L195)

Follows a request of the block’s class or of the board option, asked
again whenever its parameters, what it reads or the revisions of the
block’s linked data inputs change.

##### Type Parameters

| Type Parameter |
|----|
|  `V` *extends* [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

##### Parameters

| Parameter | Type |
|----|----|
| `host` | [`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost)\<`V`\> |
| `name` | `string` |
| `options?` | [`RequestOptions`](#requestoptions) |

##### Returns

[`Answered`](#answered)

------------------------------------------------------------------------

### RequestOptions

Defined in:
[srcts/react/hooks.ts:179](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L179)

What useRequest() takes beside the host and the request’s name.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `args?` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | The args that the request passes. | [srcts/react/hooks.ts:181](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L181) |
|  `reads?` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | What else the request reads, such as a state arg that its function names, so that the request is asked again as it changes. | [srcts/react/hooks.ts:186](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L186) |

------------------------------------------------------------------------

### Answered

Defined in:
[srcts/react/hooks.ts:166](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L166)

The last answer of a request, which stays while the request is asked
again, why the latest request failed, if it did, and whether the request
is being asked. The answer is for older data while the request is being
asked, and once an ask failed, such as for the block’s inputs before
their revisions changed.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `answer` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) \| [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) \| `undefined` | The last answer, or undefined before the first. | [srcts/react/hooks.ts:168](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L168) |
|  `error` | `readonly` | `string` \| `null` | Why the latest ask failed, or null where it did not. | [srcts/react/hooks.ts:170](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L170) |
|  `loading` | `readonly` | `boolean` | True from each ask until its answer or its failure, as an output host’s loading() is while core asks R for a newer output. | [srcts/react/hooks.ts:175](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L175) |

------------------------------------------------------------------------

### useStatus()

> **useStatus**(`core`, `block`):
> [`BlockStatus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#blockstatus)
> \| `undefined`

Defined in:
[srcts/react/hooks.ts:350](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L350)

The block’s status, which the scheduler keeps the same object until it
announces that it changed.

#### Parameters

| Parameter | Type |
|----|----|
| `core` | { `scheduler`: [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`Scheduler`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#scheduler), `"status"` \| `"subscribe"`\>; } |
| `core.scheduler` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`Scheduler`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#scheduler), `"status"` \| `"subscribe"`\> |
| `block` | `string` |

#### Returns

[`BlockStatus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#blockstatus)
\| `undefined`

------------------------------------------------------------------------

### useOutput()

> **useOutput**(`host`): [`OutputSnapshot`](#outputsnapshot)

Defined in:
[srcts/react/hooks.ts:64](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L64)

What the output host holds, for a renderer written in React, which draws
again as the host announces “output”.

#### Parameters

| Parameter | Type |
|----|----|
| `host` | [`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost) |

#### Returns

[`OutputSnapshot`](#outputsnapshot)

------------------------------------------------------------------------

### OutputSnapshot

Defined in:
[srcts/react/hooks.ts:38](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L38)

What an output host holds at one moment. A renderer reads the board
options of its output family through the host’s option(), whose values
change only with the output.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `output` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | The output that the host holds, as its output() gives it. | [srcts/react/hooks.ts:40](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L40) |
|  `body` | `readonly` | [`Blob`](https://developer.mozilla.org/docs/Web/API/Blob) \| `null` | The output’s binary body, as the host’s body() gives it. | [srcts/react/hooks.ts:42](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L42) |
|  `params` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | The parameters that the output was asked with, as the host’s params() gives them. | [srcts/react/hooks.ts:47](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L47) |
|  `loading` | `readonly` | `boolean` | Whether core is asking R for a newer output, as the host’s loading() says. | [srcts/react/hooks.ts:51](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L51) |
|  `error` | `readonly` | [`Condition`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#condition) \| [`CoreFailure`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#corefailure) \| `null` | Why the latest ask failed, as the host’s error() gives it. | [srcts/react/hooks.ts:53](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L53) |

------------------------------------------------------------------------

### useBoard()

#### Call Signature

> **useBoard**(`core`):
> [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board)

Defined in:
[srcts/react/hooks.ts:297](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L297)

The board, which the store keeps the same object until it announces a
change. Given `select`, the hook gives what `select` takes from the
board instead, such as each block’s name. The component then draws again
only where that changes, and not for a change of another part of the
board, such as a block’s state. What `select` takes is plain data:
objects, arrays and values of JSON. The hook compares it by value with
jsonEqual(), and gives the object that it gave before where the new data
is equal to it. A Map or a Set does not do, since jsonEqual() finds any
two of them equal. The function may also read what follows the board,
such as the board actions that core.boardActions.on() offers. The hook
calls an inline `select` again on each render, since it is a new
function each time.

##### Parameters

| Parameter | Type |
|----|----|
| `core` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi), `"store"`\> |

##### Returns

[`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board)

#### Call Signature

> **useBoard**\<`T`\>(`core`, `select`): `T`

Defined in:
[srcts/react/hooks.ts:298](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L298)

The board, which the store keeps the same object until it announces a
change. Given `select`, the hook gives what `select` takes from the
board instead, such as each block’s name. The component then draws again
only where that changes, and not for a change of another part of the
board, such as a block’s state. What `select` takes is plain data:
objects, arrays and values of JSON. The hook compares it by value with
jsonEqual(), and gives the object that it gave before where the new data
is equal to it. A Map or a Set does not do, since jsonEqual() finds any
two of them equal. The function may also read what follows the board,
such as the board actions that core.boardActions.on() offers. The hook
calls an inline `select` again on each render, since it is a new
function each time.

##### Type Parameters

| Type Parameter |
|----------------|
|  `T`           |

##### Parameters

| Parameter | Type |
|----|----|
| `core` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi), `"store"`\> |
| `select` | (`board`) =\> `T` |

##### Returns

`T`

------------------------------------------------------------------------

### useHistory()

> **useHistory**(`core`): `object`

Defined in:
[srcts/react/hooks.ts:328](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L328)

Whether the store’s history holds a step to undo and a step to redo,
whoever took them, as a frontend’s Undo and Redo buttons show it.

#### Parameters

| Parameter | Type |
|----|----|
| `core` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi), `"store"`\> |

#### Returns

| Name | Type | Description | Defined in |
|----|----|----|----|
| `canUndo` | `boolean` | Whether the history holds a step to undo. | [srcts/react/hooks.ts:330](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L330) |
| `canRedo` | `boolean` | Whether the history holds a step to redo. | [srcts/react/hooks.ts:332](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L332) |

------------------------------------------------------------------------

### useNotified()

> **useNotified**(`core`, `about`): readonly
> [`Notification`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notification)\[\]

Defined in:
[srcts/react/hooks.ts:374](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/hooks.ts#L374)

The notifications about the board object given, or every notification of
the board given null, in the order they came: those about a block for
its card, or those about a plugin for the plugin’s UI and for the
section that a frontend draws for it.
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
keeps the same array of them until one comes or goes, so the component
draws them again only then. The board object goes by its kind and its
id, so that a component may give a new object on each render, as
`{ plugin: id }`.

#### Parameters

| Parameter | Type |
|----|----|
| `core` | { `notifications`: [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)\$\$\`"notifications"\`\$\$, `"get"` \| `"subscribe"`\>; } |
| `core.notifications` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)\$\$\`"notifications"\`\$\$, `"get"` \| `"subscribe"`\> |
| `about` | [`BoardObject`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#boardobject) \| `null` |

#### Returns

readonly
[`Notification`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notification)\[\]

## Edits

### runCommand()

#### Call Signature

> **runCommand**(`core`, `id`, `args?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

Defined in:
[srcts/react/edits.ts:19](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/edits.ts#L19)

Runs the command with the args as an edit of the user, through
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
and resolves whether it ran. Where the store or the command registry
refuses it, core tells the user why.

##### Parameters

| Parameter | Type |
|----|----|
| `core` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi), `"commands"`\> |
| `id` | [`CommandId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#commandid) |
| `args?` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

#### Call Signature

> **runCommand**(`core`, `batch`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>

Defined in:
[srcts/react/edits.ts:24](https://github.com/BristolMyersSquibb/blockr.core/blob/0a4b82aa28b3db8cf658233170aeb819570ba6cd/srcts/react/edits.ts#L24)

Runs the commands of the batch in order, as one edit of the user, and
resolves whether they ran.

##### Parameters

| Parameter | Type |
|----|----|
| `core` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi), `"commands"`\> |
| `batch` | readonly [`CommandCall`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#commandcall)\[\] |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`boolean`\>
