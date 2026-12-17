# Board

The board that the client holds, as plain data, and the ids by which it
names its objects.

Import them from `@blockr/core`.

## Objects

### Board

Defined in:
[srcts/types/board.ts:115](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L115)

A board has no class of its own. What a package adds to a board, such as
the dock’s views, is the state of one of its plugins, under the package
and the id of the plugin’s class in [`plugins`](#property-boardplugins),
which core carries without reading it.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `id` | `readonly` | `string` | The board’s id, with which the name of a file that the client saves it to starts. | [srcts/types/board.ts:120](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L120) |
|  `name` | `readonly` | `string` | The board’s name, as a frontend shows it. | [srcts/types/board.ts:122](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L122) |
|  `blocks` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<[`BlockId`](#blockid), [`Block`](#block)\>\> | Its blocks, by their ids. | [srcts/types/board.ts:124](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L124) |
|  `links` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<[`LinkId`](#linkid), [`Link`](#link)\>\> | Its links, by their ids. | [srcts/types/board.ts:126](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L126) |
|  `stacks` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<[`StackId`](#stackid), [`Stack`](#stack)\>\> | Its stacks, by their ids. | [srcts/types/board.ts:128](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L128) |
|  `options` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\>\>\> | Each board option’s value by the package that lists the board option and then by the board option’s id within it, as `{ "blockr.core": { n_rows: 50 } }`. | [srcts/types/board.ts:134](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L134) |
|  `plugins` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\>\>\> | The state of each plugin whose class has `state`, by the package of the plugin’s class and then by the class’s id within it, in the shape that the class’s schema gives, as { “blockr.dag”: { dag_plugin: { positions: {} } } }. The app says which plugins run, so the board holds nothing for a plugin whose class keeps no state. | [srcts/types/board.ts:142](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L142) |

------------------------------------------------------------------------

### Block

Defined in:
[srcts/types/board.ts:146](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L146)

A block, one instance of a block class, as the board holds it.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `registry_id` | `readonly` | [`RegistryId`](#registryid) | Its class’s registry id. | [srcts/types/board.ts:148](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L148) |
|  `state` | `readonly` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> | Its block state: its values for the formals of its class’s `expr`, as `{ n: 6 }`. | [srcts/types/board.ts:153](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L153) |
|  `name` | `readonly` | `string` | Its name, as the user sees it, as “Head”. | [srcts/types/board.ts:155](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L155) |
|  `locked` | `readonly` | `boolean` \| `null` | Its lock, which fixes its state where the board lock is on: true locks the block, false leaves it open, and null follows the board lock, so that the board lock locks the block. The store’s locked() says which blocks a lock fixes, so that no frontend reads null as open. | [srcts/types/board.ts:162](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L162) |

------------------------------------------------------------------------

### Link

Defined in:
[srcts/types/board.ts:166](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L166)

A link, which feeds the result of one block into a data input of
another.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `from` | `readonly` | `string` | The block whose result it carries. | [srcts/types/board.ts:168](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L168) |
|  `to` | `readonly` | `string` | The block whose data input it feeds. | [srcts/types/board.ts:170](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L170) |
|  `input` | `readonly` | `string` | The input of the target it feeds, empty for a positional link into a variadic block. | [srcts/types/board.ts:175](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L175) |

------------------------------------------------------------------------

### Stack

Defined in:
[srcts/types/board.ts:179](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L179)

A stack, which groups blocks of the board under a name.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `name` | `readonly` | `string` | Its name, as the user sees it. | [srcts/types/board.ts:181](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L181) |
|  `blocks` | `readonly` | readonly `string`\[\] | Its blocks, in its order. | [srcts/types/board.ts:183](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L183) |
|  `color` | `readonly` | `string` \| `null` | The colour that frontends draw the stack in, a hex colour of six digits such as “#66c2a5”, or null for none. A frontend draws a stack without a colour in a default of its own. | [srcts/types/board.ts:192](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L192) |

------------------------------------------------------------------------

### Lock

Defined in:
[srcts/protocol/messages.ts:165](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/protocol/messages.ts#L165)

The locks that the app sets, each true where the app sets it: the board
lock, the blockr option `locked`, which fixes what a board holds but its
blocks’ state, its board options and its plugins’ state, and the load
lock, the blockr option `lock_load`, which fixes the app to its opening
board. Each block’s `locked` says whether the board lock leaves the
block open.

#### Properties

| Property | Type | Description | Defined in |
|----|----|----|----|
|  `board` | `boolean` | Whether the board lock is on. | [srcts/protocol/messages.ts:167](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/protocol/messages.ts#L167) |
|  `load` | `boolean` | Whether the load lock is on. | [srcts/protocol/messages.ts:169](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/protocol/messages.ts#L169) |

## Ids

### BoardObject

> **BoardObject** = { `block`: [`BlockId`](#blockid); } \| { `link`:
> [`LinkId`](#linkid); } \| { `stack`: [`StackId`](#stackid); } \| {
> `option`: [`OptionId`](#optionid); } \| { `plugin`:
> [`PluginClassId`](#pluginclassid); }

Defined in:
[srcts/types/core-api.ts:538](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L538)

A board object, by its id: a block, a link, a stack, a board option, or
one of the app’s plugins, by the id of its class.

#### Union Members

##### Type Literal

{ `block`: [`BlockId`](#blockid); }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `block` | [`BlockId`](#blockid) | A block, by its id. | [srcts/types/core-api.ts:541](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L541) |

------------------------------------------------------------------------

##### Type Literal

{ `link`: [`LinkId`](#linkid); }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `link` | [`LinkId`](#linkid) | A link, by its id. | [srcts/types/core-api.ts:545](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L545) |

------------------------------------------------------------------------

##### Type Literal

{ `stack`: [`StackId`](#stackid); }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `stack` | [`StackId`](#stackid) | A stack, by its id. | [srcts/types/core-api.ts:549](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L549) |

------------------------------------------------------------------------

##### Type Literal

{ `option`: [`OptionId`](#optionid); }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `option` | [`OptionId`](#optionid) | A board option, by its id. | [srcts/types/core-api.ts:553](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L553) |

------------------------------------------------------------------------

##### Type Literal

{ `plugin`: [`PluginClassId`](#pluginclassid); }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `plugin` | [`PluginClassId`](#pluginclassid) | One of the app’s plugins, by the id of its class. | [srcts/types/core-api.ts:557](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L557) |

------------------------------------------------------------------------

### BlockId

> **BlockId** = `string`

Defined in:
[srcts/types/board.ts:11](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L11)

A block’s id, unique among the blocks of the board, as “calm_heron”.

------------------------------------------------------------------------

### LinkId

> **LinkId** = `string`

Defined in:
[srcts/types/board.ts:13](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L13)

A link’s id, unique among the links of the board.

------------------------------------------------------------------------

### StackId

> **StackId** = `string`

Defined in:
[srcts/types/board.ts:15](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L15)

A stack’s id, unique among the stacks of the board.

------------------------------------------------------------------------

### OptionId

> **OptionId** = [`Id`](#id)

Defined in:
[srcts/types/board.ts:107](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L107)

A board option’s id: the package that lists the board option in R, with
the module that defines it, and the board option’s id within the
package, as `{ package: "blockr.core", id: "n_rows" }`. Two packages may
each list a board option of one id, as two may each define a block class
of one id.

------------------------------------------------------------------------

### Id

> **Id**\<`P`\> = `object`

Defined in:
[srcts/types/board.ts:48](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L48)

What a package defines, such as a block class, a plugin class, a
renderer, a module that it offers other packages, a command, a board
action or a board option, named by the package and by the id within that
package, as `{ package: "blockr.core", id: "head_block" }`. The package
is null only for what an app script defines: a block class, or a
renderer whose module the script serves. Core makes one object for each
pair, so two that name the same are the same object, which ===, a Set
and a Map compare as they compare strings. A package gets that object
from
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
id(). The brand, which only core gives, keeps a record written by hand,
which would be another object, from passing for one. Every function of
core’s takes an id as such an object, and gives one. Only JSON holds an
id as a plain record: a JSON board, as
[`JsonBlock`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#jsonblock)
has it, R’s reply to `hello`, the args of a command and the state of a
plugin. What reads JSON makes an Id of each record, as the store does as
a board opens, and so does a package that reads a plugin’s state. Code
that gets no `core` checks a record with isIdRecord(), and names an id
in a message with idText(), as core’s messages do, both of
`@blockr/core/ids`. The brand exists only for the type checker, so that
one serializes as `{ "package": "blockr.core", "id": "head_block" }`,
and an Id is a Json, which code may put where JSON goes, as in the args
of a command.

#### Type Parameters

| Type Parameter                    | Default type |
|-----------------------------------|--------------|
|  `P` *extends* `string` \| `null` | `string`     |

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `package` | `readonly` | `P` | The package that defines it, or null for what an app script defines. | [srcts/types/board.ts:50](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L50) |
|  `id` | `readonly` | `string` | Its id within the package, as “head_block”. | [srcts/types/board.ts:52](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L52) |

------------------------------------------------------------------------

### PluginClassId

> **PluginClassId** = [`Id`](#id)

Defined in:
[srcts/types/board.ts:64](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L64)

A plugin class’s id: the package that lists the class in R, with the
module whose default export the class is, and the class’s id within the
package, as { package: “blockr.dag”, id: “dag_plugin” }. An app runs at
most one plugin of each class, so the id of its class identifies a
plugin.

------------------------------------------------------------------------

### RegistryId

> **RegistryId** = [`Id`](#id)\<`string` \| `null`\>

Defined in:
[srcts/types/board.ts:71](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L71)

A block class’s id in the block registry: the package that defines the
class, or null for one that an app script defines, and the id that
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
takes, as { package: “blockr.core”, id: “head_block” }.

------------------------------------------------------------------------

### RendererId

> **RendererId** = [`Id`](#id)\<`string` \| `null`\>

Defined in:
[srcts/types/board.ts:78](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L78)

A renderer’s id: the package of its module, or null for one whose module
an app script serves, and the name that
[`new_renderer()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_renderer.md)
takes, as { package: “blockr.core”, id: “table_output” }.

------------------------------------------------------------------------

### ModuleId

> **ModuleId** = [`Id`](#id)

Defined in:
[srcts/types/board.ts:85](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L85)

The id of a module that a package offers other packages’ UIs, as core’s
controls: the package and the module’s id within it, as { package:
“blockr.core”, id: “controls” }.

------------------------------------------------------------------------

### CommandId

> **CommandId** = [`Id`](#id)

Defined in:
[srcts/types/board.ts:91](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L91)

A command’s id: the package that registered it and its id within the
package, as { package: “blockr.core”, id: “remove_block” }.

------------------------------------------------------------------------

### BoardActionId

> **BoardActionId** = [`Id`](#id)

Defined in:
[srcts/types/board.ts:98](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/board.ts#L98)

A board action’s id: the package of the plugin class that lists it, or
blockr.core for core’s own, and its id within the package, as { package:
“blockr.core”, id: “rename_action” }.
