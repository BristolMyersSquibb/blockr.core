# Board actions

What a user triggers from a menu, a button or a gesture, which changes
the board through commands, and the menus that offer it.

Import them from `@blockr/core`.

## Actions

### BoardAction

Defined in:
[srcts/actions/actions.ts:150](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L150)

A board action: what a user triggers from a menu, a button or a gesture,
which may gather input and then runs commands of any package, as one
undo step of the user
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#a-board-action>).
The guide to board actions follows how core offers a board action in a
menu and runs it
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html>).

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `id` | `readonly` | `string` | Its id within its package, unique there, and ending in `_action` by convention, so that it does not read as a command’s id, as “remove_block_action”. | [srcts/actions/actions.ts:156](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L156) |
|  `package` | `readonly` | `string` | Its package: blockr.core for core’s own, and the package of the plugin class that lists it otherwise. Core sets it as it registers the board action, as it sets the id of a plugin class, so that a definition leaves it out, as Omit\<BoardAction, “package”\>. A caller names the board action by its id, of the two, as core.id(“blockr.core”, “remove_block_action”). | [srcts/actions/actions.ts:164](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L164) |
|  `label` | `readonly` | `string` | What a menu shows, as “Remove block”. | [srcts/actions/actions.ts:166](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L166) |
|  `icon?` | `readonly` | `string` | SVG markup, as a block class’s icon in the block registry, which a button that offers the board action shows. | [srcts/actions/actions.ts:171](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L171) |
|  `on` | `readonly` | readonly (`"input"` \| `"link"` \| `"option"` \| `"block"` \| `"plugin"` \| `"board"` \| `"stack"` \| `"selection"`)\[\] | The kinds of target that it applies to, which name the menus that offer it. Core hands it an input’s target only where it names “input”. | [srcts/actions/actions.ts:181](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L181) |
|  `category` | `readonly` | `string` | What a menu may order and divide its rows by: core’s “add”, “edit”, “clipboard” or “remove”, or one that packages name, as “export”. | [srcts/actions/actions.ts:186](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L186) |
|  `advanced?` | `readonly` | [`AdvancedModule`](#advancedmodule) | Its advanced action, which holds every option of the board action, and which core shows in a place with enough room. | [srcts/actions/actions.ts:212](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L212) |
|  `role?` | `readonly` | `string` | The role that it plays, as “append_block_role”: an edit that callers rely on, as [`Role`](#role) has it. It plays the role only where the app picks it for the role, or where it is the role’s default and the app picks none. | [srcts/actions/actions.ts:219](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L219) |

#### Methods

##### detail()?

> `optional` **detail**(`board`, `target`): `string` \| `undefined`

Defined in:
[srcts/actions/actions.ts:176](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L176)

What its row in a menu shows beside the label for the target, as Copy
block ID shows the block’s id.

###### Parameters

| Parameter | Type |
|----|----|
| `board` | [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board) |
| `target` | [`Target`](#target) |

###### Returns

`string` \| `undefined`

##### offers()?

> `optional` **offers**(`board`, `target`, `lock`): `boolean`

Defined in:
[srcts/actions/actions.ts:192](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L192)

Whether a menu offers it for the target now, which core asks only for a
target of a kind that [`on`](#property-boardactionon) names. A board
action without it applies to every such target.

###### Parameters

| Parameter | Type |
|----|----|
| `board` | [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board) |
| `target` | [`Target`](#target) |
| `lock` | [`Lock`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#lock) |

###### Returns

`boolean`

##### run()?

> `optional` **run**(`board`, `target`, `core`): readonly
> [`CommandCall`](#commandcall)\[\] \|
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<readonly
> [`CommandCall`](#commandcall)\[\] \| `undefined`\> \| `undefined`

Defined in:
[srcts/actions/actions.ts:199](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L199)

What it does, where it asks the user nothing: the batch to run as one
step of the user, or a promise of it, as for reading the clipboard
first. It returns no batch where it does what it does without commands,
as Copy block ID puts the block’s id on the clipboard.

###### Parameters

| Parameter | Type |
|----|----|
| `board` | [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board) |
| `target` | [`Target`](#target) |
| `core` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) |

###### Returns

readonly [`CommandCall`](#commandcall)\[\] \|
[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<readonly
[`CommandCall`](#commandcall)\[\] \| `undefined`\> \| `undefined`

##### quick()?

> `optional` **quick**(`board`, `target`, `core`):
> [`QuickLevel`](#quicklevel) \|
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`QuickLevel`](#quicklevel)
> \| `undefined`\> \| `undefined`

Defined in:
[srcts/actions/actions.ts:207](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L207)

Its quick action, where it asks the user: the first level of rows that
shows at the trigger, which may wait, as for asking R for a block’s
columns, or none for the target, where the edit takes more picks than
two, as Create link’s on the board. It gives a level wherever the board
action has no advanced action, since nothing would open otherwise.

###### Parameters

| Parameter | Type |
|----|----|
| `board` | [`Board`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#board) |
| `target` | [`Target`](#target) |
| `core` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) |

###### Returns

[`QuickLevel`](#quicklevel) \|
[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`QuickLevel`](#quicklevel)
\| `undefined`\> \| `undefined`

------------------------------------------------------------------------

### Target

> **Target** = { `board`: `true`; } \|
> [`BoardObject`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#boardobject)
> \| { `block`:
> [`BlockId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#blockid);
> `input`: `string`; } \| { `selection`: readonly
> [`BoardObject`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#boardobject)\[\];
> }

Defined in:
[srcts/actions/actions.ts:120](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L120)

What a board action acts on: the board, as the DAG’s canvas offers it,
one board object, as a notification names one, an input of a block, as
the DAG’s handle of an input offers it, or several board objects, as the
DAG’s selection holds them. An input is no board object, since the store
holds no inputs: it is a slot that the block’s class declares. So its
target names the block and the input, as { block: “b”, input: “y” }. A
variadic block’s places are its links, which a target names as it names
any link. Its next place is the input ““, as { block:”b”, input: “” },
since a link with an empty input takes the next place of a variadic
block.

#### Union Members

##### Type Literal

{ `board`: `true`; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `board` | `true` | The board as a whole. | [srcts/actions/actions.ts:123](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L123) |

------------------------------------------------------------------------

[`BoardObject`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#boardobject)

------------------------------------------------------------------------

##### Type Literal

{ `block`:
[`BlockId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#blockid);
`input`: `string`; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `block` | [`BlockId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#blockid) | The block whose input it is. | [srcts/actions/actions.ts:128](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L128) |
| `input` | `string` | The input’s name, or “” for the next place of a variadic block. | [srcts/actions/actions.ts:130](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L130) |

------------------------------------------------------------------------

##### Type Literal

{ `selection`: readonly
[`BoardObject`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#boardobject)\[\];
}

| Name | Type | Description | Defined in |
|----|----|----|----|
| `selection` | readonly [`BoardObject`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#boardobject)\[\] | Several board objects, as a selection holds them. | [srcts/actions/actions.ts:134](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/actions.ts#L134) |

------------------------------------------------------------------------

### CommandCall

Defined in:
[srcts/commands/commands.ts:236](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/commands/commands.ts#L236)

A command of any package, by its id, with its args: one entry of a
batch, as { id: core.id(“blockr.core”, “remove_block”), args: { id: “a”
} }.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `id` | `readonly` | [`CommandId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#commandid) | The command’s id. | [srcts/commands/commands.ts:238](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/commands/commands.ts#L238) |
|  `args?` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | The command’s args, which its schema checks. | [srcts/commands/commands.ts:240](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/commands/commands.ts#L240) |

------------------------------------------------------------------------

### Role

Defined in:
[srcts/actions/roles.ts:52](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/roles.ts#L52)

A role: an edit that callers rely on, which one board action plays in
each app, by default the board action that the role names, or one that
the app picks in the blockr option `board_actions`
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#roles>).
The guide to board actions lists core’s roles, and how core checks the
board action that plays each
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html#roles>).

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `id` | `readonly` | `string` | Global, naming no package, as “append_block_role”. | [srcts/actions/roles.ts:54](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/roles.ts#L54) |
|  `on` | `readonly` | readonly (`"input"` \| `"link"` \| `"option"` \| `"block"` \| `"plugin"` \| `"board"` \| `"stack"` \| `"selection"`)\[\] | The targets of the board action that plays it. | [srcts/actions/roles.ts:56](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/roles.ts#L56) |
|  `default` | `readonly` | `string` | The board action that plays it where the app picks none, one of the board actions of the role’s class, by its id within the class’s package, as “append_block_action”. | [srcts/actions/roles.ts:62](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/roles.ts#L62) |
|  `advanced?` | `readonly` | `true` | Where a caller mounts the advanced action of the board action that plays it, as the Edit board plugin mounts that of Add block. | [srcts/actions/roles.ts:67](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/roles.ts#L67) |

## Quick actions

### QuickLevel

Defined in:
[srcts/actions/quick.ts:72](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L72)

A level of a quick action: its rows, under a title.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `title?` | `readonly` | `string` | The level’s title. | [srcts/actions/quick.ts:74](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L74) |
|  `filter?` | `readonly` | `boolean` | Whether a field narrows the rows as the user types, false unless given. | [srcts/actions/quick.ts:76](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L76) |
|  `picked?` | `readonly` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | What was picked so far, which the level’s open icon hands the advanced action. | [srcts/actions/quick.ts:81](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L81) |
|  `rows` | `readonly` | readonly [`QuickRow`](#quickrow)\[\] | The level’s rows. | [srcts/actions/quick.ts:83](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L83) |

------------------------------------------------------------------------

### QuickRow

> **QuickRow** = { `kind`: `"item"`; `label`: `string`; `heading?`:
> `string`; `icon?`: `string`; `detail?`: `string`; `category?`:
> [`BoardAction`](#boardaction)\[`"category"`\]; `checked?`: `boolean`;
> `pick`(): readonly [`CommandCall`](#commandcall)\[\] \|
> [`QuickLevel`](#quicklevel) \|
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<readonly
> [`CommandCall`](#commandcall)\[\] \| [`QuickLevel`](#quicklevel)\>;
> `advanced?`:
> [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json);
> } \| { `kind`: `"multi"`; `label`: `string`; `choices`: readonly
> `object`\[\]; `apply`(`picked`): readonly
> [`CommandCall`](#commandcall)\[\]; } \| { `kind`: `"text"`; `label`:
> `string`; `value?`: `string`; `check?`(`value`): `string` \|
> `undefined`; `submit`(`value`): readonly
> [`CommandCall`](#commandcall)\[\]; }

Defined in:
[srcts/actions/quick.ts:90](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L90)

A row of a level of a quick action: an item, which the user picks, a
multi, whose choices the user ticks, or a text row, a field, as for a
name.

#### Union Members

##### Type Literal

{ `kind`: `"item"`; `label`: `string`; `heading?`: `string`; `icon?`:
`string`; `detail?`: `string`; `category?`:
[`BoardAction`](#boardaction)\[`"category"`\]; `checked?`: `boolean`;
`pick`(): readonly [`CommandCall`](#commandcall)\[\] \|
[`QuickLevel`](#quicklevel) \|
[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<readonly
[`CommandCall`](#commandcall)\[\] \| [`QuickLevel`](#quicklevel)\>;
`advanced?`:
[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json);
}

| Name | Type | Description | Defined in |
|----|----|----|----|
| `kind` | `"item"` | That the row is an item, which the user picks. | [srcts/actions/quick.ts:93](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L93) |
| `label` | `string` | What the row says. | [srcts/actions/quick.ts:95](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L95) |
| `heading?` | `string` | The heading that the row goes under, as a block class under its category. | [srcts/actions/quick.ts:100](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L100) |
| `icon?` | `string` | Its icon, as SVG markup. | [srcts/actions/quick.ts:102](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L102) |
| `detail?` | `string` | What the row shows at its end. | [srcts/actions/quick.ts:104](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L104) |
| `category?` | [`BoardAction`](#boardaction)\[`"category"`\] | Its category, which is that of its board action in the menu of a target. | [srcts/actions/quick.ts:109](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L109) |
| `checked?` | `boolean` | Whether a tick shows at the item’s start, for an item that offers a pick or a toggle: true for the current pick and for a toggle that is on, and false for another pick and for a toggle that is off. Picking the item runs its pick, as for any item, since the tick only shows what holds. | [srcts/actions/quick.ts:117](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L117) |
| `pick` | () =\> readonly [`CommandCall`](#commandcall)\[\] \| [`QuickLevel`](#quicklevel) \| [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<readonly [`CommandCall`](#commandcall)\[\] \| [`QuickLevel`](#quicklevel)\> | Returns the batch to run, or the next level, either of which may wait. | [srcts/actions/quick.ts:121](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L121) |
| `advanced?` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | What the item’s open icon hands the advanced action. | [srcts/actions/quick.ts:123](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L123) |

------------------------------------------------------------------------

##### Type Literal

{ `kind`: `"multi"`; `label`: `string`; `choices`: readonly
`object`\[\]; `apply`(`picked`): readonly
[`CommandCall`](#commandcall)\[\]; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `kind` | `"multi"` | That the row is a multi, whose choices the user ticks. | [srcts/actions/quick.ts:127](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L127) |
| `label` | `string` | What the row says. | [srcts/actions/quick.ts:129](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L129) |
| `choices` | readonly `object`\[\] | The choices. | [srcts/actions/quick.ts:131](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L131) |
| `apply` | (`picked`) =\> readonly [`CommandCall`](#commandcall)\[\] | Returns the batch that applies the ticks, which core runs as the menu closes, with the ids of the choices ticked then, in their order. | [srcts/actions/quick.ts:143](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L143) |

------------------------------------------------------------------------

##### Type Literal

{ `kind`: `"text"`; `label`: `string`; `value?`: `string`;
`check?`(`value`): `string` \| `undefined`; `submit`(`value`): readonly
[`CommandCall`](#commandcall)\[\]; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `kind` | `"text"` | That the row is a field, as for a name. | [srcts/actions/quick.ts:147](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L147) |
| `label` | `string` | What the field’s label says. | [srcts/actions/quick.ts:149](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L149) |
| `value?` | `string` | What the field holds as the level opens. | [srcts/actions/quick.ts:151](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L151) |
| `check?` | (`value`) =\> `string` \| `undefined` | Says why it refuses a value, or returns undefined for one that it takes. | [srcts/actions/quick.ts:156](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L156) |
| `submit` | (`value`) =\> readonly [`CommandCall`](#commandcall)\[\] | Returns the batch that the value runs. | [srcts/actions/quick.ts:158](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L158) |

## Menus

### MenuOpts

Defined in:
[srcts/types/core-api.ts:909](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L909)

The options of a menu that the menu() of
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)’s
`boardActions` opens: where it opens, what the caller adds to the
batches that it runs, and what core calls when it closes.

#### Properties

| Property | Type | Description | Defined in |
|----|----|----|----|
|  `el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) | The element that the user triggered from, to which the keyboard’s focus returns as the menu closes. | [srcts/types/core-api.ts:914](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L914) |
|  `anchor` | [`DOMRect`](https://developer.mozilla.org/docs/Web/API/DOMRect) | The box at which the menu opens, such as the pointer of a right click. | [srcts/types/core-api.ts:916](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L916) |
|  `advanced?` | (`args`) =\> () =\> `void` | Shows each advanced action that the menu opens in room of the caller’s, in place of the frontend’s place, as the member `advanced` of [`FrontendModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#frontendmodule) does. | [srcts/types/core-api.ts:934](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L934) |

#### Methods

##### extend()?

> `optional` **extend**(`deltas`): readonly
> [`CommandCall`](#commandcall)\[\]

Defined in:
[srcts/types/core-api.ts:922](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L922)

The caller’s commands, which run after each batch in the same step, for
the deltas that the batch will apply, as core.commands.plan() returns
them, such as the position of a block that the batch adds.

###### Parameters

| Parameter | Type |
|----|----|
| `deltas` | readonly [`Delta`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#delta)\[\] |

###### Returns

readonly [`CommandCall`](#commandcall)\[\]

##### notifier()?

> `optional` **notifier**(`notifications`, `action`): `void`

Defined in:
[srcts/types/core-api.ts:928](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L928)

Takes the notification of a batch that the store or the command registry
refuses, or of a `run` that fails, with the board action, in place of
core.

###### Parameters

| Parameter | Type |
|----|----|
| `notifications` | readonly [`Notification`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notification)\[\] |
| `action` | [`BoardAction`](#boardaction) |

###### Returns

`void`

##### closed()?

> `optional` **closed**(): `void`

Defined in:
[srcts/types/core-api.ts:949](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/core-api.ts#L949)

Core calls it once when the menu closes, whatever closed it: a pick,
Escape, a click outside the menu, Tab, or another menu that opens. If
menu() opens no menu, as for a target to which no board action applies,
core calls it at once. So the button that opened the menu says in
`aria-expanded` that the menu is open from its call of menu() until
closed(), as the WAI-ARIA menu button has it
(<https://www.w3.org/WAI/ARIA/apg/patterns/menu-button/>). Core logs
what closed() throws, and goes on with what closed the menu, such as
opening another menu. Another call of menu() or trigger() may close the
caller’s menu, and closed() may open a menu in turn. That menu then
stays open, and the other call opens no menu.

###### Returns

`void`

------------------------------------------------------------------------

### MenuModule

Defined in:
[srcts/actions/module.ts:55](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/module.ts#L55)

What a module that draws the menus of board actions exports as its
default, beside the major of core’s JS API that it was built against, as
`export const api = 1`. The guide to board actions shows how core draws
each menu with the module
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html#the-module-that-draws-menus>).

#### Methods

##### render()

> **render**(`args`): () =\> `void`

Defined in:
[srcts/actions/module.ts:60](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/module.ts#L60)

Draws the open menu at the anchor, and returns what core calls as the
menu closes.

###### Parameters

| Parameter | Type |
|----|----|
| `args` | { `menu`: [`OpenMenu`](#openmenu); `el`: [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement); `anchor`: [`DOMRect`](https://developer.mozilla.org/docs/Web/API/DOMRect); } |
| `args.menu` | [`OpenMenu`](#openmenu) |
| `args.el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `args.anchor` | [`DOMRect`](https://developer.mozilla.org/docs/Web/API/DOMRect) |

###### Returns

() =\> `void`

------------------------------------------------------------------------

### OpenMenu

Defined in:
[srcts/actions/quick.ts:243](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L243)

A menu that core runs by the rules of a quick action, and that draws
nothing, as the module that draws the menu, a
[`MenuModule`](#menumodule), gets it. Each member stands for what the
user does in the menu, and does nothing once the menu has closed. The
rows are those of the level shown, by their index in its rows, whatever
the order in which the module shows them. Core runs the batch that a
pick, a text row or the ticks of a multi give, as one step of the user,
and tells the user why the store or the command registry refused it. No
member relies on `this`, and get() returns the same object until the
menu changes, so that a module in React reads the menu with
`useSyncExternalStore(menu.subscribe, menu.get)`.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `get` | `readonly` | () =\> [`ShownLevel`](#shownlevel) | The level that the menu shows now, the same object until it changes. | [srcts/actions/quick.ts:245](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L245) |
|  `subscribe` | `readonly` | (`fn`) =\> () =\> `void` | Calls fn whenever that changes, and once more as the menu closes. | [srcts/actions/quick.ts:247](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L247) |
|  `pick` | `readonly` | (`row?`) =\> `void` | A click or Enter on a row: it picks an item and submits a text row. Without a row, it is Enter in the filter, which picks the first row left. | [srcts/actions/quick.ts:252](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L252) |
|  `openAdvanced` | `readonly` | (`row?`) =\> `void` | A click on the open icon of an item, by the item’s index, or without one, on the level’s, which closes the menu and opens the advanced action. It does nothing where the item or the level shows no open icon. | [srcts/actions/quick.ts:258](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L258) |
|  `tick` | `readonly` | (`row`, `choice`) =\> `void` | A click on a choice of a multi, by the choice’s id, which ticks or unticks it. | [srcts/actions/quick.ts:263](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L263) |
|  `type` | `readonly` | (`value`, `row?`) =\> `void` | The filter’s text, or with a row, a text row’s value, as the user types. | [srcts/actions/quick.ts:267](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L267) |
|  `escape` | `readonly` | () =\> `void` | Escape. | [srcts/actions/quick.ts:269](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L269) |
|  `close` | `readonly` | () =\> `void` | A click outside the menu, or Tab, which applies the ticks of a multi. | [srcts/actions/quick.ts:271](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L271) |

------------------------------------------------------------------------

### ShownLevel

Defined in:
[srcts/actions/quick.ts:165](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L165)

A level as the menu shows it now, which the module that draws the menu
draws.

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `id` | `readonly` | `number` | A number of its own, which another level that shows in its place does not have, so that a view draws that level afresh. | [srcts/actions/quick.ts:170](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L170) |
|  `label` | `readonly` | `string` | What names the level to assistive technology: its title, or else the label of the board action whose quick action it is, or “Board actions” for the menu of a target. | [srcts/actions/quick.ts:176](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L176) |
|  `title?` | `readonly` | `string` | The level’s title. | [srcts/actions/quick.ts:178](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L178) |
|  `filter?` | `readonly` | `string` | The filter’s text, where the level has a filter. | [srcts/actions/quick.ts:180](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L180) |
|  `advanced` | `readonly` | `boolean` | Whether the level shows the open icon, as it does where the board action has an advanced action. | [srcts/actions/quick.ts:185](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L185) |
|  `back` | `readonly` | `boolean` | Whether Escape goes back a level, rather than closing the menu. | [srcts/actions/quick.ts:187](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L187) |
|  `loading` | `readonly` | `boolean` | Whether a promise of quick, pick or run is pending. | [srcts/actions/quick.ts:189](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L189) |
|  `error?` | `readonly` | `string` | The message that such a promise rejected with, or that a fault of the board action’s package gave. | [srcts/actions/quick.ts:194](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L194) |
|  `rows` | `readonly` | readonly [`ShownRow`](#shownrow)\[\] | The rows that the filter leaves, without their functions, and a multi with the choices that it leaves. | [srcts/actions/quick.ts:199](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L199) |

------------------------------------------------------------------------

### ShownRow

> **ShownRow** =
> [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`Extract`](https://www.typescriptlang.org/docs/handbook/utility-types.html#extracttype-union)\<[`QuickRow`](#quickrow),
> [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`"kind"`,
> `"item"`\>\>, `"pick"` \| `"advanced"`\> & `object` \|
> [`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`Extract`](https://www.typescriptlang.org/docs/handbook/utility-types.html#extracttype-union)\<[`QuickRow`](#quickrow),
> [`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`"kind"`,
> `"multi"`\>\>, `"apply"`\> \| { `kind`: `"text"`; `label`: `string`;
> `value`: `string`; `refusal?`: `string`; }

Defined in:
[srcts/actions/quick.ts:207](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L207)

A row as the menu shows it now: an item without its functions, a multi
whose choices say whether each is ticked now, and a text row with its
value now.

#### Union Members

[`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`Extract`](https://www.typescriptlang.org/docs/handbook/utility-types.html#extracttype-union)\<[`QuickRow`](#quickrow),
[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`"kind"`,
`"item"`\>\>, `"pick"` \| `"advanced"`\> & `object`

------------------------------------------------------------------------

[`Omit`](https://www.typescriptlang.org/docs/handbook/utility-types.html#omittype-keys)\<[`Extract`](https://www.typescriptlang.org/docs/handbook/utility-types.html#extracttype-union)\<[`QuickRow`](#quickrow),
[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`"kind"`,
`"multi"`\>\>, `"apply"`\>

------------------------------------------------------------------------

##### Type Literal

{ `kind`: `"text"`; `label`: `string`; `value`: `string`; `refusal?`:
`string`; }

| Name | Type | Description | Defined in |
|----|----|----|----|
| `kind` | `"text"` | That the row is a field, as for a name. | [srcts/actions/quick.ts:218](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L218) |
| `label` | `string` | What the field’s label says. | [srcts/actions/quick.ts:220](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L220) |
| `value` | `string` | What the field holds now. | [srcts/actions/quick.ts:222](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L222) |
| `refusal?` | `string` | Why its check refuses the value, once the user has tried to submit it. | [srcts/actions/quick.ts:226](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/quick.ts#L226) |

## Advanced actions

### AdvancedModule

Defined in:
[srcts/actions/advanced.ts:105](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/advanced.ts#L105)

What the module of an advanced action exports as its default, beside the
major of core’s JS API that it was built against, as
`export const api = 1`: a module that holds every option of its board
action, as the block picker holds a new block’s class, id, name and
input, and that core shows in a place with enough room
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#the-advanced-action>).
It meets the contract of a UI module, with
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
in place of a host
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract>).
The guide to board actions shows where core shows an advanced action,
and what done() does
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html#advanced-actions>).

#### Methods

##### render()

> **render**(`args`):
> [`Rendered`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#rendered)

Defined in:
[srcts/actions/advanced.ts:114](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/actions/advanced.ts#L114)

Draws the advanced action in `el`, and returns its cleanup, at once or
once it resolves. Core calls it with the element,
[CoreApi](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
the target, a signal, which aborts as core unmounts the module, and
done(). Opened from the open icon of a quick action, it gets `picked`
and `filter` too.

###### Parameters

| Parameter | Type | Description |
|----|----|----|
| `args` | { `el`: [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement); `core`: [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi); `target`: [`Target`](#target); `picked?`: [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json); `filter?`: `string`; `signal`: [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal); `done`: (`calls?`, `opts?`) =\> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>; } | \- |
| `args.el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) | \- |
| `args.core` | [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi) | \- |
| `args.target` | [`Target`](#target) | \- |
| `args.picked?` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) | What the open icon handed it: the level’s `picked` or the item’s `advanced`, and the text in the level’s filter. |
| `args.filter?` | `string` | \- |
| `args.signal` | [`AbortSignal`](https://developer.mozilla.org/docs/Web/API/AbortSignal) | \- |
| `args.done` | (`calls?`, `opts?`) =\> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\> | Runs the batch as one step of the user and ends the advanced action, or with no batch only ends it, and rejects where the batch is refused. It needs no `this`, so that a module may take it out of its args. |

###### Returns

[`Rendered`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#rendered)
