# Board actions

A board action is what a user triggers from a menu, a button or a
gesture. It may ask the user something, and then runs a batch of
commands of any package, as one step of the user. This guide explains
how core registers board actions, how a menu offers them, how core runs
a quick action and an advanced action, and how a role lets an app swap
one board action for another. The guide [Editing the
board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/editing-the-board.md)
follows the batch of a board action through the command registry and the
store.

The design page [Board
actions](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16)
gives how board actions behave. Their source is in
[`srcts/actions/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/actions),
and the comment at the head of each file says what the file does. Their
main tests are in
[`actions.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/actions.test.ts),
and the tests of each other file sit beside it ([The
modules](#the-modules)).

## A board action

A board action is an object with these members
([`BoardAction`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#boardaction)):

| Member | What it holds |
|----|----|
| `id` | Its id within its package, ending in `_action` by convention, as `remove_block_action`. Core sets its `package` as it registers it. |
| `label` | What a menu shows, as “Remove block”. |
| `icon` | SVG markup, which its row in a menu and a toolbar’s button show. |
| `detail()` | What its row shows beside the label for the target, as Copy block ID shows the block’s id. |
| `on` | The kinds of target that it applies to, which name the menus that offer it. |
| `category` | What a menu orders and divides its rows by: “add”, “edit”, “clipboard”, “remove”, or one that a package names. |
| `offers()` | Whether a menu offers it for the target now. |
| `run()` | What it does where it asks the user nothing: the batch to run, or a promise of it. |
| `quick()` | Its quick action, which shows at the trigger. |
| `advanced` | Its advanced action, a module that core shows in a place with enough room. |
| `role` | The role that it plays, as `remove_block_role`. |

A board action has `run()` where it asks the user nothing, as Remove
block does. Otherwise it has a quick action, an advanced action or both,
and no `run()`. Written out without its icon and the helpers of its
source, core’s Remove block reads:

``` ts
{
  id: "remove_block_action",
  label: "Remove block",
  on: ["block"],
  category: "remove",
  offers: (board, target, lock) => !lock.board && "block" in target && Object.hasOwn(board.blocks, target.block),
  run: (_board, target, core) =>
    "block" in target ? [{ id: core.id("blockr.core", "remove_block"), args: { id: target.block } }] : undefined,
  role: "remove_block_role",
}
```

A board action changes the board only through commands, and runs each
batch as one step of the user. So one undo takes back what a board
action did.

### Targets

A target is what a board action acts on
([`Target`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#target)):

| Target | As | Its kind in `on` |
|----|----|----|
| The board | `{ board: true }` | `board` |
| A block, a link, a stack, a board option or a plugin | `{ block: "a" }` | `block`, `link`, `stack`, `option` or `plugin` |
| An input of a block | `{ block: "b", input: "y" }` | `input` |
| A selection | `{ selection: [{ block: "a" }, { link: "l" }] }` | `selection` |

An input is no board object, since the store holds no inputs: it is a
slot that the block’s class declares. The next place of a variadic block
is the input ““, as `{ block: "b", input: "" }`. Core hands a board
action only targets of the kinds that its `on` names. Core holds what
the user selected in
[`CoreApi.selection`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiselection),
which a plugin that selects board objects sets.

## Registering board actions

Core creates the board actions for each board that opens, with
`createBoardActions()` of
[`actions.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/actions.ts).
It registers them in this order:

1.  Core registers its own board actions, in the order of their table
    ([Core’s board actions](#cores-board-actions)), and its roles.
2.  As core registers the class of each of the app’s plugins, it
    registers the board actions that the class lists in
    [`boardActions`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#property-pluginclassboardactions),
    and the roles that it lists in
    [`roles`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#property-pluginclassroles).
3.  Once every module is registered, core chooses the board action that
    plays each role ([Roles](#roles)).

Core refuses the whole class where one of its board actions breaks a
rule, and then opens no board ([Starting the
page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#what-the-page-shows-where-core-cannot-start)).
A board action breaks a rule where it has the id of another board action
of its package, an empty `on`, `run()` beside a quick action or an
advanced action, or none of the three.

## Menus

A package that opens a menu names only the target, and core decides
which board actions the menu offers ([The menus of board
objects](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#the-menus-of-board-objects)).
So a board action that one package registers shows in the menus that
every package opens. A click on the menu button of block `a`’s card, in
core’s basic frontend, opens the block’s menu in these steps:

1.  The card calls
    `core.boardActions.menu({ block: "a" }, { el, anchor, closed })`,
    with the button as `el`, the button’s box as `anchor`, and a
    `closed()` of its own.
2.  Core keeps each board action whose `on` names blocks, and whose
    `offers()` passes for block `a` or which has none.
3.  Core closes the menu that is open, if any, since it shows one menu
    at a time, and calls the `closed()` that the caller of that menu
    gave.
4.  Core opens a menu at the anchor, with a row for each board action
    that it kept, and the module that draws menus draws it ([The module
    that draws menus](#the-module-that-draws-menus)). The card’s button
    then says in `aria-expanded` that the menu is open.
5.  The user picks a row. Core runs the board action’s `run()`, or shows
    its quick action as the menu’s next level. Where the board action
    has no quick action for the target, core opens its advanced action.
6.  When the menu closes, by a pick, Escape, a click outside the menu or
    Tab, core calls the card’s `closed()`. The button then says in
    `aria-expanded` that the menu is closed.

The method `on()` of
[`CoreApi.boardActions`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiboardactions)
gives the board actions that a menu of a target offers. It gives core’s
first, in the order of their table, then each package’s, in the order of
the app’s plugins and as its class lists them. Of the board actions that
name a role, it gives only the one that plays the role, in the place of
the role’s default. A menu leaves out a board action whose `offers()`
fails, rather than greying it out. Under the board lock, every one of
core’s board actions but Copy block ID fails its `offers()`. Where no
board action applies to the target,
[`menu()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiboardactions)
opens nothing.

The caller of
[`menu()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiboardactions)
and `trigger()` gives these options
([`MenuOpts`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#menuopts)):

| Option | What it does |
|----|----|
| `el` | The element that the user triggered from. The keyboard’s focus returns to it as the menu closes. |
| `anchor` | Where the menu opens, such as the point of a right click. Where `trigger()` gets none, the menu opens at the box of `el`. |
| `extend()` | Adds the caller’s commands to the batch that the user picks. Core hands it the deltas that the batch will apply, as `core.commands.plan()` gives them, and runs what it returns at the end of the batch, in the same step. |
| `notifier()` | Takes the notification of a batch that is refused, or of a `run()` that fails, with the board action, in place of core. |
| `advanced()` | Shows the advanced actions that the menu opens in room of the caller’s, in place of the frontend’s place. |
| `closed()` | Only `menu()` takes it. Core calls it once when the menu closes, whatever closed it, and at once if `menu()` opens no menu. So the button that opened the menu says in `aria-expanded` whether the menu is open, as the [WAI-ARIA menu button](https://www.w3.org/WAI/ARIA/apg/patterns/menu-button/) has it. |

The menus of the Edit board plugin give a notifier and a place of their
own, so that the plugin says why an edit was refused below the table or
the bar whose menu ran it, and shows the advanced action that a row’s
menu opens in the row ([Core’s Edit board
plugin](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#cores-edit-board-plugin)).
The DAG gives `extend()`, so that what a board action adds starts at the
point where the user opened the menu.

## Triggering a board action

A button or a gesture triggers a board action directly, with the method
`trigger()` of
[`CoreApi.boardActions`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiboardactions).
It names the board action by its id, or by the id of the role that it
plays. For a board action that asks the user nothing, core takes these
steps, in `trigger()` of
[`actions.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/actions.ts):

1.  Core looks the board action up by its id, or finds the board action
    that plays the role.
2.  Core runs nothing where a menu of the target would not offer the
    board action, as under the board lock.
3.  Core calls the board action’s `run()` with the board, the target and
    `CoreApi`, and waits for the batch where `run()` returns a promise
    of it.
4.  Where the caller gives `extend()`, core plans the batch, hands
    `extend()` its deltas, and adds the commands that `extend()` returns
    to the end of the batch.
5.  Core runs the batch as one step of the user, through the command
    registry of `CoreApi`.

The promise of `trigger()` resolves once the batch has run, and rejects
with the refusal. For a board action with a quick action, `trigger()`
opens the quick action as a menu at the anchor. It resolves once the
menu has closed and the batch of the row that the user picked has run.
For a board action with an advanced action alone, `trigger()` opens the
advanced action, and resolves once the advanced action ends.

## Quick actions

A quick action is a level of rows that shows at the trigger, in which a
row may open a further level at the same spot
([`QuickLevel`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#quicklevel)).
The rows come in three kinds
([`QuickRow`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#quickrow)):

- An item, which the user picks. Its `pick()` returns the batch to run
  or the next level, or a promise of either.
- A multi, whose choices the user ticks. Its
  [`apply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#quickrow)
  returns the batch that applies the ticks as the menu closes.
- A text row, a field, as for a name. Its `check()` refuses a value in
  place, and its `submit()` returns the batch of the value.

Core runs every menu by the rules of a quick action, in `openMenu()` of
[`quick.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/quick.ts),
which draws nothing:

- Picking an item whose `pick()` returns a batch closes the menu, and
  core runs the batch as one step of the user.
- Picking an item whose `pick()` returns a level shows that level in
  place of the menu’s, at the same spot. Escape goes back a level, or
  closes the menu from its first level.
- A multi applies its ticks as the menu closes by a click outside it or
  by Tab, where they differ from what it picked before. It drops them on
  Escape.
- A text row refuses a value in place, with what its `check()` returns,
  once the user has tried to submit it. It submits on Enter.
- A level with a filter narrows its rows by their labels and details as
  the user types, and Enter picks the first item left.
- While a promise of `quick()` or `pick()` is pending, the menu shows
  that it is loading. Where the promise rejects, the menu shows the
  error’s message in place of the rows.
- Where the board action has an advanced action, each level shows the
  open icon. A click on it closes the menu and opens the advanced
  action, with the level’s `picked` or the item’s `advanced`, and with
  the filter’s text.

A function of a quick action that throws, or returns what is no level or
no batch, is a fault of the board action’s package. Core logs it at
error, and the menu shows the message in place of the rows. A board
action’s `run()` and a multi’s
[`apply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#quickrow)
run after the menu has closed. So core tells the user of their faults
through a notification of the code `board_action_failed`.

### The module that draws menus

The module that the blockr option `board_action_menu` names draws every
menu
([`MenuModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#menumodule),
[`module.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/module.ts)).
It is core’s own menu, the module `board_action_menu` of blockr.core,
unless the app names another ([Core’s menu](#cores-menu)). Core draws
each menu with the module in these steps:

1.  Core calls the module’s `render()` with the open menu
    ([`OpenMenu`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#openmenu)),
    the element that the user triggered from, and the box at which the
    menu opens.
2.  The module draws the level that the menu’s
    [`get()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#property-openmenuget)
    returns, and draws it again whenever the menu’s `subscribe()` calls
    back.
3.  The module calls a member of the menu for each thing that the user
    does, such as `pick()` for a click on a row.
4.  Core calls the functions of the board action’s rows, and runs the
    batch that they return.
5.  As the menu closes, core calls the function that `render()`
    returned, and gives the keyboard’s focus back to the element that
    the user triggered from.

So the module never sees a board action’s functions and never runs a
command. An app that draws with a UI kit other than blockr.ui’s swaps
only the look of the menus. Core loads the module as each board opens.
It opens no board where the blockr option names a module that no package
offers, that fails to load, or whose default export has no `render()`.
Where `render()` throws for a menu, core closes the menu and raises a
notification of the code `module_failed`.

## Advanced actions

An advanced action is a module that holds every option of its board
action, as the block picker holds a new block’s class, id, name and
input
([`AdvancedModule`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#advancedmodule)).
Core renders it with the element, `CoreApi`, the target, a signal and
`done()`. Opened from an open icon, it also gets what the level or the
item picked, and the filter’s text. It runs nothing before the user
applies it. Then it hands all of its edits to `done()` as one batch,
which runs as one step.

Core shows an advanced action in the first of these places that is given
([`advanced.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/advanced.ts)):

1.  The `advanced()` that the caller of
    [`menu()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiboardactions)
    or `trigger()` gives.
2.  The member
    [`advanced()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#frontendmoduleadvanced)
    of the frontend’s module, as the dock shows an advanced action in
    its sidebar.
3.  Core’s dialog, a modal dialog of blockr.ui that is at least 420 px
    wide
    ([`dialog.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/dialog.tsx)).

A call of `done()` ends the advanced action in these steps:

1.  Where the advanced action hands `done()` no batch, or an empty one,
    core runs nothing.
2.  Otherwise, if the caller gives `extend()`, core plans the batch and
    hands `extend()` its deltas.
3.  Core runs the batch as one step of the user, with the commands that
    `extend()` returns at its end.
4.  Where the command registry or the store refuses the batch, `done()`
    rejects, and the advanced action stays open, so that it shows why
    close to the button that applied it.
5.  Otherwise core unmounts the advanced action, and calls the function
    that the place returned. The place then closes.

Core ends an advanced action when a board object that its target names
leaves the board, as a `done()` without a batch does. If the board
object has left by the time core comes to render the advanced action,
core renders nothing, and ends it in the same way. An advanced action
ends once, and a `mount()` of its place after the end renders nothing.

Core renders the advanced action once the work in which the place called
`mount()` is done. It unmounts the advanced action once the work is done
in which the place called `close()` or the cleanup that `mount()`
returned. So a place may call them wherever it draws, from a React
effect too.

A plugin may render an advanced action in room of its own, with the
method `mountAdvanced()` of
[`CoreApi.boardActions`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiboardactions).
There `done()` runs the batch, and core renders the advanced action
again, ready for the next edit. So the Edit board plugin keeps the block
picker of Add block in a section of its own. Core waits in the same way
when a plugin calls `mountAdvanced()` or its cleanup. Core’s runtime
loads the forms of its own advanced actions only as it first renders
one, from the board file of its build.

## Roles

A role is an edit that callers rely on, which one board action plays in
each app
([`Role`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#role),
[`roles.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/roles.ts)).
A caller that relies on the edit triggers the role by the role’s id,
rather than a board action by its id. So an app may swap the board
action that plays a role for one drawn with another UI kit, and every
caller meets the app’s pick. The id of a role names no package, and ends
in `_role` by convention, as `append_block_role`.

In each app, the board action that plays a role is the one that the
blockr option `board_actions` picks for the role, or else the role’s
default:

``` r

options(blockr.board_actions = list(
  append_block_role = list(package = "mykit", id = "append_block_action")
))
```

Core checks that callers can reach the board action that plays each
role, by three rules, in `checkedPlayer()` of
[`roles.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/roles.ts):

- The board action names the role in its `role`.
- Its `on` names the role’s targets alone.
- It has an advanced action where the role has `advanced`, since callers
  mount the advanced action of such a role.

Core checks the default of a role as it registers the role, and the
app’s pick once every module is registered. Where a pick fails the
check, core opens no board, and the page names the pick, the role and
what failed. Core trusts what the board action that plays a role does,
and does not check its batches. A package’s tests show that its board
action keeps the role’s contract: they trigger the role through the
`CoreApi` for tests, and read the board after.

Core’s roles, each with the targets of the board action that plays it
and the edit that callers rely on:

| Role | On | The edit |
|----|----|----|
| `add_block_role` | The board | Adds a block on its own. Callers mount its advanced action. |
| `append_block_role` | A block | Adds a block that takes the block’s result, through a link from it. |
| `prepend_block_role` | A block or an input | Adds a block that feeds the block, through a link into one of its inputs, or into the input. |
| `insert_block_role` | A link | Adds a block on the link, which then comes from the new block. |
| `add_link_role` | A block, an input or the board | Adds a link that starts or ends at the block, or any link on the board. Callers mount its advanced action. |
| `add_stack_role` | A block, a selection or the board | Adds a stack of exactly the blocks that the target holds, or of any blocks on the board. Callers mount its advanced action. |
| `rename_role` | A block or a stack | Renames the block or the stack. |
| `edit_link_role` | A link | Changes the link, its ends, its input or its place among the links into its block. |
| `edit_inputs_role` | A block | Changes the links into the block’s inputs: removes, changes, adds and moves any number of them. |
| `edit_stack_role` | A stack | Changes the stack, its name, its colour or its blocks. |
| `add_to_stack_role` | A block or a selection | Puts the blocks into a stack that the board holds, where no stack holds one of them. |
| `move_to_stack_role` | A block or a selection | Moves the blocks into a stack that the board holds, where a stack holds one of them. |
| `remove_from_stack_role` | A block or a selection | Takes the blocks out of the stacks that hold them. |
| `remove_block_role`, `remove_link_role`, `remove_stack_role` | A block, a link or a stack | Removes the block, the link or the stack. |
| `remove_selected_role` | A selection | Removes every link, block and stack of the selection. |

## Core’s board actions

Core registers these board actions under blockr.core, in this order, in
which a menu shows them within each category
([`core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/core.ts)):

| Board action | On | Quick action | Advanced action |
|----|----|----|----|
| Add block, `add_block_action` | The board | A filter, and a row for each block class under its category | The block picker |
| Append block, `append_block_action` | A block | The block classes that have an input | The block picker, after the block |
| Prepend block, `prepend_block_action` | A block with an input that no link feeds, or such an input | The block classes | The block picker, before the block |
| Insert block, `insert_block_action` | A link | The block classes that have an input | The block picker, on the link |
| Create link, `add_link_action` | A block, an input or the board | On a block or an input, the blocks that a new link can join without closing a cycle. On the board none, so that its row opens the form at once. | The form of a link |
| Create stack, `add_stack_action` | A block, a selection or the board | A text row with the new stack’s name | The form of a stack |
| Rename, `rename_action` | A block or a stack | A text row with the name | None |
| Edit link, `edit_link_action` | A link | Change source…, Move to input… and Rename input… | The form of a link |
| Edit inputs, `edit_inputs_action` | A block whose class has inputs | None | The block’s inputs, each with its source, in their order |
| Edit stack, `edit_stack_action` | A stack | Colour… and Blocks… | The form of a stack |
| Add to stack, `add_to_stack_action` | A block or a selection, where no stack holds one of the blocks | The board’s stacks | None |
| Move to stack, `move_to_stack_action` | A block or a selection, where a stack holds one of the blocks | The board’s stacks that do not hold every one of the blocks | None |
| Remove from stack, `remove_from_stack_action` | A block or a selection, where a stack holds one of the blocks | None, since it acts at once | None |
| Copy block ID, `copy_block_id_action` | A block | None, since it acts at once | None |
| Remove block, Remove link and Remove stack, `remove_block_action`, `remove_link_action` and `remove_stack_action` | A block, a link or a stack | None, since each acts at once | None |
| Remove, `remove_selected_action` | A selection | None, since it acts at once | None |

Each but Copy block ID plays the role named after its id, as Create
link, `add_link_action`, plays `add_link_role`. Copy block ID plays
none, since it runs no command. The four board actions that add a block
are in
[`add.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/add.ts),
those of links in
[`links.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/links.ts),
those of stacks in
[`stacks.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/stacks.ts),
Edit inputs in
[`inputs.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/inputs.tsx),
and the rest in
[`core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/core.ts).
The comment at the head of each file gives what its board actions do in
full.

## Notifications

A board action raises these notifications:

| Code | When core raises it |
|----|----|
| `board_edit_failed` | The command registry or the store refuses the batch of a board action. Core raises it through the command registry of `CoreApi`, unless the caller’s notifier, or the notifier of `done()`, takes it. |
| `board_action_failed` | A board action’s `run()`, or a multi’s [`apply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#quickrow), throws, rejects or returns no batch. It concerns the plugin whose class lists the board action. |
| `module_failed` | The module that draws menus throws in its `render()`, or an advanced action throws in its `render()`. |
| `copy_failed` | The browser refuses the copy of Copy block ID. It concerns the block. |

## Testing a board action

Through the `CoreApi` for tests,
[`stubCore()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#stubcore),
a test of a board action drives the menus and the advanced actions that
core opens, with no browser. A package runs
[`menuModuleTests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#menumoduletests)
against its own module that draws menus. The guide [The build and the
tests](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html#the-coreapi-for-tests)
explains `stubCore()` and `menuModuleTests()`.

## The modules

### Board actions

- **Entry point:** `createBoardActions()` and `boardActionsApi()` of
  [`actions.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/actions.ts),
  which
  [`srcts/actions/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/actions)
  offers. Core calls `createBoardActions()` in `boot()` of
  [`start.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
  for each board that opens, and `boardActionsApi()` as it makes
  `CoreApi`
  ([`srcts/core/core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/core.ts)).
- **Data:** the registered board actions, with the plugin class that
  lists each, the roles, and the board action that plays each role. For
  `CoreApi`, it holds the menu that is open and the advanced action that
  each place shows.
- **Calls:** the command registry of `CoreApi`, which plans and runs the
  batches and runs the preflights. It reads and follows the store’s
  board, renders advanced actions through the mounts, raises
  notifications of the board, and writes to the log. Core’s board
  actions draw with blockr.ui’s components, and those that add a block
  draw the block picker of
  [`srcts/picker`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/picker).
- **Tests:**
  [`actions.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/actions.test.ts),
  under `the board actions that core registers`, `on()`,
  [`menu()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiboardactions)
  and `trigger()`. The rules of a quick action are tested in
  [`quick.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/quick.test.ts),
  advanced actions in
  [`advanced.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/advanced.test.ts),
  roles in
  [`roles.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/roles.test.ts)
  and core’s dialog in
  [`dialog.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/dialog.test.tsx).
  Core’s board actions are tested in
  [`core.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/core.test.ts),
  [`add.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/add.test.tsx),
  [`links.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/links.test.tsx),
  [`stacks.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/stacks.test.tsx)
  and
  [`inputs.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/actions/inputs.test.tsx).
- **Reference:** [Board
  actions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.md),
  with board actions, quick actions, menus and advanced actions, [Core
  API](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiboardactions),
  with what `CoreApi` gives of them, and
  [Plugins](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#pluginclass),
  with the board actions and roles that a plugin’s class lists.

### Core’s menu

- **Entry point:**
  [`srcts/modules/board-action-menu/index.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/board-action-menu/index.tsx),
  the module `board_action_menu` of blockr.core, which the build writes
  into `board-action-menu.js`.
- **Data:** none of its own, since it draws what the open menu holds.
- **Calls:** the menu of blockr.ui, React Aria’s Menu drawn with
  blockr.ui’s theme variables.
- **Tests:**
  [`index.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/board-action-menu/index.test.tsx)
  draws menus with it, and
  [`module.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/board-action-menu/module.test.ts)
  runs `menuModuleTests()` against it.
- **Reference:** [Basic frontend and
  plugins](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Basic-frontend-and-plugins.html#board-action-menu).
