# The store, deltas and steps

The store holds the board in the browser. Every change to the board
passes through it as a delta, whoever makes it. This guide explains what
a delta holds, how the store applies the deltas of a step, how it undoes
a step, and how it opens and saves a board. The guide [Editing the
board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/editing-the-board.md)
follows an edit from a block’s UI or a board action to the store, and on
to the scheduler.

The design page [Board
updates](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.2)
gives how the store behaves. The design page [Board
objects](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.1)
gives the board objects whose invariants it checks. The store’s source
is in
[`srcts/store/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/store),
and the comment at the head of each file says what the file does. Its
tests are in
[`store.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/store.test.ts).

## What the store holds

Core creates a store for each board that opens, with `createStore()` of
[`store.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/store.ts),
from R’s reply to `hello`. It hands the store to plugins and modules
through
[`CoreApi.store`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapistore).
The store holds:

- The board, once it has opened one. Until then it refuses every delta.
- The undo list and the redo list. Each holds steps of every origin, in
  the order in which the board took them. The undo list keeps the last
  1,000 steps. A step holds its number, its origin and the inverse of
  each of its deltas.
- The edit id of each block and of each plugin.
- Its subscribers.
- The plugin classes and the board options that core registers before
  the board opens, in
  [`plugins`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#property-storeplugins)
  and
  [`options`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#property-storeoptions)
  ([`registrations.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/registrations.ts)).
- The reply to `hello` that it was created with. The reply gives the
  block registry, the versions of the packages, the app’s plugins, the
  opening board and the locks.

A store opens one board. Core opens each later board in a new store, so
that the undo history goes with the store that held it ([Starting again
for a board that opens
later](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#starting-again-for-a-board-that-opens-later)).
As the next board opens, the store drops its subscribers and refuses
every change from then on. The store sends R nothing.

The store keeps the board and its history in signals of
@preact/signals-core. Its getters return the same object until a change
replaces it, as React’s `useSyncExternalStore` needs.

## Deltas

A delta is the one shape in which every change to the board travels
([`Delta`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#delta),
[`delta.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/delta.ts)).
It changes core’s objects in the `add`, `mod` and `rm` shape, and the
state of the board’s plugins by patches. This delta sets the state arg
`n` of block `a`, and removes block `b`:

``` ts
const delta: Delta = {
  blocks: {
    mod: { a: { state: { n: 10 } } },
    rm: ["b"],
  },
};
```

A delta has these parts:

| Part | What it changes |
|----|----|
| `blocks` | Adds, changes and removes blocks. A block’s `mod` sets state args, unsets the state args that its `unset` names, and sets the block’s name and its lock ([`BlockMod`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#blockmod)). |
| `links` | Adds, changes and removes links. Its `before` puts a link before another among the links, since a variadic block takes its inputs in link order. |
| `stacks` | Adds, changes and removes stacks. |
| `options` | Sets and removes the values of board options, each by the board option’s id ([`Values`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#values)). |
| `name` | Renames the board. |
| `patches` | Changes the state of the board’s plugins ([`Patch`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#patch)). |
| `undo` | Is `false` where no undo takes back what the delta changes. |

Within each collection, the store removes first, then moves the links
that `before` names, then adds, and changes last. So a delta may remove
an id and add it again. The patches apply after core’s parts, in their
order.

A patch is a JSON Patch operation, `add`, `remove` or `replace`, at a
JSON Pointer from the board’s root
([`patch.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/patch.ts)).
Its path leads into the state of one plugin, under the package and the
id of the plugin’s class, as
`/plugins/blockr.dag/dag_plugin/positions/a`. The store applies a patch
without knowing how the state is laid out. No patch adds or removes what
the board holds for a plugin as a whole, since the app sets which
plugins run.

A block’s `mod` and a patch may name the edit id of the block or the
plugin that they change, from the board that the delta was built on
([Edit ids](#edit-ids)). A command leaves it out, and the command
registry fills it in.

## Applying a step

A step is the deltas that the store applies at once, all or none. One
call of
[`apply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeapply)
applies one step, whether it gets one delta or several. The deltas of a
command, of a batch, of an undo or of a redo each make one step.

The store takes these steps in [`apply()` of
`store.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/store.ts):

1.  The store refuses the call where it is applying or announcing a
    change already. So a subscriber, the `update` of a plugin’s class or
    a migration cannot apply a delta.
2.  The store compares each edit id that the deltas name with the one
    that the board had as the step started. Where one differs, another
    edit came first, and the store refuses the step.
3.  For each delta in turn, on the board that the delta before it left,
    the store:
    1.  Expands the delta with what follows from it.
    2.  Commits it to a new board, and takes its inverse.
    3.  Refuses it under the board lock, where the lock fixes what it
        changes.
    4.  Drops it where it changes nothing.
    5.  Checks the new board.
4.  Once the last delta is in, the store calls the `afterStep` of each
    plugin’s class, and applies what they return as one more delta of
    the step.
5.  The store gives a new edit id to each block and plugin that the step
    added or changed.
6.  If the store kept the inverse of a delta, the step goes onto the end
    of the undo list with its number and origin, and the redo list
    empties. If the undo list then holds more than 1,000 steps, the
    store drops the oldest.
7.  The store holds the board of each delta in turn, and announces the
    delta to its subscribers.
8.  The store returns whether the step took an undo step.

Where any of these refuses the step, the store throws a
[`StoreError`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeerror)
and changes nothing. The error lists each failure in a sentence, as
`The links form a cycle through the blocks "a", "b" and "c".` Where a
step has several deltas, each failure names its delta, as `Delta 2: …`.
The sections below explain the parts of a step.

### Expanding a delta

In the same step, a delta reaches everything on the board that refers to
what it changes
([`expand.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/expand.ts)).
The store expands it in two ways:

- Core expands its own part. Removing a block removes the links into and
  out of the block, and takes the block out of its stack.
- The store calls the `update` of the class of each plugin whose state
  the board holds
  ([`PluginClass`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#property-pluginclassstate)).
  The function gets the delta as expanded so far, the board before the
  delta, and the id of the class. It returns patches of its plugin’s
  state, as the dock drops the panels of a removed block.

The store runs both again on what the round before added, until a round
adds nothing. After ten rounds, it refuses the delta, and names the
plugin classes whose `update` kept adding.

What an `update` returns never overrides what the delta itself says. So
the store leaves out a patch of an `update` whose path lies at, under or
above the path of one of the delta’s own patches. A path into an array
is the exception: an index names no element, so two patches into one
array both apply. An undo that puts back a plugin’s old state then puts
back that state, and not one that an `update` makes up.

The store refuses the delta where an `update` throws, or returns a patch
outside the state of its own plugin. It logs what the function threw at
error, with the plugin’s class
([`error.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/error.ts)).

### Committing a delta

The function `commit()` of
[`commit.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/commit.ts)
applies a delta to the board:

- It makes a new board, which copies only the objects that the delta
  changes and shares the rest with the board before.
- It takes the inverse of the delta from the board before: the delta
  that sets back what the delta changed. A removed block, link or stack
  comes back whole and in its place, since the inverse records the entry
  that followed it. A patched plugin’s state gets its old value.
- It records what the delta changed, for the checks and the edit ids.

Setting a value that the board holds already changes nothing, so the
inverse holds only what the delta changed. The inverse holds no values
of board options, since undo leaves them as they are ([Board options and
blockr
options](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.13#which-board-options-a-board-holds)).
A delta whose inverse is empty, and that sets or removes no value of a
board option, changes nothing. The store drops it. A step of such deltas
is no step: the store announces nothing, and
[`apply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeapply)
returns `false`.

The commit refuses a delta that removes, moves or changes what the board
lacks, or adds what the board holds already, as
`The board holds no block "x" to remove.`

### Checking the board

After each delta, `check()` of
[`check.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/check.ts)
checks that these hold on the board that the delta leaves:

- No id of the board, of its blocks, of its links or of its stacks is
  empty or made of digits alone.
- Both blocks of each link are on the board, the link’s input is one
  that the class of its block takes, and no other link feeds that input.
- The links form no cycle.
- The blocks of each stack are on the board, no block sits in two
  stacks, and each stack’s colour is a hex colour of six digits.
- The state of each block fits the schema of its class in the block
  registry.
- The value of each board option fits the schema of the board option.
- The state of each plugin fits the schema of its class.

The checks that relate objects to each other run on the whole board
every time: the ends of the links, the inputs that they feed, the cycles
and the blocks of the stacks. The shape of an object and its schema are
checked only where the delta changed the object, since nothing else can
have broken them. So a delta that bypasses core’s commands passes the
same checks as one that runs through them. The check finds a cycle with
the graph of the board’s links ([The graph](#the-graph)).

### The board lock

Under the board lock, the store refuses every change but three
([`lock.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/lock.ts)):

- A change to the state of a block whose lock is `false`, which the
  board lock leaves open.
- A change to the value of a board option.
- A change inside a plugin’s state, which the plugin locks itself.

The store reads what a delta changes from its inverse, and the lock of
each block from the board before the delta. So it refuses to add, rename
or remove a block, or to change its lock. It refuses to change the state
of a block whose lock is `true` or `null`, to add, change, move or
remove a link, to add, change or remove a stack, and to rename the
board. A frontend asks
[`locked()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storelocked)
which blocks the lock fixes, rather than reading each block’s lock
([Locked boards and the properties of
blocks](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.11#three-locks)).

### What follows from a step

Some patches follow only from a step as a whole. Take a batch that adds
a block and then links it. The DAG’s class places the new block by its
link, but the delta that adds the block, which `update` gets, holds no
link. So the class of a plugin may give `afterStep` beside `update`
([`PluginClass`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#property-pluginclassstate)).

The store calls each `afterStep` once the last delta of a step is in,
after every step that changed the board, undos and redos included. Each
gets the board that the step leaves and the board that the step started
from, so none sees what another returns. The store applies what they
return as one more delta of the step, which it expands, commits and
checks as any other. That delta takes no undo step of its own: undo
takes back its patches with the step, and a step that takes no undo step
takes none for them. The store calls no `afterStep` again on what the
others return, so that every step ends.

### Edit ids

One count numbers the steps of the store, the opening of its board, its
undos and its redos included. The count also gives the new numbers of
the steps above a step that
[`undo()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeundo)
takes out of the middle of the undo list ([Undo and
redo](#undo-and-redo)). After each step, each block and plugin that the
step added or changed takes the step’s number as its edit id. A block or
a plugin that the step removed loses its edit id. So only an edit of a
block changes the block’s edit id, and the store never gives out one
number twice.

The command registry writes into each delta the edit ids of the board
that the command read ([The command
registry](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html#running-a-command)).
Where another edit has come first, the store refuses the delta, as
`The delta was built on edit 4 of block "a", which another edit has replaced with edit 6.`
For a batch, the store compares the edit ids with those of the board
that the step started from, since the registry planned every command of
the batch on that board. The method
[`editId()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeeditid)
gives the edit id of a block or of a plugin.

### Announcing a step

The store holds the board of each delta of the step in turn. With each,
it calls each subscriber with the delta as expanded, the step’s origin
and the board
([`Change`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#change)).
It calls the subscribers in the order in which they subscribed through
[`subscribe()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storesubscribe).
A subscriber that throws is logged at error, and the others still hear
the delta. A subscriber may not apply a delta itself, since what follows
from a delta is the `update` of a plugin’s class. The store also
announces each board that it opens, with what it dropped ([Opening a
board](#opening-a-board)).

### Origins and undo steps

Each step has an origin, “user” unless its maker names another
([`Origin`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#origin)).
A plugin names its own steps by the id of its class. The store keeps the
steps of every origin in one undo list, in the order in which the board
took them.

A step takes an undo step where the store kept the inverse of at least
one of its deltas. It keeps none for a step that sets only values of
board options, and none for a delta with `undo: false`. The command
registry sets `undo: false` on each delta of a command that has it, such
as a command that changes only what the user looks at. A caller of
[`apply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeapply)
may pass `{ undo: false }` for every delta of a step. A step that takes
no undo step leaves the undo list and the redo list as they are.

### A dry run

The method
[`dryRun()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storedryrun)
expands, commits and checks deltas as
[`apply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeapply)
does, and returns the board that they leave. It holds nothing, announces
nothing and calls no `afterStep`. The command registry plans each
command of a batch on the board that a dry run of the deltas before it
gives ([Running a
batch](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html#running-a-batch)).

## Undo and redo

The method
[`undo()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeundo)
takes back the last step of the undo list, whoever took it. Given an
origin, it takes back that origin’s last step instead, past the steps of
others after it. The method
[`redo()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeredo)
applies again the last step of the redo list.

An undo is a new edit on the board as it is, as in Figma, Google Slides
and tldraw
([`undo.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/undo.ts)).
The store takes these steps in `revert()` of
[`store.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/store.ts):

1.  The store takes the last step of the list, or the origin’s last
    step.
2.  It fits each inverse of the step to the board as it is now. It
    leaves out what changes or removes something that is gone, and what
    adds something that is there already. It leaves out the links and
    the places in stacks of blocks that are gone, and each patch whose
    path leads nowhere now.
3.  It applies the fitted inverses as a step, as
    [`apply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeapply)
    does: it expands, commits and checks each, and calls the `afterStep`
    of each plugin’s class. An entry that the step removed goes back
    before the entry that followed it, or last where that entry is gone.
4.  It gives each block and plugin that the undo changed a new edit id.
5.  It moves the step to the other list, with the inverses that take the
    undo back, so that a redo applies them.
6.  It announces each delta with the origin that asked for the undo,
    “user” where none is given.

So the assistant hears the user’s undo of its edit as the user’s. A step
keeps its origin through undo and redo, so `undo("assistant")` still
takes back a step of the assistant’s that a redo applied again. An undo
changes no value of a board option. Where the board that an undo would
make fails a check, the store throws a `StoreError` and changes nothing.
The methods
[`canUndo()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storecanundo)
and
[`canRedo()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storecanredo)
say whether a list holds a step.

The method
[`lastUndoStep()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storelastundostep)
gives the number of the last step in the undo list, the one that an undo
takes back first. Equal numbers mean that the undo list holds the same
steps, in the same order. So a plugin that keeps drafts of unsaved work
can record the number when the board opens and when a save lands, and
find unsaved work if the number differs later.

A step’s number is the one that the store’s count gave it when the board
took the step ([Edit ids](#edit-ids)). When
[`undo()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeundo)
takes back the last step, the number goes back to what it was before
that step. When
[`redo()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeredo)
applies the step again, the step gets its number back, although the undo
and the redo each take a number of their own. A step that does not take
an undo step, such as one that switches views, leaves the number as it
is.

Given an origin,
[`undo()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeundo)
can take a step out of the middle of the list. A step’s number stands
for the list up to that step. Each step above the one taken out then has
other steps below it, so the store gives each of them a new number from
its count. A redo puts the step back onto the end of the list. The step
gets its own number back if the list is as it was when the undo took the
step back, and the number of the redo otherwise. While every undo that
takes a step out of the middle names the same origin, the same steps
always have the same number. After undos of two different origins have
taken steps out of the middle, the list can hold the same steps that it
held at an earlier time, but under another number. A plugin that
compares the numbers then finds unsaved work that is not there, which
errs toward keeping work.

The undo list keeps the last 1,000 steps. Once it holds that many, the
store drops the oldest step whenever the board takes a new one, and the
number of the last step stays as it is. The method returns 0 while the
list is empty, unless the store has dropped steps from it. It then
returns the number of the newest step that the store dropped, since the
board still holds what that step changed.

## Opening a board

The method
[`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen)
opens a JSON board given as its text. Given no text, it opens the
opening board that R sent in its reply to `hello`. A store opens one
board, and refuses another once it holds one. Under the load lock, it
opens no text, and only the opening board.

Through `CoreApi`,
[`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen)
starts core again in place, with a new store for the board ([Starting
again for a board that opens
later](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#starting-again-for-a-board-that-opens-later)).
The guide [Starting the
page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.md)
shows where core calls
[`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen)
as the page starts.

The store opens every board in the same steps, in `openJsonBoard()` of
[`open.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/open.ts):

1.  The store refuses a JSON board whose format is above any that it
    reads, and a file of today’s stack, which has no format.
2.  It drops the value of each board option that keeps its value with
    the user, since no file saves such a value.
3.  It keeps the state that the board holds for each of the app’s
    plugins whose class a package registers and has `state`. It drops
    the state of every other plugin. It names each plugin whose state it
    drops because the app runs no plugin of its class, or because no
    package registers the class. The state of one of the app’s plugins
    whose class keeps none goes unnamed, since that plugin runs all the
    same.
4.  It migrates what the board holds in an older shape, by the versions
    that the JSON board records: the state of each plugin and of each
    block, and the value of each board option. A version above the one
    that R gives refuses the board, since no migration converts a board
    back. What a migration throws refuses the board too.
5.  It drops each block whose class the block registry lacks, and each
    value of a board option that no package registers. It drops a block
    as a delta removes one, so that its links, its place in a stack and
    what the plugins keep about it go too.
6.  It gives each other plugin of the app whose class has `state` its
    class’s default state.
7.  It checks the board as it checks a board after a delta, and refuses
    the board where a check fails.
8.  It holds the board, gives every block and plugin the opening’s edit
    id, and announces the board with what it dropped.

What the store dropped is a list of
[`Dropped`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#dropped),
from which core tells the user what to install. The list also names each
package that the JSON board lists for something on the board and that R
did not load. The method
[`check()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storecheck)
opens a board in the same way without holding it, and resolves with what
it would drop. Core checks a board this way before it stops the core on
the page for it. The method
[`read()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeread)
resolves with the board and what it would drop, as the DAG’s Paste reads
a copied board. It reads a text under the load lock too, since reading a
board replaces none.

## Saving a board

The method
[`jsonBoard()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storejsonboard)
gives the board as a file holds it, a JSON board
([`JsonBoard`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#jsonboard)).
It records the version of each package that the board’s content comes
from
([Serialization](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.4#files)).
It also records the version of the shape of each block’s state, of each
plugin’s state and of each board option’s value. It leaves out the value
of each board option that keeps its value with the user. The method
[`save()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storesave)
gives the text of that JSON board, which
[`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen)
opens to the same board. The store saves nothing itself: a storage
plugin decides where the text goes. It asks R for nothing, so a board
saves while R is busy or gone.

## Ids

Core’s commands and
[`CoreApi.mintId()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimintid)
mint the ids of new blocks, links and stacks with `mintId()` of
[`ids.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/ids.ts).
The function draws an id in the shape that the blockr option `rand_id`
names, from the same words as R’s
[`rand_names()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/rand_names.md),
so that an id looks the same whichever side minted it. An id is any
string that is neither empty nor made of digits alone, since a JS object
puts keys that look like integers first.

## The graph

The function `createGraph()` of
[`graph.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/graph/graph.ts)
builds the graph of a board’s links. Each block is a node, and each link
is an edge from the block that it comes from to the block that it feeds.
The graph gives the blocks in an order in which each comes after the
blocks upstream of it. It also gives the links into a block, the blocks
upstream or downstream of a block, a cycle, and the shortest path
between two blocks. The store’s check finds a cycle with it, and the
preflight of `add_link` finds the path that a new link would close into
a cycle. The scheduler orders evaluations with it.

## The modules

### The store

- **Entry point:** `createStore()` of
  [`store.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/store.ts),
  which
  [`srcts/store/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/store)
  offers. Core calls it in `boot()` of
  [`start.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
  for each board that opens.
- **Data:** the board, the undo list and the redo list, the edit ids and
  the subscribers. Beside them, it holds the plugin classes and the
  board options that core registers, and the reply to `hello`.
- **Calls:** the graph, which finds a cycle for the check, and the
  protocol’s module, which reads the reply to `hello`. It calls the
  `update`, the `afterStep` and the `migrate` of each plugin’s class,
  and the migration of each block class that core imported. It writes to
  the log.
- **Tests:**
  [`store.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/store.test.ts),
  under `opening a board`, `a store that ends`, `saving a board`,
  `migrations`, `migrating board option values`, `applying a delta`,
  `the afterStep of a plugin's class`, `a dry run`, `the locks`,
  `edit ids`, `undo` and `registering`. The tests in
  [`patch.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/patch.test.ts)
  apply patches, and those in
  [`ids.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/ids.test.ts)
  mint ids.
- **Reference:**
  [Store](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.md),
  the store and the deltas, [Saving and
  opening](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.md),
  the JSON board and what opening drops, and
  [Plugins](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#pluginclass),
  the `state` of a plugin’s class.

### The graph

- **Entry point:** `createGraph()` of
  [`graph.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/graph/graph.ts),
  which
  [`srcts/graph/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/graph)
  offers.
- **Data:** none beyond the graph that it builds from a board.
- **Calls:** nothing.
- **Tests:**
  [`graph.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/graph/graph.test.ts),
  under `the order`, `a block's neighbours`, `the blocks reached`,
  `a path` and `a cycle`.
- **Reference:** none, since no entry of the reference exports it.
