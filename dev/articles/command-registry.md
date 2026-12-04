# The command registry

A block’s UI, a board action, a plugin and the assistant’s tools all
edit the board through the command registry. A command reads the board
and returns deltas. The command registry applies them through the store
as one step of an origin, so that each edit passes the store’s checks.
This guide explains how a package defines a command, how the registry
runs a command alone or in a batch, and what core’s own commands do. The
guide [Editing the
board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/editing-the-board.md)
follows an edit through the registry. The guide [The store, deltas and
steps](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.md)
explains how the store applies what the registry hands it.

The design page [Board
updates](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.2#commands)
gives how commands behave. The registry’s source is in
[`srcts/commands/`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/commands):
the registry in
[`commands.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/commands/commands.ts),
and core’s commands in
[`core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/commands/core.ts).
Their tests are in
[`commands.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/commands/commands.test.ts)
and
[`core.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/commands/core.test.ts).

## A command

A command is an object with these members
([`Command`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.html#command)):

| Member | What it holds |
|----|----|
| `id` | Its id within the package that registers it, as `remove_block`. |
| `label` | What menus and a command palette show. |
| `description` | What it does and when to use it, for the assistant’s model. |
| `args` | The JSON Schema of its args, against which the registry checks the args that it is given. |
| `shortcut` | A shortcut that a frontend binds, as `Mod+Backspace`. |
| `preflight()` | Whether the command has what it needs on the board as it is, such as the block that the args name. |
| `undo` | Is `false` where no undo takes back its deltas, as for a command that changes only what the user looks at. |
| `prepare()` | What the command waits for before it runs, such as a layout that a library computes in a promise. |
| `run()` | Reads the board and the args, and returns a delta or several. It changes nothing itself. |

Core’s command `remove_block` reads, with its schema shortened:

``` ts
{
  id: "remove_block",
  label: "Remove block",
  description: "Removes a block, with its links and its place in its stack.",
  args: { type: "object", properties: { id: { type: "string" } }, required: ["id"] },
  preflight: (board, { id }) => Object.hasOwn(board.blocks, id),
  run: (_board, { id }) => ({ blocks: { rm: [id] } }),
}
```

A command asks the user nothing, so that the assistant and undo can rely
on it. The part of an edit that asks the user is a board action, which
runs commands ([Board
actions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.md)).

Beside the board and the args, the registry hands `preflight()`,
`prepare()` and `run()` the command’s context
([`CommandContext`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.html#commandcontext)):

| Member | What it holds |
|----|----|
| `lock` | The locks of R’s reply to `hello`. |
| `mintId()` | A new id in the shape that the blockr option `rand_id` names, as core’s commands mint the ids of what they add. |
| `blockrOption()` | A blockr option as R sent it, which a command reads in its `prepare()`, since the read returns a promise. |
| `refusal()` | The error that the command throws to refuse, with each failure in a sentence. |

## Registering a command

The method
[`register()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.html#commandsregister)
adds a command under the package that gives it. The registry holds each
command under its package and its id, as
`core.id("blockr.core", "remove_block")` names it. So two packages may
give commands of one id. The registry refuses a command without an id, a
label or a `run()`, and one whose id its package has given already.

Core creates a command registry for each board that opens, with
`createCommands()`, and registers its own commands under blockr.core.
The class of a plugin lists its commands in
[`commands`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#property-pluginclasscommands).
Core registers them under the class’s package as it registers the class,
before the board opens (`register()` in
[`start.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)).
Where the registry refuses one of them, core refuses the whole class,
and then opens no board ([Starting the
page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#what-the-page-shows-where-core-cannot-start)).
The method
[`registered()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.html#commandsregistered)
gives the commands in the order in which they were registered, for
menus, a command palette and the assistant’s tools.

## Running a command

The method
[`run()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.html#commandsrun)
runs a command by its id, with its args and an origin, “user” unless
given. The registry takes these steps, in `run()` of
[`commands.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/commands/commands.ts):

1.  The registry starts a span, named `command` and the command’s id
    ([Spans](#spans)).
2.  It looks the command up by its id, and checks the args against the
    command’s schema.
3.  It takes the store’s board. It refuses the command where the store
    holds no board, or where another board has opened since core created
    the registry.
4.  It runs the command’s `preflight()` on that board, and refuses the
    command where the preflight answers `false`.
5.  Where the command has `prepare()`, the registry waits for it. Then
    it refuses the command where another board has opened meanwhile, and
    runs the preflight again on the board as it is now.
6.  It calls the command’s `run()` with the board, the args or what
    `prepare()` gave, and the context.
7.  Where a delta names no edit id, the registry writes in the edit id
    of each block and plugin that the delta changes, from the board that
    `run()` read. It sets `undo: false` on each delta where the command
    has `undo: false`.
8.  It hands the deltas to the store’s
    [`apply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeapply)
    with the origin, as one step.
9.  It resolves with whether the step took an undo step.

A command without `prepare()` runs at once. The store applies its deltas
before `run()` returns its promise, so the caller finds the board
changed as soon as the call returns.

## Running a batch

A batch is a list of commands of any package, each by its id with its
args
([`CommandCall`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#commandcall)).
The registry’s `run()` takes a batch in place of an id, with an origin,
and applies every command of it as one step. So one undo takes back the
whole batch.

Appending a head block after block `a` is such a batch:

``` ts
const n = core.mintId((id) => Object.hasOwn(core.store.board().blocks, id));
await core.commands.run([
  { id: core.id("blockr.core", "add_block"), args: { registry_id: { package: "blockr.core", id: "head_block" }, id: n } },
  { id: core.id("blockr.core", "add_link"), args: { from: "a", to: n } },
]);
```

A batch hands no value from one command to the next, so the caller mints
the new block’s id first. The registry plans a batch in these steps, in
`planned()` of
[`commands.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/commands/commands.ts):

1.  The registry checks the id and the args of each command, before any
    command runs.
2.  It plans the first command on the store’s board, as for a command
    alone.
3.  It runs the deltas planned so far through the store’s
    [`dryRun()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storedryrun).
4.  It plans the next command on the board that the dry run gives, so
    that `add_link` finds the block that `add_block` adds.
5.  It repeats steps 3 and 4 until it has planned the last command, and
    then runs a dry run of all the deltas. So where the store refuses
    the deltas of a command, the refusal names that command.
6.  It hands every delta to the store’s
    [`apply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeapply)
    as one step.

A command of a batch that prepares may find the board changed once its
`prepare()` resolves. The registry then plans the batch again from its
first command, on the board as it is then. Each command keeps what its
`prepare()` gave, so that none prepares twice.

Every delta of a batch names the edit ids of the board that the batch
was planned on, so a block added by an earlier command of the batch gets
no edit id ([Edit
ids](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#edit-ids)).
After the dry runs pass, only the `afterStep` of a plugin’s class can
make the store refuse the batch. The refusal then names no command.

The method
[`plan()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.html#commandsplan)
gives the deltas of a command or of a batch without applying them. The
caller of a board action may give `extend()`, and core calls `plan()` to
hand `extend()` the deltas that the board action’s batch will apply
([Menus](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html#menus)).
The method
[`preflight()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.html#commandspreflight)
answers whether a command passes its preflight on the board as it is. So
Create link lists only the blocks that a new link can join.

## What stops a command

The registry rejects with a
[`CommandError`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.html#commanderror)
whatever stops a command. The error names the command, gives each
failure in a sentence, and says in `by` what stopped the command:

| `by` | What stopped the command |
|----|----|
| `registry` | The registry: no command has the id, the args fail the command’s schema, the store holds no board, or another board has opened. |
| `preflight` | The command’s `preflight()`, which answered `false`. |
| `command` | The command, which threw its context’s `refusal()`, as `add_block` does for a state that fails the schema of the block’s class. |
| `code` | The command’s own `preflight()`, `prepare()` or `run()`, which threw anything else. |
| `store` | The store, which refused the deltas. The `StoreError` is the cause. |

For a command of a batch, the error gives the command’s `index` in the
batch. The registry logs at error only what the command’s own code
throws, with its stack. It logs no refusal, since the call hands the
refusal to its caller
([Logging](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#logging)).

Plugins get the command registry through
[`CoreApi.commands`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapicommands).
Core then tells the user why the registry refused a command or a batch,
through a notification of the code `board_edit_failed` ([Edits that the
store or the command registry
refuses](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#edits-that-the-store-or-the-command-registry-refuses)).

## Spans

The registry records a span of each command that it runs, from the call
of `run()` until the store has announced the deltas, or until the
command is refused
([Tracing](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#tracing)).
The span of a command alone is named `command` and the command’s id, as
`command remove_block`, and names the command by `blockr.command.id` and
`blockr.command.package`. A batch runs in one span, `command batch`,
which names the packages and the ids of its commands in order, by
`blockr.command.packages` and `blockr.command.ids`. Each span names the
step’s origin by `blockr.delta.origin`, and where a plugin made the
step, the package of the plugin’s class by `blockr.delta.package`. A
command or a batch that is refused or fails marks its span failed. The
span goes under the span that is active as `run()` is called ([Where a
span goes in a
trace](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/logging-and-tracing.html#where-a-span-goes-in-a-trace)).
The scheduler takes the span as the cause of each revision that the step
raises.

## Core’s commands

Core registers these commands under blockr.core
([`core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/commands/core.ts)):

| Command | What it does |
|----|----|
| `add_block` | Adds a block of a class from the block registry, with the state that its class starts a block with, changed by the state args given. It mints the block’s id where the args give none. |
| `remove_block` | Removes a block. The store’s expansion removes its links and takes it out of its stack. |
| `change_block` | Changes a block’s name, its lock or its state. It sets the state args given and unsets those named, and the block keeps the rest. A block’s host runs it as the block’s UI submits. |
| `add_link` | Adds a link from a block to an input of another, the only free input where the args name none. |
| `change_link` | Changes the block that a link comes from, the block that it goes to, its input or its place among the links into its block, and keeps its id. Where the link keeps its block and another link feeds the input given, the two links swap their inputs. |
| `remove_link` | Removes a link. |
| `add_stack` | Adds a stack of the blocks given, and takes each out of the stack that held it. |
| `change_stack` | Changes a stack’s name, its blocks or its colour. |
| `remove_stack` | Removes a stack, and leaves its blocks on the board. |
| `change_board` | Renames the board. |
| `set_option` | Sets the value of a board option. A board option’s host runs it as the board option’s UI submits. |
| `set_plugin_state` | Changes the state of any plugin by patches at paths within that state. |

Each command leaves the checks of the board to the store, but some check
before the store does, so that the refusal names the command:

- The commands `add_block` and `change_block` check the block’s state
  against the schema of its class.
- The preflights of `add_link` and `change_link` refuse a link that
  would join a block to itself, close a cycle, or feed an input that
  another link feeds, with a sentence for each failure.

So a menu that offers only the links whose preflight passes offers none
that the store refuses. Under the board lock, the preflight of
`set_plugin_state` fails, since there only the commands of a plugin’s
class know what the plugin locks.

Appending, prepending and inserting a block are batches of these
commands rather than commands of their own, so that each rule about
links lives in `add_link` alone:

- Appending block `n` after block `a` runs `add_block` for `n`, then
  `add_link` from `a` to `n`.
- Prepending block `n` before block `b` runs `add_block` for `n`, then
  `add_link` from `n` to `b`.
- Inserting block `n` on link `l` runs `add_block` for `n`, then
  `add_link` from the source of `l` to `n`, then `change_link`, which
  has `l` come from `n`. So `l` keeps its id, its input and its place
  among the links.

## The module

- **Entry point:** `createCommands()` of
  [`commands.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/commands/commands.ts),
  which
  [`srcts/commands/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/commands)
  offers. Core calls it in `boot()` of
  [`start.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
  for each board that opens, and the registry ends as the next board
  opens.
- **Data:** the registered commands by id, each with the validator of
  its args and its context. Beside them, it holds what the contexts of
  all commands share: the locks, the shape of new ids and the reader of
  blockr options.
- **Calls:** the store, whose board it reads and whose `dryRun()` and
  [`apply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeapply)
  it calls. Core’s link commands call the graph in their preflights, and
  the registry writes to the log and records spans.
- **Tests:**
  [`commands.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/commands/commands.test.ts),
  under `registering`, `running a command`, `preflight()`, `preparing`,
  `the context`, `planning`, `running a batch`, `refusing a batch`,
  `what stopped a command`, `a batch with a command that prepares`,
  `planning a batch` and `spans`. The tests of core’s commands are in
  [`core.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/commands/core.test.ts),
  under `blocks`, `appending, prepending and inserting, as batches`,
  `links`, `stacks`, `the board`, `plugins`, `ids` and `the schemas`.
- **Reference:**
  [Commands](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.md),
  the command registry and its commands, and [Core
  API](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapicommands),
  the command registry that plugins get.
