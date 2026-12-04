# Editing the board

This guide follows the second of the three flows that [the overview of
core’s
client](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/client.md)
names: an edit. An edit starts in one of two places. A block’s UI
submits a change of the block’s state through its host, or the user
triggers a board action, such as from a menu. The edit ends once the
store has applied the step and the scheduler has raised the revision of
each block whose recipe changed. What follows, as R evaluates the blocks
that are demanded, is the third flow, which the guide [Evaluating a
block](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.md)
follows.

Four guides explain the modules that an edit passes through:

- [Core API and the
  hosts](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.md)
  explains the hosts, through which the UIs of blocks and board options
  submit, and `CoreApi`, through which plugins edit.
- [The store, deltas and
  steps](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.md)
  explains how the store applies, checks and undoes a step.
- [The command
  registry](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.md)
  explains commands, and how the registry runs a command alone or in a
  batch.
- [Board
  actions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.md)
  explains how menus, quick actions and advanced actions gather from the
  user what an edit needs.

The design page [Board
updates](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.2#applying-a-delta)
gives how the store applies a delta. The design page [Evaluation in the
client](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10#revisions)
gives how revisions move.

## Where an edit starts

### A block’s UI submits a change

Take block `a`, a head block, whose UI lets the user set `n`, the number
of rows. The user types 10, and the module calls
`host.submit({ n: 10 })`
([`BlockHost.submit()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhostsubmit)).
The host then takes two steps, in `submit()` of
[`srcts/mount/block.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/block.ts):

1.  The host turns the change into the args of core’s command
    `change_block`. The args name the block, the state args to set, and
    the state args to unset, which the change gives as `undefined`. Here
    they are `{ id: "a", state: { n: 10 } }`.
2.  The host runs the command through the command registry, as a step of
    the origin “user”.

The UI of a board option submits in the same way, through core’s command
`set_option`
([`srcts/mount/option.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/option.ts)).

### The user triggers a board action

Take block `a` again, which the user now removes from its menu:

1.  The user clicks the menu button of block `a`’s card in core’s basic
    frontend, and the card opens the block’s menu with
    [`core.boardActions.menu()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiboardactions).
2.  Core draws a row for each board action that applies to the block,
    and the user picks Remove block.
3.  Core calls the board action’s `run`, which returns its batch: core’s
    command `remove_block` with the args `{ id: "a" }`.
4.  Core runs the batch through the command registry of `CoreApi`, as a
    step of the origin “user”.

A board action that asks the user something returns its batch from a
pick in its quick action, or from its advanced action as the user
applies it. The guide [Board
actions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.md)
follows those paths.

A plugin edits in the same way, through the command registry that
`CoreApi` gives it, and may name an origin of its own.

## The steps

From there, the command registry and the store take the same steps for
every edit:

``` mermaid
sequenceDiagram
    participant M as Host or board action
    participant C as Command registry
    participant S as Store
    participant P as Plugin classes
    participant Sch as Scheduler
    participant O as Other subscribers
    M->>C: run()
    C->>C: Checks the args, and runs the preflight
    C->>S: dryRun(), after each command of a batch
    C->>S: apply(), with every delta of the step
    S->>P: update(), for each delta
    P->>S: Patches of their plugins' state
    S->>S: Commits and checks each delta
    S->>P: afterStep(), once the last delta is in
    P->>S: Patches, as one more delta
    S->>Sch: Announces each delta
    Sch->>Sch: Raises the revisions
    S->>O: Announces each delta
    S->>C: Whether the step took an undo step
    C->>M: run() resolves
```

1.  The command registry looks up each command by its id, and checks its
    args against the command’s JSON Schema.
2.  The registry runs each command’s `preflight()` on the board as it
    is. A command that has to wait for something, such as a library that
    it loads, waits in its `prepare()`, and the registry then runs the
    preflight again.
3.  The registry calls each command’s `run()`, which reads the board and
    returns deltas. It plans each command of a batch on the board that a
    dry run of the deltas before it gives, so that a command finds the
    block that an earlier one adds.
4.  The registry writes into each delta the edit id of each block and
    plugin that the delta changes, from the board that the command read.
5.  The registry hands every delta of the step to the store’s
    [`apply()`](https://rdrr.io/r/base/apply.html), with the origin.
6.  The store refuses the step where an edit id that a delta names is no
    longer the board’s, since another edit came first.
7.  For each delta in turn, the store expands the delta with what
    follows from it. Core removes the links of a removed block, and
    takes the block out of its stack. The `update` of each plugin’s
    class adds patches of its plugin’s state, as the dock drops the
    panels of a removed block.
8.  The store commits the delta to a new board, which shares what did
    not change with the board before. It keeps the inverse of the delta
    for undo.
9.  The store checks the new board. Under the board lock, it refuses
    what the lock fixes. Then it checks the invariants of core’s objects
    and the schemas of what the delta changed.
10. Once the last delta is in, the store calls the `afterStep` of each
    plugin’s class that has one, and applies what they return as one
    more delta of the step.
11. The store gives a new edit id to each block and plugin that the step
    changed. It puts the step on its undo list, unless the step takes no
    undo step.
12. The store holds the board of each delta in turn, and announces each
    delta to its subscribers, with the origin.
13. The scheduler hears each delta. It gives a new revision to each
    block whose class, state or inputs changed, and to every block
    downstream of it.
14. The store’s [`apply()`](https://rdrr.io/r/base/apply.html) returns
    whether the step took an undo step, and the registry’s `run()`
    resolves with that.

The scheduler does not send R anything yet. It works out what to send in
a pass of its own, which it runs once the current task has ended ([A
pass](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html#a-pass)).
By then every subscriber of the store has heard of the step. So a
frontend that changes its demand as it hears the step is heard first.
That pass starts the third flow ([Evaluating a
block](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.md)).

A change of a block’s name, of a stack, of a plugin’s state or of a
board option’s value changes no recipe, so it raises no revision
([Revisions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html#revisions),
[`revisions.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/revisions.ts)).

### When the call resolves

A command without `prepare()` runs at once. The store applies and
announces its deltas before the registry’s `run()` returns its promise.
So once `submit()` resolves, the board holds the block’s new state, and
each host of the block has announced it. A test of the host in
[`srcts/mount/block.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/block.test.ts),
under `the host`, shows this.

### Who hears an edit

The store calls its subscribers in the order in which they subscribed,
once for each delta of the step. For each board, core creates the
notifications of the board and the scheduler before `CoreApi` and the
hosts. So the scheduler has raised the revisions before a host announces
a block’s new state.

The subscribers do this with each delta:

- The notifications of the board drop each notification about a block, a
  link or a stack that the delta removed
  ([`notifications.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/notifications.ts)).
- The scheduler raises the revisions, and has R forget the blocks that
  left the board.
- Core calls the `onChange()` of each board option whose value changed,
  as `dark_mode` switches the page’s theme
  ([`core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/core.ts)).
  It also takes a block that left the board out of the focus and the
  selection.
- Each host of a block’s UI announces “state” or “context” where the
  block’s state or its context changed
  ([`block.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/block.ts)).
- A frontend or a plugin follows the board through
  [`core.store.subscribe()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storesubscribe),
  or a component through `useBoard()` of core’s React SDK.

## Where an edit stops

An edit stops where the command registry or the store refuses it.
Nothing of the step is applied then, since the store applies a step
entirely or not at all. The registry’s `run()` rejects with a
[`CommandError`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.html#commanderror),
which gives each failure in a sentence, and says in `by` what stopped
the edit:

| `by` | What stopped the edit | Example |
|----|----|----|
| `registry` | The command registry | No command has the id, or the args fail the command’s schema. |
| `preflight` | The command’s preflight | The block that the args name is not on the board. |
| `command` | The command itself | The state that `change_block` would set fails the schema of the block’s class. |
| `code` | The command’s own code, which threw | A bug in the command’s `run()`. |
| `store` | The store | Another edit came first, a check of the board fails, or the board lock fixes what the delta changes. |

The user learns why through a notification of the code
`board_edit_failed`:

- Core raises it where an edit through `CoreApi` is refused, whatever
  its origin ([Edits that the store or the command registry
  refuses](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#edits-that-the-store-or-the-command-registry-refuses)).
- A host raises it where its `submit()` is refused, and the notification
  concerns the host’s block or board option.

A caller that shows the reason itself passes a notifier, which takes the
notification in place of core. Core’s inputs do so, since they show the
reason below themselves. The call rejects with the reason either way
([Notifications](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#taking-a-calls-notifications)).

A submit can also stop at its host, before it reaches the command
registry. A host refuses a submit once it is no longer bound: a block’s
host once another board has opened or its block has left the board, and
a board option’s host once another board has opened or its mount has
ended. Its `submit()` then rejects at once, and raises no notification
([A block’s
host](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#a-blocks-host),
[A board option’s
host](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#a-board-options-host)).

## Spans

The command registry records a span for each command that it runs, named
`command` and the command’s id, as `command change_block`. It records
one span, `command batch`, for a batch. The span is active while the
store applies the deltas, so the scheduler records it as the cause of
each revision that the step raises. The span of each evaluation that
follows then links to it
([Tracing](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#tracing)).
So a trace leads from an edit to every evaluation that it caused.

## Undo and redo

An undo is an edit too. The Undo button of core’s basic frontend calls
[`core.store.undo()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeundo).
The store applies the inverse of the last step as a new step, and its
subscribers hear it as any other step. An undo runs no command, so only
the store can refuse it, where the board that it would make fails a
check. The guide [The store, deltas and
steps](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#undo-and-redo)
explains how the store undoes and redoes a step.
