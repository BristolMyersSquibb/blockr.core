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

Four guides explain the modules that an edit passes through, and this
guide links those guides for the detail of each step:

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
The host runs core’s command `change_block` with the args
`{ id: "a", state: { n: 10 } }`, as a step of the origin “user” ([A
block’s
host](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#a-blocks-host)).
The UI of a board option submits in the same way, through core’s command
`set_option` ([A board option’s
host](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#a-board-options-host)).

### The user triggers a board action

Take block `a` again. The user opens the block’s menu on its card in
core’s basic frontend, and picks Remove block
([Menus](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html#menus)).
Core runs the board action’s batch, core’s command `remove_block` with
the args `{ id: "a" }`, through the command registry of `CoreApi`, as a
step of the origin “user”. A board action that asks the user something
returns its batch from its quick action or its advanced action ([Board
actions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.md)).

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

1.  The command registry checks each command and its args, and runs the
    command’s preflight on the board ([Running a
    command](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html#running-a-command)).
2.  The registry plans the deltas of each command. It plans each command
    of a batch on the board that results from the batch’s earlier
    commands ([Running a
    batch](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html#running-a-batch)).
3.  The registry hands every delta of the step to the store’s
    [`apply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeapply),
    with the origin.
4.  The store expands, commits and checks each delta in turn ([Applying
    a
    step](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#applying-a-step)).
5.  Once the last delta is in, the store calls the `afterStep` of each
    plugin’s class.
6.  The store announces each delta to its subscribers ([Who hears an
    edit](#who-hears-an-edit)).
7.  The scheduler hears each delta. If the delta changed a block’s
    recipe, the scheduler gives a new revision to that block and to
    every block downstream of it
    ([Revisions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html#revisions)).
8.  The store’s
    [`apply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeapply)
    returns whether the step took an undo step, and the registry’s
    `run()` resolves with that.

The scheduler does not send R anything yet. Once the current task has
ended, the scheduler works out what to send in its next pass, and starts
the third flow ([A
pass](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html#a-pass)).

### Who hears an edit

The store calls its subscribers in the order in which they subscribed
([Announcing a
step](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#announcing-a-step)).
For each board, core creates the notifications of the board, and then
the scheduler, before `CoreApi` and the hosts ([The
steps](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-steps)).
So the scheduler has raised the revisions before a host announces a
block’s new state.

The subscribers do this with each delta:

- The notifications of the board drop each notification about a block, a
  link or a stack that the delta removed
  ([`notifications.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/notifications.ts)).
- The scheduler raises the revisions, and has R forget the blocks that
  left the board
  ([Revisions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html#revisions)).
- Core calls the `onChange()` of each board option whose value changed,
  as `dark_mode` switches the page’s theme ([What a new value of a board
  option
  does](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#what-a-new-value-of-a-board-option-does)).
  Core also takes a block that left the board out of the focus and the
  selection ([What the frontend sets and the plugins
  read](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#what-the-frontend-sets-and-the-plugins-read)).
- Each host of a block’s UI announces “state” or “context” if the
  block’s state or its context changed ([A block’s
  host](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#a-blocks-host)).
- A frontend or a plugin follows the board through
  [`core.store.subscribe()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storesubscribe),
  or a component through `useBoard()` of core’s React SDK.

## Where an edit stops

An edit stops if the command registry or the store refuses it. Nothing
of the step is applied then, since the store applies a step entirely or
not at all. The registry’s `run()` rejects with a
[`CommandError`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.html#commanderror),
which says in `by` what stopped the edit ([What stops a
command](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html#what-stops-a-command)).
Core tells the user why through a notification of the code
`board_edit_failed`, unless the caller passes a notifier that takes it
([Edits that the store or the command registry
refuses](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#edits-that-the-store-or-the-command-registry-refuses)).

A submit can also stop at its host, before it reaches the command
registry. A host refuses a submit once the host is no longer bound to
its board ([A block’s
host](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#a-blocks-host),
[A board option’s
host](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#a-board-options-host)).

## Spans

A trace leads from the span of an edit’s command or batch to every
evaluation that the edit caused
([Spans](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html#spans),
[From an edit to its
evaluations](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html#from-an-edit-to-its-evaluations)).

## Undo and redo

An undo is an edit too: the store applies the inverse of the last step
as a new step, and its subscribers hear it as any other step ([Undo and
redo](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#undo-and-redo)).
An undo does not run a command, so only the store can refuse it.
