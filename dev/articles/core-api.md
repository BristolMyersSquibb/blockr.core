# Core API and the hosts

This guide covers what core gives the code of packages on the page.
Frontends and plugins get
[`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi),
through which they work on the board. A module that core mounts for one
block or one board option gets a host instead. The host holds what
concerns that block or board option, and carries `CoreApi` too, as its
member `core`. Core makes one `CoreApi` for each board that opens, and a
host each time it mounts such a module. The guide [Mounting
modules](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.md)
follows how core mounts the modules, and how long each mount lasts.

The design page [Drawing the
board](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#what-core-gives-plugins)
gives `CoreApi`. The design page [UI modules in
JS](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract)
gives the hosts. Their types are in
[`srcts/types/core-api.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/types/core-api.ts)
and
[`srcts/types/hosts.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/types/hosts.ts),
which the entry `@blockr/core` exports. Core makes `CoreApi` in
`createCore()` of
[`srcts/core/core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/core.ts),
and each host in
[`srcts/mount`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/mount),
as it mounts the module.

## Who gets `CoreApi`

Core makes `CoreApi` as each board opens, in step 9 of [Starting the
page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-steps).
It makes it on the store, the command registry and the scheduler that it
created for that board. It hands the same `CoreApi` to every piece of
code that works on the board:

| Who | Where it gets `CoreApi` |
|----|----|
| The app’s storage plugin | In the calls of its [`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload), as the page starts, and of its `controls()`, as a frontend draws them |
| The frontend | In the calls of the [`render()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#frontendmodulerender) and the [`show()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#frontendmoduleshow) of its module |
| A plugin’s UI | In the call of the [`render()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#pluginmodulerender) of its class’s `ui`, as the frontend places the plugin |
| A plugin class | In the call of its [`start`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#pluginclassstart), once the frontend has drawn |
| A board option | In the call of its `default`, where the default is a function, and in the call of its [`onChange()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optiononchange) |
| A board action | In the calls of its `run` and its `quick`, and of the `render()` of its advanced action |
| A host | As its member `core` |

So a frontend, a plugin and a block’s UI work on one board, through one
store and one command registry.

## What `CoreApi` holds

Most members of `CoreApi` come from another module of core. Core hands
each out as it is, narrowed, or with a notification of what fails:

| Member | What it gives | Where it comes from |
|----|----|----|
| [`store`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapistore) | The board, the deltas that change it, its undo history, and [`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen), which opens another board | The store, in [`srcts/store`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/store), which [The store, deltas and steps](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.md) covers |
| [`commands`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapicommands) | The command registry, through which every edit runs | [`srcts/commands`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/commands), which [The command registry](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.md) covers |
| [`boardActions`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiboardactions) | The board actions that a menu of a target offers, their menus and their advanced actions | [`srcts/actions`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/actions), which [Board actions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.md) covers |
| [`scheduler`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapischeduler) | The scheduler’s `demand()`, `evaluate()`, `invalidate()`, `status()` and `subscribe()`, without the methods that core alone calls | [`srcts/scheduler`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/scheduler) |
| [`blockRegistry()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapiblockregistry) | The block registry, as R’s reply to `hello` gives it | The store |
| [`options`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapioptions) | The board options that packages register, and the value that the board holds of each | The store |
| [`plugins`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiplugins) | The app’s plugins, the definitions of their classes, and the storage of the app’s storage plugin | `runPlugins()` of [`plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.ts) |
| [`lock`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapilock) | Whether the board lock and the load lock are on | R’s reply to `hello` |
| [`notifications`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapinotifications) | Every notification of the open board, and `notify()`, through which a plugin raises its own | The notifications of the board, in [`notifications.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/notifications.ts) |
| [`log()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapilog) | A log whose lines name a package | [`srcts/log`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/log) |
| [`focus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapifocus), [`selection`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiselection), [`onScreen`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapionscreen) | Which block has focus, which board objects the user selected, and which blocks and plugins are on screen | `CoreApi` itself (below) |
| [`show()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapishow) | Has the frontend show a block or a plugin | The `show()` of the frontend’s module |
| [`outputEvents`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapioutputevents) | What renderers report that the user did, such as a selection | The hosts of outputs (below) |
| [`request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapirequest) | A request of one of the app’s plugins, which R answers | `pluginRequest()` of [`requests.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/requests.ts) (below) |
| [`blockrOption()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapiblockroption) | A blockr option, which core asks R for once per page | The reader of blockr options, in [`blockr-options.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/blockr-options.ts) |
| [`id()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapiid), [`module()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimodule), [`mintId()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimintid) | The id of what a package defines, a module that a package offers, and a new id for an object that a batch adds | Core’s ids, the loader and the store |
| [`mountBlock()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimountblock), [`mountOutput()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimountoutput), [`mountOption()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimountoption), [`mountPlugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimountplugin) | A block’s UI, a block’s output, a board option’s UI or a plugin’s UI, mounted in an element | The mounts, which [Mounting modules](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.md) follows |

Each member links its entry in the [TypeScript
reference](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.md),
which gives its signature and its rules.

### Edits that the store or the command registry refuses

Core hands out the store and the command registry through `CoreApi` with
one change: it tells the user why either refuses an edit. The function
`refusing()` of
[`core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/core.ts)
wraps the store’s
[`apply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeapply),
[`undo()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeundo)
and
[`redo()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeredo),
and the command registry’s
[`run()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.html#commandsrun):

1.  A plugin makes an edit through `core.store` or `core.commands`, of
    whatever origin.
2.  The store or the command registry refuses the edit, and throws or
    rejects with the reason ([Where an edit
    stops](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/editing-the-board.html#where-an-edit-stops)).
3.  Core raises a notification of the code `board_edit_failed`, which
    concerns the board. It concerns no block, since core knows the
    origin of the edit but not the plugin that made it.
4.  The call still throws or rejects with the reason.

A caller that shows the reason itself, or hands it on, passes a notifier
in the call’s options. Core then hands the notification to the notifier
in place of raising it, as the assistant’s edit tool hands each refusal
to its model ([Taking a call’s
notifications](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#taking-a-calls-notifications)).
The `submit()` of a host does the same, with a notification about the
host’s block or board option.

### What a new value of a board option does

The function `createCore()` also calls the
[`onChange()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optiononchange)
of each board option that has one. This function does what a new value
does on the page, as the `onChange()` of `dark_mode` switches the page’s
theme. Core calls it at three moments:

1.  As each board opens, core calls `onChange()` with the board’s value.
    Where the board lacks the value, core first adds the board option,
    with its default or the user’s pick.
2.  As a delta sets a new value, core calls `onChange()` with that
    value.
3.  As a delta removes the value, core adds the board option again,
    which calls `onChange()` in turn.

Where `onChange()` throws, core raises a notification of the code
`on_change_failed`, about the board option. It holds until the next call
of `onChange()` returns. The notifications that a call raises through
its `notify` hold until then too.

### What the frontend sets and the plugins read

Four members carry what the frontend offers other plugins ([What a
frontend offers other
plugins](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#what-a-frontend-offers-other-plugins)):

- The member
  [`focus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapifocus)
  holds which block has focus. The frontend sets it as the user moves
  into a block, and a plugin such as the assistant reads it.
- The member
  [`selection`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiselection)
  holds the board objects that the user selected. Whatever selects board
  objects sets it, as the DAG does.
- The member
  [`onScreen`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapionscreen)
  holds which blocks and plugins are on screen. The frontend sets it
  whenever what it shows changes. It is null until the frontend first
  sets it.
- The method
  [`show()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapishow)
  has the frontend show a block or a plugin in its own way. Core gives a
  block focus, and then calls the `show()` of the frontend’s module,
  where the module has one.

Core holds focus, the selection and what is on screen outside the board,
so that nothing saves or undoes them. Each board starts with none of
them. Focus and the selection drop a board object as it leaves the
board. The frontend sets `onScreen` again itself. Core reads `onScreen`
too: it asks R for a block’s output only while the output is on screen
([Mounting
modules](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html#which-output-is-on-screen)).

### A plugin’s requests

A plugin asks R through
[`request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapirequest),
by the id of its class. The method of R’s
[`plugin_requests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/request-types.md)
for the class answers it ([A plugin’s
requests](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#a-plugins-requests)).
The function `pluginRequest()` of
[`requests.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/requests.ts)
sends it:

1.  Core has the blocks that the request reads, in `reads`, evaluated
    first, even where nothing demands them.
2.  Once each reads ready, core sends the request through the scheduler,
    with the revisions that the blocks then have.
3.  Where R replies `missing`, since a revision moved on before R ran
    the request, core has the blocks evaluated again and asks again.
4.  Each condition of R’s reply, ok or error, raises a notification
    about the plugin, unless the request’s notifier takes it. The
    notification holds until R next replies to a request of the same
    name.

Core keeps no answer of a plugin’s request, since the request may write.
It sends a plugin’s request whether or not a board is open, so that the
storage plugin’s
[`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload)
can ask R as the page starts. While no board is open, it refuses a
request that reads blocks.

### How long `CoreApi` lasts

Each `CoreApi` serves one board. As the next board opens, core aborts
the board’s signal, which ends what `CoreApi` runs:

- Every mount that it made ends, and its four mount methods throw from
  then on.
- What core kept of the board’s outputs and of the answers to requests
  goes.
- The output events reach no listener.
- Focus, the selection and what is on screen tell their listeners
  nothing more.
- Its `show()` resolves at once and shows nothing, and its
  `boardActions.mountAdvanced()` throws.

Core passes a signal beside `CoreApi` in each call into a plugin, such
as `start`. That signal aborts at the same time. So a plugin keeps
`CoreApi` only until that signal aborts. It gets the next board’s
`CoreApi` in the next call.

## The hosts

Core mounts three kinds of module that each draw one board object, and
gives each a host in place of `CoreApi`:

| Module | Host | Reference |
|----|----|----|
| The UI module of a block’s class | `BlockHost` | [Blocks](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost) |
| The renderer of a block’s output | `OutputHost` | [Outputs](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost) |
| The UI of a board option | `OptionHost` | [Board options](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost) |

A host holds what concerns the one block or board option that its module
draws. It carries the board’s `CoreApi` as `core`. Through `core`, the
module reads and edits the rest of the board, as a plugin does. A
plugin’s UI and the frontend draw more than one board object, so they
get `CoreApi` itself.

Every host follows changes through a getter and a subscription, as
`BlockHost` has `state()` and `on("state", fn)`. The getter returns the
same object until the event that announces a change fires. React’s
`useSyncExternalStore` compares what a getter returns by identity, so it
takes such a pair as it is. Core’s [React
SDK](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.md)
follows the hosts through its hooks, such as `useValue()`,
`useRequest()` and `useOutput()`.

A host keeps nothing of the board itself. The state is the store’s, and
the status is the scheduler’s. The answers and the outputs are what core
keeps for the board. So a block’s UI or its output can mount in several
places at once, each mount with a host of its own.

### A block’s host

The UI module of a block’s class gets a
[`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost),
which `blockHost()` of
[`srcts/mount/block.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/block.ts)
makes:

- It names its block in `block`, and the block’s class in `class`, since
  one module may serve several classes.
- It gives the block’s state through `state()`.
- It gives what the client knows of the block besides its state through
  [`context()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockcontext):
  its name, its status, the revision of each linked input, and the value
  of each board option that its class reads.
- It announces a change of the state or the context through `on()`, the
  state first.
- Its
  [`submit()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhostsubmit)
  runs core’s command `change_block`, as one step of the user. The store
  commits the step, and the host announces the new state, before
  `submit()` resolves. The command unsets each state arg that the change
  gives as undefined. The guide [Editing the
  board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/editing-the-board.md)
  follows the edit from there.
- Its
  [`request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhostrequest)
  sends a request of the block’s class (below).
- Its
  [`evaluate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhostevaluate)
  has the scheduler evaluate the block once with parameters, such as a
  save button’s `{ save: true }`. The block’s
  [`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
  method reads them.
- Its `notify()` raises a notification of the block’s UI module, which
  concerns the block unless it names another board object.
- Its `log` writes lines that name the package of the block’s class.
- Its `id()` and `module()` give what those of `CoreApi` give.

The host is bound to the board that it was made on and to its block.
Once another board opens or the block leaves the board, its `submit()`,
`request()` and `evaluate()` reject. So an edit never lands on a board
that opened in the meantime. A host whose mount ended still takes a
submit while the board holds its block, so that a module can submit an
edit still pending as it unmounts.

#### A request of a block class

The host sends a request of the block’s class with `blockRequest()` of
[`srcts/mount/requests.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/requests.ts):

``` mermaid
sequenceDiagram
    participant M as UI module
    participant H as Host
    participant Sch as Scheduler
    participant A as Answers
    participant R
    M->>H: request(name, args)
    H->>Sch: evaluate() the blocks that the request reads
    Sch->>R: Evaluates those that are not current
    Sch->>H: Their statuses
    H->>A: The request, at the revisions that it reads
    A->>Sch: The request, unless core keeps its answer or sends it already
    Sch->>R: The request
    R->>Sch: The reply
    Sch->>A: The reply
    A->>H: The reply
    H->>M: The answer, as R writes it
```

1.  The request names the inputs that it reads. The host has the
    scheduler evaluate the blocks that feed those inputs, even where
    nothing demands them. It rejects where one of those inputs has no
    link, or where a block that feeds one does not read ready once
    evaluated.
2.  The host sends the request through the answers that core keeps, at
    the revisions that those blocks then have. With it go the state args
    that its function names, from the request’s args or else from the
    block’s state. The parameters that the args give go with it too, and
    the values of the board options that the request reads.
3.  Where R replies `missing`, since a revision moved on before R ran
    the request, the host starts again from step 1. It gives up after
    three attempts, since only a fault in R keeps a result missing.
4.  The request resolves with the answer as R writes it, every vector as
    an array, or with a `File` for a download. Each condition of R’s
    reply raises a notification about the block, unless the request’s
    notifier takes it.

Core keeps the answers for the board, in
[`answers.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/answers.ts):

- It keeps an answer by its key: the registry id, the request’s name,
  its args, the values of the board options that it sent and the
  revisions that it read. So every block of the class shares the answer.
- A request merges with an identical one on its way to R. Once no caller
  that merged with it still waits, core gives it up, and R gets a
  cancel.
- Core drops an answer once the revisions that it read are superseded.
- Core keeps nothing of a request that its class marks volatile. It
  neither keeps nor merges an action, which R runs once per call, or a
  request that sends a file.

### A board option’s host

The UI of a board option gets an
[`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost),
which `mountOption()` of
[`srcts/mount/option.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/option.ts)
makes:

- It names its board option in `option`.
- It gives the board option’s value as the board holds it, through
  `value()`, and announces each change of the value through
  `on("value", fn)`. While the board lacks the value, as after a delta
  removed it, the host keeps the value that it gave until core adds the
  default again.
- Its
  [`submit()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhostsubmit)
  runs core’s command `set_option`.
- Its `request()` sends a request of the board option, which the package
  that defines the board option registers in R. Core never keeps the
  answer.
- Its `notify()` raises a notification of the board option’s module,
  which concerns the board option unless it names another board object.
- Its `log` writes lines that name the package that defines the board
  option.

The host is bound to the board that it was made on. Once another board
opens, its `submit()` and its `request()` reject. So an edit never lands
on a board that opened in the meantime. A host whose mount ended still
takes a submit, so that a module can submit an edit still pending as it
unmounts.

### An output’s host

The renderer of a block’s output gets an
[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost),
which `outputHost()` of
[`srcts/mount/output.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/output.ts)
makes each time core mounts the renderer:

- It names the block in `block`.
- It gives the output that core holds of the block through
  [`output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostoutput),
  its binary body through
  [`body()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostbody),
  and the parameters that the output was asked with through
  [`params()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostparams).
- Its
  [`option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostoption)
  gives the value of a board option that the output family of the
  block’s class names, as the output was asked with it.
- Its `loading()` says whether core is asking R for a newer output. Its
  `error()` says why the latest ask failed, while `output()` keeps what
  it held.
- It announces a change of any of these through `on("output", fn)`.
- Its
  [`setParams()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostsetparams)
  replaces the block’s parameters, such as a table’s page and sort.
  Every mount of the block’s output shares them, so each asks R again.
- Its
  [`request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostrequest)
  sends a request of the output class, or with the scope `"renderer"`
  one of the renderer’s own. R runs it with the result that the output
  was made from.
- Its
  [`emit()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhostemit)
  hands what the user did on the output, such as a selection, to each
  listener of
  [`CoreApi.outputEvents`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapioutputevents).
- Its `notify()` raises a notification that comes from the block and
  names the renderer. Its `log` writes lines that name the renderer’s
  package.

A request of the output goes to R with the output of the block’s current
revision:

1.  While the block reads stale or unevaluated, the host holds the
    request. Meanwhile core asks R for the output of the block’s
    revision, even where the output is off screen, as long as its
    element has a size.
2.  Once core holds that output, the host sends the request for it.
3.  Where the block reads failed, invalid or waiting, no result is in
    sight, and the request rejects at once with the block’s status.

Core keeps the answers of these requests as it keeps those of a block
class. Their key is the renderer, the output’s block and revision, the
request’s name, its args, and the board option values and parameters
that the output was asked with.

The host lasts as long as the renderer’s mount. As core unmounts the
renderer, it drops the host, after which the host announces nothing and
its `request()` rejects.

### Hosts in tests

The entry `@blockr/core/stubs` holds a stub of each host. With one, a
module’s tests run in a test runner, without R or a browser:

- A stub of a block’s host,
  [`stubBlockHost()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#stubblockhost),
  answers the module’s requests from the fixture file that the class’s R
  tests write with
  [`expect_block_fixture()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/expect_block_fixture.md).
  It keeps a record of what the module submitted.
- A stub of a board option’s host,
  [`stubOptionHost()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#stuboptionhost),
  holds the value and answers the board option’s requests from the
  answers that the test gives. It keeps a record of what the module
  submitted.
- A stub of an output’s host,
  [`stubOutputHost()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#stuboutputhost),
  holds an output, and answers a change of parameters from the fixtures
  of the output class. It keeps a record of what the renderer emitted
  and asked for.
- The function
  [`mount()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#mount)
  mounts a module with a stub of its host, as core mounts it on the
  page.
- A stub carries the `core` that the test gives, such as that of
  [`stubCore()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#stubcore),
  which starts core with R played from the protocol’s fixtures.

## The modules

### Core API

- **Entry point:** `createCore()` of
  [`core.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/core.ts),
  which
  [`srcts/core/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/core)
  offers. The type of what it makes, `CoreApi`, is in
  [`srcts/types/core-api.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/types/core-api.ts),
  which `@blockr/core` exports.
- **Data:** for the open board, which block has focus, the board objects
  that the user selected, what is on screen, and the listeners of the
  output events. It also keeps the values of the board options as each
  `onChange()` last heard them, and the notifications that each
  `onChange()` raised. The board itself is the store’s.
- **Calls:** the store, the command registry, the board actions through
  `boardActionsApi()` of
  [`srcts/actions`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/actions),
  the scheduler, the loader, the reader of blockr options and the
  notifications of the board. It makes the mounts with `createMounts()`
  of
  [`srcts/mount`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/mount),
  and runs the app’s plugins with `runPlugins()` of
  [`plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.ts).
  Its `request()` calls `pluginRequest()` of
  [`requests.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/requests.ts).
- **Tests:** the tests in
  [`plugins.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.test.ts)
  sit under `the plugins that run`, `mounting a plugin's UI`,
  `what a frontend offers other plugins` and
  `the board objects that the user selected`. The tests in
  [`requests.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/requests.test.ts)
  send a plugin’s requests. The tests under `core's notifications` in
  [`notifications.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/notifications.test.ts)
  show what core raises where an edit fails, and the tests under
  `board options` in
  [`start.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.test.ts)
  call each `onChange()`.
- **Reference:** [Core
  API](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.md),
  and
  [Requests](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Requests.md)
  for the options of a request and why one rejects.

### The hosts

- **Entry point:** the types in
  [`srcts/types/hosts.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/types/hosts.ts),
  which `@blockr/core` exports. Core makes each host in
  [`srcts/mount`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/mount):
  `blockHost()` in
  [`block.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/block.ts),
  the host in `mountOption()` of
  [`option.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/option.ts),
  and `outputHost()` in
  [`output.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/output.ts).
- **Data:** none of the board’s. Each host keeps its listeners, the
  notifications that its module raised and that still hold, and the
  board as it last heard it.
- **Calls:** the command registry, through core’s commands
  `change_block` and `set_option`, the scheduler, for evaluations and
  requests, and the answers that core keeps, in
  [`answers.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/answers.ts).
  It also calls the loader and the notifications of the board.
- **Tests:** the tests under `the host` and `a request` in
  [`block.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/block.test.ts),
  under `the host` in
  [`option.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/option.test.ts),
  and under `the renderer` and `a request` in
  [`output.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/output.test.ts).
  The tests in
  [`answers.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/answers.test.ts)
  show which answers core keeps. The stubs of the hosts have their tests
  in
  [`stubs.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/stubs/stubs.test.ts).
- **Reference:**
  [Blocks](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.md),
  [Board
  options](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.md),
  [Outputs](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.md),
  [Requests](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Requests.md)
  and
  [Stubs](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.md).
