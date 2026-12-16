# The React SDK, the binding and the controls

This guide covers what core gives the UIs of modules to draw with and to
bind their inputs with. Core ships it to packages as four entries:

- Its React SDK, `@blockr/core/react`: the hooks through which a
  component follows its host or `CoreApi`, and the helpers that make a
  module from a component. It also holds what every frontend reads to
  draw the storage controls, and to bind the shortcuts of undo, redo and
  the buttons among those controls.
- Its components, `@blockr/core/components`: the block icon, the status
  dot, the field that renames in place, the list of notifications and a
  frontend’s toasts.
- Its binding, `@blockr/core/binding`: the binding of a control to one
  value that its host holds, and the requests that a module follows.
- Its controls, `@blockr/core/controls`: blockr.ui’s inputs, each bound
  to one value, for a module written without React.

Core’s own UIs draw with them, and so do the UIs of other packages. The
vignette [Create a block
class](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/create-block.md)
shows how a block class’s UI module uses them. This guide shows how they
work inside. It also covers the two other entries that a module may
import: the helpers for ids, `@blockr/core/ids`, and the general
helpers, `@blockr/core/util`.

The design page [UI modules in
JS](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#react)
gives the React SDK. Its section [The
contract](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract)
gives the rules by which a control shows and submits a value, which the
binding keeps. The design page [Building on
blockr.ui](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-bundle)
gives why the SDK and the components are two entries. The design page
[The components of
blockr.ui](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.3)
gives the components that they draw with.

## How the entries build on each other

The binding needs neither the DOM nor React. The other entries build on
it:

1.  The hook `useValue()` binds a value through `bind()`, and the hook
    `useRequest()` follows a request through `follow()`.
2.  The controls bind each of their inputs through `bind()`, and follow
    requests through `follow()`. They draw the inputs with React, in an
    element that they give the module.
3.  The components draw with blockr.ui’s components, and follow core
    through the hooks. The status dot, for one, follows the block’s
    status with `useStatus()`.

So an input of blockr.ui keeps the same rules wherever it is bound. That
holds in a module written in React, in a module written without React,
and in core’s own UIs.

The React SDK holds what draws nothing. Of blockr.ui, it imports only
the interface `Bound`, which `useValue()` returns, and only as a type.
So a page whose UIs bind their values with the hooks, but draw with
neither blockr.ui’s components nor React Aria’s, loads no React Aria.
The components draw with blockr.ui’s, so they make an entry of their
own.

## How the entries reach a module

Every module on the page runs the one copy of each entry that core
ships, and so does core’s runtime ([The files of the
page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html#the-files-of-the-page)).
So a module always runs the SDK of the core that it runs on.

A package that ships its modules without a build can also reach the
controls through the host. Core offers them to the modules of other
packages as its module `controls`. A module loads it with
`host.module(host.id("blockr.core", "controls"))`. R serves the same
file, `blockr-core-controls.js`, under both names.

## The binding

A binding ties a control to one value that the host holds. The value is
one of three:

- A state arg of a block, by its name.
- The value of a board option, by the board option’s id.
- A value that a function reads from a block’s state. A second function
  then builds the change of the state that the control submits.

The two functions serve a control that sets several state args, or edits
part of one. The merge block’s select of the join type is such a
control, since two state args make the join type. So is a text field
that edits one condition in a list of conditions.

The binding keeps the rules of [the
contract](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract):

- It shows the value as the host holds it, and shows it again whenever
  it changes, since undo, the assistant and plugins change it too. While
  the user is typing in the control, it shows nothing that the host
  announces.
- It submits only when the user acts, never to fill in a value once data
  arrives.
- It submits a pick at once, through `commit()`. It submits typing once
  the user pauses for `PAUSE`, 500 milliseconds, through `type()`. It
  submits typing at once where the user presses Enter or leaves the
  control, through
  [`flush()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.html#bindingflush).
  So a burst of typing is one edit, and one step that undo takes back.
- It builds each change from the state as the host holds it at that
  moment. So an edit made meanwhile stays, such as a condition that the
  assistant added to the list. It submits nothing that the host holds
  already.
- If the host refuses a submit, core tells the user why through a
  notification, unless the binding passes a notifier with the submit
  ([Edits that the store or the command registry
  refuses](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#edits-that-the-store-or-the-command-registry-refuses)).
  Every input of core’s passes one.

### Typing into a text field

A user types into a text field that is bound to a block’s state arg:

``` mermaid
sequenceDiagram
    participant U as User
    participant I as Input
    participant B as Binding
    participant H as Host
    participant C as Core
    U->>I: Types
    I->>B: type()
    U->>I: Types on
    I->>B: type()
    Note over B: 500 ms pass without a keystroke
    B->>H: state()
    H->>B: The state as it is now
    B->>H: submit() with the change
    H->>C: Runs the command change_block
    C->>H: The store has applied the step
    H->>B: Announces state
    B->>I: Shows the value, where it changed
    H->>B: submit() resolves
    B->>I: settled(null)
```

1.  At each keystroke, the input hands the binding what the user typed,
    through `type()`.
2.  The binding keeps the value, and starts its pause again. Until the
    pause ends, the binding shows nothing that the host announces.
3.  The pause ends, as 500 milliseconds pass without a keystroke.
4.  The binding reads the state from the host, and builds the change
    from it. Where the host holds that value already, the binding
    submits nothing.
5.  The binding submits the change through the host’s `submit()`, with
    its notifier.
6.  The host runs core’s command `change_block` through the command
    registry, as one step of the user ([A block’s
    host](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#a-blocks-host)).
    The guide [Editing the
    board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/editing-the-board.md)
    follows that step.
7.  The host announces the new state. The binding shows the value, where
    it differs from the value that it showed last.
8.  The binding hands the input how the submit ended, through `settled`:
    null, or why the host refused it.

A pick goes through the same steps from step 4, at once. Where the host
refuses a pick, the binding shows the value that the host holds again.

### Two functions, and a board option

Given two functions, the binding calls the second only as it submits. It
hands the function the value and the state as the host holds it then.
Where the function throws, no host sees the change. The binding then
logs what the function threw, at error, through the host’s log. Unless
it has a notifier, it also raises a notification of the code
`change_failed` about the block, and withdraws it once a later change
builds.

The binding of a board option takes the board option’s id as its key, as
the host gives it in `option`. It compares the package and the id of the
key, since the binding holds no table of ids. A board option always
holds a value, so its binding refuses `unset()`.

### Following a request

The function `follow()` follows a request of a block’s class or of a
board option:

1.  It asks the request at once, and calls `loading` as it asks.
2.  It asks again whenever what the request reads changes: the args,
    what `reads` gives, or the revisions of the block’s linked data
    inputs. It tells these apart by their JSON text.
3.  As it asks again, it gives up the request in flight. So it hands on
    only the answer of the latest request.
4.  Its `refresh()` asks again, as after the user opened a directory.
    Its `release()` gives up the request in flight, and stops following
    the host.

Between the call of `loading` and the answer, the last answer is for
older data. So a module marks no value as missing from it meanwhile. A
module that draws with the controls calls `setOutdated(true)` in
`loading` on each input that the request feeds, and `setOutdated(false)`
in `answer`.

## The hooks of the React SDK

Each hook follows a source as React’s `useSyncExternalStore()` follows a
store. The source’s getter gives a snapshot, which stays the same object
until the source announces a change. So a component draws again only
when what it reads changes.

| Hook | What it gives | What it follows |
|----|----|----|
| `useValue()` | The interface `Bound` of blockr.ui, through which an input shows and submits a value | A binding, from `bind()` |
| `useRequest()` | The last answer of a request, why the latest ask failed, and whether the request is being asked | A followed request, from `follow()` |
| `useOutput()` | What an output’s host holds, as `OutputSnapshot` | The host’s announcement `output` |
| `useBoard()` | The board, or what a function takes from the board | The store |
| `useHistory()` | Whether the undo history holds a step to undo and a step to redo | The store |
| `useStatus()` | A block’s status | The scheduler, which names each block whose status changed |
| `useNotified()` | The notifications about a board object, or every notification of the board | The notifications of `CoreApi` |

The first three take a host. The last four take `CoreApi`, or the part
of it that they read. The UI of a plugin gets `CoreApi`, and every other
module that core mounts reaches it through its host’s `core`. So a
block’s UI follows the status of another block with
`useStatus(host.core, id)`.

## What a frontend reads

The React SDK also holds what every frontend reads to draw the storage
controls and to bind its shortcuts. These draw nothing, so each frontend
draws the controls with its own components.

- The hook `useStorageControls()` gives the storage controls of the
  app’s storage plugin, as `storageControls()` reads them afresh. It
  draws its component again whenever the storage’s `subscribe()` calls
  back, and whenever the board changes. Unlike the hooks above, it gives
  a new object each time that the component draws.
- The functions `buttonsFromControls()` and `runButton()` find the
  buttons among the controls, and run one on a click or on its shortcut.
- The function `bindShortcuts()` listens on the page’s document for the
  shortcuts of undo and redo, `UNDO_SHORTCUTS` and `REDO_SHORTCUTS`, and
  for the shortcut of each button that the frontend gives it.

The guide
[Storage](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.html#how-a-frontend-reads-the-controls)
covers how they read the controls and the key presses. The toasts of a
frontend draw with blockr.ui’s queue of toasts, so `createToasts()` sits
among the components instead. It makes a toast of each notification that
the frontend’s rule picks, and closes the toast as core withdraws the
notification ([Where each notification
shows](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#where-each-notification-shows)).

### How `useValue()` binds

1.  As the component first draws, the hook reads the value from the host
    itself.
2.  Before the browser paints, the hook starts its binding, in a layout
    effect, so that no event of the user comes before it.
3.  The binding hands the hook each value that it shows, and why the
    host refused a submit. The hook keeps both in React’s state, and
    gives them as `value` and `error` of `Bound`.
4.  The hook passes the host a notifier with each submit, so that core
    raises no notification of a refusal that the input shows below
    itself.
5.  As the component unmounts, the hook releases the binding, which
    submits typing still pending.

Given two functions, the hook binds with the functions of the latest
render. Those may read another value from the state than the functions
before them, as where an input moves to another condition of a list. The
hook then submits what the user typed with the functions before, and
binds anew.

The hook `useRequest()` asks again before the browser paints as well. So
no frame shows the answer for the last parameters with `loading` false.

### How `useBoard()` takes part of the board

Given a function, the hook gives what the function takes from the board,
such as each block’s name. That is plain data, which the hook compares
with `jsonEqual()`. Where the new data equals the last, the hook gives
the last object again, and the component does not draw again. So a
change of another part of the board, such as a block’s state, draws
nothing.

## Making a module from a component

The function `reactModule()` makes a module of any kind from a
component: the UI of a block class or of a board option, a renderer, or
the `ui` of a plugin class. Core mounts it as it mounts any module:

1.  Core calls the module’s `render()`.
2.  The module creates a React root in the element that core gave.
3.  The module draws the component in the root, inside `flushSync()`, so
    that the component has drawn before `render()` returns.
4.  The module returns its cleanup. Core runs the cleanup as it unmounts
    the module, and the cleanup unmounts the root.

The component gets every argument of `render()` but the element. These
are `host` and `signal` for the UI of a block class, the UI of a board
option and a renderer. For the `ui` of a plugin class, they are `core`,
`plugin` and `signal`.

The function `outputRenderer()` makes a renderer of an output class from
a component. It draws the component inside a renderer of its own, which
follows the output’s host with `useOutput()`:

- It hands the component the output, typed by the output class’s
  contract, with its body, its parameters, `loading`, `error` and the
  host.
- While core asks R for a newer output, it marks itself busy with
  `aria-busy`, and dims what the component drew.
- Where the component throws, it draws nothing in the component’s place,
  and logs what the component threw, at error, through the host’s log.
  It raises a notification of the code `render_failed` through the
  host’s `notify()`. The notification holds until the component draws
  another output, or until the renderer unmounts.
- It draws nothing of `error`, why the latest ask failed. Core raises
  that as a notification about the block, which the frontend places.

## Running an edit

A UI makes an edit of the user through the function `runCommand()`. It
runs a command of the command registry, or a batch of them, through
`core.commands.run()`, as one step of the user. It resolves with whether
the edit ran. If the store or the command registry refuses the edit,
core tells the user why, as a notification of the code
`board_edit_failed` ([Edits that the store or the command registry
refuses](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#edits-that-the-store-or-the-command-registry-refuses)).
So the UI learns only whether the edit ran. A control needs no more, as
where it gives the focus back once the edit has run.

## The components

Each component draws something that every frontend and plugin draws
alike:

| Component | What it draws | What it reads |
|----|----|----|
| `BlockIcon` | The block icon of a class, in the colour of the class’s category, with a tooltip that names the class where asked | The class’s entry in the block registry, and the colour of the category, from a CSS variable that R writes into the page’s head from the blockr option `category_colors` |
| `StatusDot` | The status dot of a block, with a tooltip that says what the status means | The block’s status, through `useStatus()`, and the notifications about the block, through `useNotified()` |
| `NameField` | The field that renames in place, blockr.ui’s `TextField` | The name that it shows, and what the user types |
| `NotificationList` | A list of notifications, in the message style of blockr.ui’s design system | The notifications given, such as those that `useNotified()` gives |

The status dot reads failed while an error about the block’s output
concerns the block, though the block’s status is ready. That is R’s
error of the request `output`, or core’s notification of the code
`output_unanswered`. A stale block is the exception, since its errors
were raised for inputs that it no longer has. The design page [Drawing
the
board](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#the-block-icon-and-the-status-dot)
gives the block icon and the status dot. The caller places each
component through the classes that it passes, as the dock puts the
status dot on the lower right corner of the block icon.

## The controls

The function `controls()` gives a module written without React the
inputs of blockr.ui. It binds each input as `useValue()` binds one. It
takes the host and the signal with which core mounted the module:

1.  The function creates an element, `el`, and a React root in it. The
    module puts `el` into its own element.
2.  Each call of the module, such as
    [`text()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Controls.html#controlstext)
    or `comboBox()`, binds its key, or its two functions, with `bind()`,
    and adds an input to the controls.
3.  The controls draw again before each such call returns, inside
    `flushSync()`. They also draw again whenever a binding shows a value
    or settles a submit. So a module and its tests find the inputs in
    `el` as they are, with no wait for React.
4.  The module returns `cleanup` from its `render()`. Core calls it as
    it unmounts the module, and the controls call it themselves as core
    aborts the signal.
5.  The cleanup submits typing still pending, gives up the requests in
    flight, and unmounts the root, which empties `el`.

Each input says below itself why the host refused what it submitted, so
its binding passes the host a notifier. A widget of the module’s own
binds through the `bind()` of the controls. The line below the controls
shows why the host refused what the widget submitted. The module’s calls
of `alert()` fill that line too. The calls `setItems()`, `setMaxValue()`
and `setOutdated()` change a select or a number field after it is made,
as an answer comes. While its items may be for older data, a select
keeps them, and marks no value that they lack.

## The helpers for ids and the general helpers

Two more entries hold helpers that a module may import:

- The helpers for ids, `@blockr/core/ids`, in `srcts/ids`. The function
  `idText()` names an id in a message, as “head_block of blockr.core”,
  and `isIdRecord()` says whether a value holds a package and an id, as
  JSON holds an id.
- The general helpers, `@blockr/core/util`, in `srcts/util`. The
  functions `own()`, `isObject()`, `jsonEqual()`, `errorMessage()`,
  `asError()`, `listing()`, `asNumber()` and `asLogical()` work on plain
  data, on errors and on the text of messages. Two more move a file
  between the page and the user’s disk. The function `download()` has
  the browser download a text as a JSON file of the name given, or a
  blob as it is, such as a zip file. It puts a text in a blob of the
  type `application/json`, and clicks a hidden link to the blob that
  names the file. It removes the link at once, and frees the blob’s URL
  once the download has started. The function `pickFile()` asks the user
  for a JSON file, and resolves with its text, or with null where the
  user picks none. It adds a hidden file input that takes JSON files to
  the page, and clicks it, so that the browser shows its file picker. It
  removes the input once the user has picked a file or none, and rejects
  where the browser cannot read the file. The Save and the Open of
  core’s storage plugin call them
  ([Storage](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.html#saving-a-board)),
  and another storage plugin may call them too. Since a browser shows
  its file picker only within the user’s click or key press, a caller
  calls `pickFile()` before it awaits anything. The helpers for keyboard
  shortcuts read a shortcut as core writes one, such as “Mod+S”, with
  Mod either Ctrl or Cmd. The function `matchesShortcut()` says whether
  a key press matches a shortcut, and `ariaShortcuts()` names shortcuts
  as `aria-keyshortcuts` takes them. The function `shortcutLabel()`
  names a shortcut as a tooltip or a menu shows it, as “⌘S” on a Mac and
  “Ctrl+S” elsewhere, and `onMac()` says whether the window that it is
  given runs on a Mac.

Neither entry keeps a table of ids, and neither needs `core`. So code
that gets no `core` uses them too, such as a package’s build script, or
the code of a plugin’s class that reads the plugin’s state. Only
`download()` and `pickFile()` need a page. They reach for its document
only as they run, so a build script, which runs in Node, may still
import `@blockr/core/util`. The function `onMac()` reads only the window
that it is given.

Core’s own code uses them as well. It imports them through
`srcts/internal`, the module of the helpers that core keeps to itself.
That module takes these helpers from `srcts/ids` and `srcts/util`, and
passes them on. Core’s runtime still runs the copy that the page’s
import map serves, as every module does ([The files of the
page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html#the-files-of-the-page)).
Core’s table of ids, which makes the ids that `CoreApi.id()` gives,
stays in core’s runtime alone ([What fails the
build](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html#what-fails-the-build)).

## The modules

### The binding

- **Entry point:**
  [`srcts/binding/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/binding/index.ts),
  which offers `bind()`, `follow()`, `PAUSE` and `strings()` from
  [`binding.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/binding/binding.ts).
- **Data:** each binding holds the value that it showed last, what the
  user typed while it waits for the pause, the timer of the pause, and
  whether it has ended. It keeps no copy of the state, and reads the
  host whenever it shows or submits. A followed request holds what it
  read as it last asked, and the controller of the request in flight.
- **Calls:** the host alone. Of a block’s host, it calls `state()`,
  `context()`, `submit()`, `request()`, `notify()` and `log`, and hears
  the announcements `state` and `context`. Of a board option’s host, it
  calls `value()`, `submit()` and `request()`, and hears the
  announcement `value`.
- **Tests:**
  [`binding.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/binding/binding.test.ts),
  under `a binding`, `a binding made with two functions` and
  `a followed request`.
- **Reference:**
  [Binding](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Binding.md).

### The React SDK

- **Entry point:**
  [`srcts/react/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/index.ts),
  which offers the hooks of
  [`hooks.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/hooks.ts),
  `reactModule()` and `outputRenderer()` of
  [`module.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/module.tsx),
  and `runCommand()` of
  [`edits.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/edits.ts).
  It also offers the storage controls of
  [`storage.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/storage.ts),
  and `bindShortcuts()` of
  [`shortcuts.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/shortcuts.ts).
- **Data:** the hooks keep what they give in React’s state. The hook
  `useOutput()` keeps the last snapshot of each host as well, and
  `useStorageControls()` the problems that the page’s log got last.
- **Calls:** the binding, the hosts, and the store, the scheduler, the
  notifications, the command registry, the app’s storage plugin and the
  page’s log, through `CoreApi`. The shortcuts read a key press with
  `matchesShortcut()` of `srcts/util`.
- **Tests:** the tests in
  [`binding.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/binding.test.tsx)
  bind blockr.ui’s inputs with `useValue()`, with a key and with two
  functions, and follow a request with `useRequest()`. The tests in
  [`hooks.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/hooks.test.tsx)
  cover `useNotified()`, `useHistory()` and `useBoard()`, those in
  [`module.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/module.test.tsx)
  cover `reactModule()` and `outputRenderer()`, and those in
  [`edits.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/edits.test.ts)
  cover `runCommand()`. The tests in
  [`storage.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/storage.test.tsx)
  cover the storage controls, and those in
  [`shortcuts.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/shortcuts.test.ts)
  cover `bindShortcuts()`. A test of the CoreApi for tests has a block’s
  UI follow another block through its host’s `core`
  ([`core.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/stubs/core.test.ts)).
- **Reference:** [React
  SDK](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.md).

### The components

- **Entry point:**
  [`srcts/components/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/components/index.ts),
  which offers a component from each file beside it, and the toasts of
  [`toasts.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/components/toasts.ts).
- **Data:** none of their own, but the name field and the toasts. The
  name field holds what the user typed until the edit ends, and whether
  it refused an empty name. The toasts hold the key of each toast by the
  id of its notification, and the notifications whose toast faded or
  that the user closed.
- **Calls:** blockr.ui’s `Tooltip`, `TooltipTrigger`, `Focusable`,
  `TextField` and `ToastQueue`, the hooks `useStatus()` and
  `useNotified()`, and the notifications of `CoreApi`.
- **Tests:** a test file beside each component:
  [`block-icon.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/components/block-icon.test.tsx),
  [`status-dot.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/components/status-dot.test.tsx),
  [`name-field.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/components/name-field.test.tsx)
  and
  [`notifications.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/components/notifications.test.tsx).
  The tests of the toasts are in
  [`toasts.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/components/toasts.test.ts).
- **Reference:**
  [Components](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Components.md).

### The controls

- **Entry point:**
  [`srcts/controls/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/controls/index.ts),
  which offers `controls()` of
  [`controls.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/controls/controls.tsx),
  with `PAUSE` and `strings()` of the binding.
- **Data:** the inputs in the order that they were made, their bindings,
  the requests that the controls follow, the line that `alert()` fills,
  and whether the controls have ended.
- **Calls:** the binding, and blockr.ui’s `FormLayout`, `TextField`,
  `NumberField`, `ComboBox` and `Checkbox`.
- **Tests:**
  [`controls.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/controls/controls.test.ts),
  under `the controls of a block's UI`,
  `the controls of a block's UI given two functions in place of a key`
  and `the controls of a board option's UI`. The test in
  [`index.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/controls/index.test.ts)
  gives the controls to a module that its package does not build,
  through `host.module()`.
- **Reference:**
  [Controls](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Controls.md).

### The helpers for ids and the general helpers

- **Entry points:**
  [`srcts/ids/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/ids/index.ts)
  and
  [`srcts/util/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/util/index.ts).
- **Data:** none.
- **Calls:** nothing, but `isIdRecord()`, which checks the name of a
  package with `isPackageName()` of `srcts/internal`.
- **Tests:**
  [`srcts/ids/index.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/ids/index.test.ts),
  [`srcts/util/index.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/util/index.test.ts),
  for `download()` and `pickFile()`
  [`srcts/util/files.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/util/files.test.ts),
  and for the shortcuts
  [`srcts/util/shortcuts.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/util/shortcuts.test.ts).
- **Reference:**
  [Ids](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Ids.md)
  and
  [Util](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Util.md).
