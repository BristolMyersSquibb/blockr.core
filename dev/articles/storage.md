# Storage

This guide covers how a board leaves the page and comes back to it,
through the app’s storage plugin. It is one of the guides that [the
overview of core’s
client](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/client.md)
lists. A storage plugin saves boards and opens them. Its class gives the
storage controls, which every frontend draws with its own components,
such as the buttons Save and Open of core’s own storage plugin. The
controls save and open the board themselves, through the store that
`CoreApi` gives them. The frontend only draws them and runs them.

The design page
[Plugins](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#storage)
gives that split. The page [Drawing the
board](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#cores-basic-frontend)
gives where core’s basic frontend draws the controls. Core’s storage
plugin is in
[`srcts/storage/storage.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/storage/storage.ts),
and its tests are in
[`srcts/storage/storage.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/storage/storage.test.ts).
Its module is
[`srcts/modules/file-storage`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/modules/file-storage).
Every frontend reads the controls through core’s React SDK, in
[`srcts/react/storage.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/storage.ts),
and binds their shortcuts through
[`srcts/react/shortcuts.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/shortcuts.ts).
The basic frontend’s tests of the controls are in
[`srcts/modules/basic/index.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/index.test.tsx).
The guide [Plugins and the basic
frontend](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.md)
covers what a plugin class defines in general, and how core runs the
app’s plugins.

## What a storage plugin gives a frontend

A plugin is a storage plugin where its class has `storage`, a
[`Storage`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storage).
It has three members:

- The method
  [`controls()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storagecontrols)
  gives the storage controls, in the order in which a frontend draws
  them. A frontend calls it with its `CoreApi` and the id of the storage
  plugin’s class, as it draws.
- The method
  [`subscribe()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storagesubscribe),
  which a class may leave out, calls back whenever `controls()` would
  give something else, such as another save status. A frontend then
  calls `controls()` again.
- The method
  [`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload),
  which a class may leave out too, names a board to open in place of the
  one that R sent, as the page starts, and can learn whether that board
  opened (below).

Each storage control is a
[`StorageControl`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storagecontrol)
of one of three kinds:

| Kind | What it holds | What it does |
|----|----|----|
| A button | An id and a label, and where the plugin gives them, a tooltip, a shortcut such as “Mod+S”, and whether it is disabled | Its `run()` does what the button is for, such as saving the board |
| A menu | An id, a label and its items, which are buttons, statuses and further menus | It opens to show its items |
| A status | An id and a text, such as “Saved”, and where the plugin gives one, a tooltip | Nothing |

The id of a control names it within its list: the list that `controls()`
gives, or the items of a menu. A frontend may place a control of the top
list apart from the rest, by its id. The dock does so for each control
that its navbar names ([The dock’s
navbar](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.5#the-storage-plugins-controls)).

The controls save and open boards themselves:

- A control that saves takes the text that the store’s
  [`save()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storesave)
  writes, and puts it where the plugin keeps boards.
- A control that opens a board passes the board’s text to the store’s
  [`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen).
  Through `CoreApi`, that call starts core again for the board.
- A control such as New calls
  [`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen)
  with no text, which opens the board that R sent.

The controls leave out what a lock fixes, since `controls()` reads
[`CoreApi.lock`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapilock).
So core’s storage plugin leaves Open out under the load lock (below).

Where a control fails, the plugin tells the user why, through a
notification of its own. It raises the notification with
`core.notifications.notify()`, under the id of its class, which
`controls()` was given. The plugin alone knows its backend, and learns
whether a later save worked. So only the plugin knows when to withdraw
the notification. A frontend logs a `run()` that rejects, and raises no
notification of its own.

Core checks the class’s `storage` as it registers the class
([Registering a
class](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#registering-a-class)).

## Which plugin is the app’s storage plugin

An app runs one storage plugin at most, and every board that the app
opens saves through it ([Which plugins a board
has](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#which-plugins-a-board-has)).
R chooses the app’s storage plugin as
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
reads the app’s plugins:

1.  The function
    [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
    takes the app’s plugins in `plugins`, every plugin class of the
    available packages by default ([The app’s
    plugins](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#the-apps-plugins)).
2.  R tells a storage plugin by its class in R, which extends
    `storage_plugin`
    ([`new_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)).
    Core’s own, which
    [`new_file_storage_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
    makes, is of class
    `c("file_storage_plugin", "storage_plugin", "plugin")`.
3.  R runs core’s storage plugin only where no other row is a storage
    plugin.
4.  R stops the app where its rows still hold two storage plugins.

So an app with blockr.storage installed saves through the storage plugin
of blockr.storage ([Record storage as a
plugin](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.6)).
An app whose rows hold no storage plugin runs none, and its frontend
draws no storage controls.

In the client, a plugin is a storage plugin where its class has
`storage`. Core refuses a plugin class that has `storage` if R does not
run its plugin as the app’s storage plugin, and a class that lacks
`storage` if R does. The page then shows why in place of the board
([Registering a
class](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#registering-a-class)).
So a package keeps the two sides in step: its class extends
`storage_plugin` in R if its module gives `storage`, and only then. The
method `storage()` of
[`CoreApi.plugins`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiplugins)
gives the app’s storage plugin: the id of its class, as `plugin`, beside
its `storage`. It gives undefined if the app runs no storage plugin. It
gives the same object while the board is open, so that a hook may list
it among the dependencies of an effect. Core makes the method in
`runPlugins()` of
[`srcts/core/plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.ts).
The method finds the plugin whose class has `storage` with `inRole()` of
[`srcts/store/plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/plugins.ts).

Core’s storage plugin keeps no state, so the board holds nothing for it.
So a board that the user saved through it opens in any app, and from
then on saves through that app’s storage plugin.

## Saving a board

Core’s storage plugin gives the button Save, with no tooltip and no
shortcut. A click on Save takes these steps:

1.  The basic frontend calls the button’s `run()`.
2.  Core’s storage plugin withdraws its notification of the last Save
    that failed, if there is one.
3.  The plugin asks the store for the text of the board’s file, with
    [`save()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storesave)
    ([Saving a
    board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#saving-a-board)).
4.  The plugin names the file by the board’s id and the local time, as
    `brisk_otter_2026-11-06_14-03-09.json`.
5.  The plugin has the browser download the text, with
    [`download()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Util.html#download),
    one of core’s [general
    helpers](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html#the-helpers-for-ids-and-the-general-helpers).

The plugin asks R for nothing, as the store does not, so a board saves
through it while R is busy or gone. Where the store cannot write the
board’s text, or the browser cannot start the download, no file
downloads. The plugin then raises an error of the code
`board_save_failed` about itself, through `core.notifications.notify()`,
and logs the failure at error, with its stack. The basic frontend shows
the error as a toast, and `run()` resolves. Since the next Save
withdraws the notification first, a Save that works leaves none, and a
Save that fails again raises it anew.

## Opening a board

Core’s storage plugin gives the button Open, with no tooltip and no
shortcut, unless the load lock is on. The browser shows a file picker
only within the user’s click or key press. So neither the frontend nor
the plugin awaits anything before the picker opens.

``` mermaid
sequenceDiagram
    participant U as User
    participant F as Frontend
    participant P as Storage plugin
    participant B as Browser
    participant C as Core
    participant S as Store
    participant R
    U->>F: Clicks Open
    F->>P: run()
    P->>B: Opens the file picker
    U->>B: Picks a file
    B->>P: The file's text
    P->>C: core.store.open(text)
    C->>S: check(text)
    S->>C: What opening the board would drop
    C->>F: Ends the frontend, with all that runs for the board
    C->>R: hello
    R->>C: The reply to hello
    C->>S: Opens the board in a new store
    C->>F: render(), with a new CoreApi
    C->>P: open() resolves
```

1.  The user clicks Open, and the basic frontend calls the button’s
    `run()` at once.
2.  Core’s storage plugin asks the user for a file, with
    [`pickFile()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Util.html#pickfile),
    another of core’s [general
    helpers](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html#the-helpers-for-ids-and-the-general-helpers),
    so that the browser shows its file picker.
3.  Where the user picks no file, the plugin opens nothing.
4.  Where the user picks a file, the plugin gets the file’s text.
5.  The plugin passes the text to the store’s
    [`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen),
    which `CoreApi` gives.
6.  Core starts again for the board, as for any board that opens later
    ([Starting again for a board that opens
    later](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#starting-again-for-a-board-that-opens-later)).
    The frontend then draws the storage controls again, with the
    `CoreApi` of the new board.
7.  Once the plugins have started,
    [`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen)
    resolves with what the store dropped as the board opened. The plugin
    leaves that unread, since core has raised a notification that names
    it, which the basic frontend shows as a toast.

Where something fails, the board on the page stays open:

- Where the plugin cannot read the file, it raises an error of the code
  `board_open_failed` about itself, through
  `core.notifications.notify()`, and logs the failure at error, with its
  stack. The basic frontend shows it as a toast, and `run()` resolves.
- Where core refuses the board, or the board fails to open after all,
  core tells the user why, and
  [`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen)
  rejects with the reason, as the guide to starting the page has it. So
  `run()` rejects too, and the basic frontend logs the rejection, and
  raises nothing more.

Under the load lock, the store opens no board’s text ([Opening a
board](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#opening-a-board),
[locked
boards](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md)).
So core’s storage plugin leaves Open out there, and gives Save alone.
Under the board lock alone, it gives both, since that lock fixes only
what the board holds.

## Naming a board as the page starts

A storage plugin may name the board that the page opens first, in its
[`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload).
The storage plugin of blockr.storage names the record that the page’s
URL names ([Record storage as a
plugin](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.6)).
Core calls
[`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload)
once, as the page starts, in step 10 of [Starting the
page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-steps),
and opens the board that R sent where
[`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload)
fails ([What the page shows where core cannot
start](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#what-the-page-shows-where-core-cannot-start)).
Core calls no
[`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload)
as a later board opens, so a control such as New gets the board that R
sent. Core’s own storage plugin has no
[`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload),
so an app that runs it opens the board that R sent as its page starts.

The plugin’s
[`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload)
resolves with an object that holds the board’s text, and may hold a
function `loaded()`. Core calls `loaded()` once a board has opened, in
step 13 of [Starting the
page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-steps).
It passes whether the board that opened is the one that
[`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload)
named. That is false if core opened the board that R sent instead. The
storage plugin of blockr.storage holds the record that the page’s URL
names as open only if it is true. So when the user next saves, the
plugin adds a version to that record only if the board on the page came
from it. Core calls `loaded()` before the frontend draws the board, so
that the storage controls show that record from the first draw. The
board may still lack board options that the frontend and the plugins
require. Core adds them before the frontend draws the board, and before
it calls the `start` of each plugin. So a plugin that keeps the text of
the board that it opened takes that text in its `start`.

## How a frontend reads the controls

Core’s React SDK, `@blockr/core/react`, holds what every frontend reads
to draw the storage controls and to bind their shortcuts ([React
SDK](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.md)).
So the basic frontend and the dock read and run the controls in one way,
and each draws them with its own components. Each time that a frontend
draws the controls, it reads them afresh with
[`storageControls()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.html#storagecontrols):

1.  It calls `controls()` with its `CoreApi` and the id of the storage
    plugin’s class, which `core.plugins.storage()` gives.
2.  Of the controls of one list that share an id, it keeps the first,
    since a frontend keys each control by its id.
3.  It leaves out a control of a kind that it does not know.
4.  It keeps the controls that are left, in the order in which
    `controls()` gives them, and does the same in each menu.

If `controls()` throws, or gives what a frontend cannot read,
`storageControls()` gives no control, and gives why as `failure`. That
is an Error that names the storage plugin by its name among the app’s
plugins, as the page names it, and whose cause is what `controls()`
threw.

The hook
[`useStorageControls()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.html#usestoragecontrols)
gives what `storageControls()` gives to a component that draws the
controls. It draws the component again whenever `subscribe()` calls
back, and whenever the board changes. It stops listening as the
component goes. If `subscribe()` throws, the hook gives no control, and
gives why as `failure`, as for a `controls()` that throws, since the
controls would no longer follow the plugin. The failure holds until the
hook gets the `CoreApi` of the next board, for which it calls
`subscribe()` again. The hook writes each problem that it finds to the
page’s log once, as a line of blockr.core whose attributes name the
storage plugin’s class:

- Why the controls failed, with the stack of what `controls()` or
  `subscribe()` threw.
- Which ids two controls of one list share.

The function
[`buttonsFromControls()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.html#buttonsfromcontrols)
gives the buttons among the controls, those inside menus too. On a click
and on its shortcut alike, a frontend runs a button with
[`runButton()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.html#runbutton).
That function calls `run()` before it awaits anything, so that `run()`
still acts within the user’s click or key press. If `run()` rejects, the
function writes the error to the page’s log, as a line of blockr.core.
It raises no notification, since the plugin or core has told the user
why.

The function
[`bindShortcuts()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.html#bindshortcuts)
binds the shortcut of each button that a frontend gives it, with the
shortcuts of undo and redo:

- A key press runs the first button that matches it and is not disabled,
  in the order given.
- Holding the keys down runs the button once.
- The keys of undo and redo run undo and redo, never a button.
- In a text field, the keys stay the field’s own.
- It binds no shortcut that it cannot read.

## How the basic frontend draws the controls

Core’s basic frontend draws the storage controls in its toolbar, in
[`toolbar.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/toolbar.tsx),
with `useStorageControls()`. They are the first of its three groups of
controls, with a separator between each two: the storage controls, Undo
and Redo, and Options.

Each kind has its own look, drawn with the components of blockr.ui:

- A button is one of the toolbar’s buttons, grayed out while it is
  disabled. Its tooltip shows as the pointer rests on it, or as the
  keyboard’s focus moves to it. A disabled button takes neither the
  pointer nor the focus, so it shows its tooltip as text after it
  instead.
- A menu is a button with a chevron, which opens a list of its items. A
  menu among the items opens its own list beside its row. In a list, an
  item shows its tooltip as a line below it, and a button shows its
  shortcut at its right.
- A status is text in the muted color, with its tooltip. In a list, a
  status is an item that the user cannot pick.

The frontend binds the shortcuts of the buttons among the controls,
those inside menus too, with `bindShortcuts()`. It reads the buttons
afresh as the user presses a key, with `buttonsFromControls()` of what
`storageControls()` gives.

If the plugin’s class has no `ui`, the basic frontend shows the plugin’s
own notifications as toasts, since the frontend then does not draw a
section for the plugin ([Where each notification
shows](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#where-each-notification-shows)).

If `useStorageControls()` gives a `failure`, the toolbar draws no
control. It shows “Storage failed” in their place, with why in its
tooltip.

Under the board lock, the toolbar keeps the storage controls, since the
controls themselves leave out what a lock fixes. The dock draws the same
controls in its navbar, with the same functions of the React SDK and its
own components ([The dock’s
navbar](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.5#the-storage-plugins-controls)).

## The modules

### Core’s storage plugin

- **Entry point:** the function `coreStorage()` of
  [`srcts/storage/storage.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/storage/storage.ts),
  which
  [`srcts/storage`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/storage)
  offers, and which gives the plugin class its `storage`.
- **Data:** the function that withdraws the plugin’s notification of the
  last Save that failed, which each storage that `coreStorage()` makes
  holds. The plugin keeps no state in the board, and its buttons reach
  for the page’s document only as they run.
- **Calls:** the store’s
  [`save()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storesave)
  and
  [`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen),
  `core.notifications.notify()` and the page’s log, through `CoreApi`.
  It reaches the browser’s download and its file picker through
  `download()` and `pickFile()` of
  [`srcts/util`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/util/index.ts).
- **Tests:**
  [`storage.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/storage/storage.test.ts)
  runs the plugin on the `CoreApi` for tests,
  [`stubCore()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#stubcore),
  and plays the browser’s download, with `downloads()` of
  [`srcts/testing`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/testing),
  and its file picker, with `picking()` of `@blockr/ui/stubs`. Its tests
  sit under `core's own storage plugin`.
- **Reference:** none. No entry point of the reference exports
  `srcts/storage`, so the reference shows the plugin through its module,
  below.

### The module of core’s storage plugin

- **Entry point:** the module of the plugin class `file_storage_plugin`
  of blockr.core,
  [`srcts/modules/file-storage/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/file-storage/index.ts).
  Its default export is the class without its id, with the `storage`
  that `coreStorage()` gives. The build writes it into
  `inst/js/file-storage.js`, which core lists in R as the module of the
  class, with the class’s name, File storage
  ([`R/zzz-onload.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/R/zzz-onload.R)).
- **Data:** none. The class has no `state`, no `ui`, no `start` and no
  [`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload),
  so the board holds nothing for it.
- **Calls:** core’s storage plugin, in
  [`srcts/storage`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/storage).
- **Tests:** the `CoreApi` for tests, `stubCore()`, serves this module
  wherever R’s reply names the class, as the fixture’s reply does. So
  the tests under `the plugins that run` in
  [`plugins.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.test.ts)
  and under `the toolbar` in
  [`index.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/index.test.tsx)
  run it.
- **Reference:** the section
  [file-storage](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Basic-frontend-and-plugins.html#file-storage)
  of the page Basic frontend and plugins.

### The storage that `CoreApi` gives

- **Entry point:** the method `storage()` of
  [`CoreApi.plugins`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#property-coreapiplugins),
  which `runPlugins()` of
  [`srcts/core/plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.ts)
  gives.
- **Data:** the object that it gave last, which it gives again until the
  storage plugin’s class or its storage changes. It reads the plugin
  classes that the store holds registered, and the app’s plugins from
  R’s reply to `hello`.
- **Calls:** the function `inRole()` of
  [`srcts/store/plugins.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/plugins.ts),
  which finds the app’s plugins whose class has `storage`. As core
  registers a class, `createRegistrations()` of
  [`srcts/store/registrations.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/registrations.ts)
  checks its `storage`. As the page starts, `askStorage()` of
  [`srcts/core/start.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
  finds the storage plugin with `inRole()` too, and calls
  [`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload).
  Then `tellOpened()` calls the `loaded()` that it resolved with, once
  the board has opened.
- **Tests:** the tests under `the plugins that run` in
  [`plugins.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/plugins.test.ts)
  give a frontend core’s storage plugin, another in its place, or none.
  The tests under `registering` in
  [`store.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/store/store.test.ts)
  refuse a `storage` of the wrong kind. The tests under
  `starting the page` and `a board opened later` in
  [`start.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.test.ts)
  call
  [`load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload),
  and open the board that it names or keep R’s. They also check what
  `loaded()` learns, and that core calls it once, as the page starts.
- **Reference:** [Saving and
  opening](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storage),
  with `Storage` and `StorageControl`, and [Core
  API](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi).

### The storage controls of the React SDK

- **Entry point:** the functions `storageControls()`,
  `useStorageControls()`, `buttonsFromControls()` and `runButton()` of
  [`srcts/react/storage.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/storage.ts).
  With them comes `bindShortcuts()` of
  [`srcts/react/shortcuts.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/shortcuts.ts),
  with `UNDO_SHORTCUTS` and `REDO_SHORTCUTS`. The entry point
  `@blockr/core/react` exports them all.
- **Data:** no copy of the controls. The functions read them afresh, as
  a frontend draws them and as the user presses a key. The hook keeps
  how often `subscribe()` called back, or why it threw, as the snapshot
  that React’s `useSyncExternalStore()` reads. It also keeps the
  problems that the page’s log got last, so that the log gets each once.
- **Calls:** the methods `storage()` and `appPlugins()` of
  `core.plugins`, the store’s `board()`, `subscribe()`, `undo()` and
  `redo()`, and the page’s log, through `core.log()`. The shortcuts read
  a key press with `matchesShortcut()` of `@blockr/core/util`, in
  [`srcts/util/shortcuts.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/util/shortcuts.ts).
- **Tests:**
  [`storage.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/storage.test.tsx)
  reads the controls of a storage plugin that each test sets, on the
  `CoreApi` for tests,
  [`stubCore()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#stubcore).
  Its tests sit under `storageControls()`, `buttonsFromControls()`,
  `runButton()` and `useStorageControls()`. The tests in
  [`shortcuts.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/react/shortcuts.test.ts)
  press the keys of undo, of redo and of a button, with every set of
  modifiers.
- **Reference:** the sections Storage controls and Shortcuts of the page
  [React
  SDK](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.md).

### The storage controls of the basic frontend

- **Entry point:** the `render()` of the basic frontend, in
  [`srcts/modules/basic/index.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/index.tsx).
  It draws the toolbar with
  [`toolbar.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/toolbar.tsx),
  and binds the shortcuts with `bindShortcuts()`. The guide [Plugins and
  the basic
  frontend](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.md)
  covers the rest of the frontend.
- **Data:** no copy of the controls. The toolbar reads them afresh as it
  draws, and the shortcuts as the user presses a key.
- **Calls:** the storage controls of the React SDK. The toolbar draws
  them with `useStorageControls()`, and runs a button on a click with
  `runButton()`. The frontend gives `bindShortcuts()` the buttons that
  `buttonsFromControls()` takes from what `storageControls()` gives.
- **Tests:** the tests under `the storage controls` in
  [`index.test.tsx`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/basic/index.test.tsx)
  draw the controls of a storage plugin that each test sets. Those under
  `the toolbar` save and open a board through core’s storage plugin, and
  those under `a locked board` draw the controls under each lock.
- **Reference:** the section
  [basic](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Basic-frontend-and-plugins.html#basic)
  of the page Basic frontend and plugins.
