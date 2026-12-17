# Core API

What core gives a frontend and a plugin, through which they work on the
board.

Import them from `@blockr/core`.

## CoreApi

Defined in:
[srcts/types/core-api.ts:31](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L31)

What core gives a frontend and a plugin, through which they work on the
board, as Drawing the board has it
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#what-core-gives-plugins>).
Core makes one for each board that opens, and ends it as the next board
opens, with the signal that the load() of the app’s storage plugin, the
`ui` and the `frontend` of every plugin class and every plugin class’s
start get beside it. The other modules that core mounts inside a
frontend’s layout, a block’s UI, a board option’s UI and a renderer, get
a host, a
[`BlockHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockhost),
an
[`OptionHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#optionhost)
or an
[`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost),
which carries CoreApi as `core`. The guide Core API and the hosts says
who gets CoreApi, what each member gives and how long CoreApi lasts
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html>).

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `store` | `readonly` | [`Store`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#store) | The store of the board. Its open() starts core again in place for the board given as its text, which opens with a CoreApi of its own, once this store has checked the board. Given no text, open() opens the board that R sent in the same way, as a storage plugin’s New does, under the load lock too, since the lock fixes the app to that board. It then opens the board of R’s reply to the hello with which core starts again, and calls no load() of the storage plugin. Where this store refuses the board, core tells the user why through a notification of the code `board_open_failed`, and open() rejects with the reason. Where it refuses a delta, an undo or a redo, of whatever origin, core tells the user why through a notification of the code `board_edit_failed`, and the call still throws the reason. Where its read() leaves anything out of the board that it reads, core tells the user what through a notification of the code `board_objects_dropped`, as it does as a board opens. A call whose caller shows the notification itself, or hands it on, passes a notifier in its options, which takes the notification in place of core, as [`Notifier`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notifier) has it. | [srcts/types/core-api.ts:52](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L52) |
|  `commands` | `readonly` | [`Commands`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Commands.html#commands) | The command registry, for menus and shortcuts. Where it or the store refuses a command, or a batch, of whatever origin, core tells the user why through a notification of the code `board_edit_failed`, and run() still rejects with the reason, unless the call’s notifier takes the notification, as for the store. | [srcts/types/core-api.ts:60](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L60) |
|  `boardActions` | `readonly` | `object` | The board actions: what users trigger from menus, buttons and gestures, on the board, on one of its board objects, on an input of a block or on a selection of board objects, which run commands of any package, each batch as one undo step of the user (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#a-board-action>). An input’s target names the block and the input, as { block: “b”, input: “y” }, with the input “” for the next place of a variadic block. Core hands it only to a board action whose `on` names inputs. Core registers its own and those that the classes of the app’s plugins list in `boardActions`, for each board that opens. The guide to board actions follows how core offers them in menus and runs them (<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html>). | [srcts/types/core-api.ts:77](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L77) |
| `boardActions.on` | `public` | (`target`) =\> readonly [`BoardAction`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#boardaction)\[\] | The board actions that a menu of the target offers: each whose `on` names the kind of the target, and whose `offers` passes for it or which has none. Core’s come first, in the order of their table, then each package’s, in the order of the app’s plugins and as its class lists them. Of the board actions that name a role, it gives only the one that plays the role in the app, in the place of the role’s default (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#roles>). It throws for what is no target, and gives none while the store holds no board. | [srcts/types/core-api.ts:89](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L89) |
| `boardActions.menu` | `public` | (`target`, `opts`) =\> `void` | Opens the menu of the target at the anchor, with a row for each board action that on() gives the target, showing its label, its icon, its detail for the target and its category, in core’s menu, which core draws whichever package opens it, and runs by the rules of a quick action (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#the-menus-of-board-objects>). Picking a row closes the menu and runs the board action’s run, as trigger() does, or opens its quick action as the menu’s next level, in which a pick that returns a batch closes the menu and runs the batch. It opens the board action’s advanced action instead where the board action has no quick action, or its quick gives no level for the target. A click on the open icon of a level of a quick action, or of an item, closes the menu and opens the advanced action too. Each batch runs with the commands that `extend` returns at its end, as one step of the user. Where the store or the command registry refuses the batch, core tells the user why through a notification of the code `board_edit_failed`, and where `run` throws, rejects or returns no batch, through one of the code `board_action_failed`. The notifier takes either in place of core, with the board action. It opens no menu where on() gives the target none, or for a block that serve() serves alone, which shows no menu, and it closes the menu that is open. The keyboard’s focus returns to `el` as the menu closes, and core then calls the caller’s closed(). If menu() opens no menu, core calls closed() at once. It throws for what is no target, and for options without `el` and `anchor`. | [srcts/types/core-api.ts:116](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L116) |
| `boardActions.trigger` | `public` | (`id`, `target`, `opts`) =\> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\> | Triggers the board action with the id given on the target, as core.id(“blockr.core”, “rename_action”), as a button or a gesture does, or the one that plays the role with the id given, a string, as “append_block_role”, so that a caller that relies on what a board action does meets the app’s pick. It runs nothing where on() leaves the board action out for the target, as under the board lock for every board action of core’s but Copy block ID, and nothing for the id of a board action that names a role that it does not play. Otherwise: - Where the board action asks the user nothing, it runs the batch that its `run` returns, or that a promise of its `run` resolves with, with the commands that `extend` returns at its end, as one step of the user. Where `run` throws, rejects or returns no batch, core tells the user through a notification of the code `board_action_failed`, about the plugin whose class lists the board action. - Where the board action has a quick action, it opens the quick action at `anchor`, or at the box of `el`, as a menu of core’s, which runs the batch of a row as menu() does, and closes the menu that is open. The keyboard’s focus returns to `el` as the menu closes. For a block that serve() serves alone, which shows no menu, the menu closes at once. - Where the board action has an advanced action alone, or its quick gives no level for the target, it opens the advanced action in its place: the caller’s `advanced`, or else the frontend’s place, or else core’s dialog, from which the keyboard’s focus returns to `el`. Where the store or the command registry refuses the batch of a run or a row, core tells the user why through a notification of the code `board_edit_failed`. The notifier takes either notification in place of core, with the board action. It resolves once the batch has run, or once the menu has closed without one, and rejects with the refusal or the failure. For an advanced action, it resolves once the advanced action ends: once its done() has run a batch, or its place has closed without one. A batch that the store refuses there leaves the advanced action open, whose done() rejects with the refusal. Core runs the batch of its done() with the caller’s `extend` and notifier, as for menu(). It rejects for an id that no board action or role has, for what is no target, and for options without `el`. | [srcts/types/core-api.ts:154](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L154) |
| `boardActions.mountAdvanced` | `public` | (`el`, `id`, `target`, `picked?`) =\> () =\> `void` | Renders the advanced action of the board action with the id given on the target in the element, or of the one that plays the role with the id given, which a plugin gives as room of its own, as the Edit board plugin shows the advanced action of Add block, until the function that it returns runs. The advanced action gets `picked` where given. There its done() runs the batch as one step of the user, and core renders the advanced action again, so that it is ready for the next edit. Where a board object that the target names leaves the board, core unmounts it and leaves the element empty. It renders nothing where on() leaves the board action out for the target, and nothing for the id of a board action that names a role that it does not play. It throws for an id that no board action or role has, for a board action without an advanced action, for what is no target or no element, and once the next board has opened. Core renders the advanced action once the work in which the plugin called mountAdvanced() is done. It unmounts the advanced action once the work is done in which the plugin called the function that mountAdvanced() returned. So a plugin may call both from a React effect. If a board object that the target names has left the board by the time core comes to render the advanced action, core renders nothing. | [srcts/types/core-api.ts:193](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L193) |
|  `scheduler` | `readonly` | [`Pick`](https://www.typescriptlang.org/docs/handbook/utility-types.html#picktype-keys)\<[`Scheduler`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#scheduler), `"demand"` \| `"evaluate"` \| `"invalidate"` \| `"status"` \| `"subscribe"`\> | The scheduler’s methods for frontends and plugins. Core alone calls the others. | [srcts/types/core-api.ts:199](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L199) |
|  `options` | `readonly` | [`Options`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-options.html#options) & `object` | The board options that packages define, by id, and the value of each, as the board holds it, which is undefined where the board holds none. A board option’s id is its package and its id within the package, as `core.id("blockr.core", "n_rows")` gives it, so that two packages may each define a board option of one id. | [srcts/types/core-api.ts:212](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L212) |
|  `plugins` | `readonly` | `object` | The app’s plugins, which run on every board that the app opens, each named by the id of its class, and the definitions of their classes (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#running-a-plugin>). Core registers the class of each of the app’s plugins itself, from the default export of the module that R names for it. | [srcts/types/core-api.ts:226](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L226) |
| `plugins.appPlugins` | `public` | () =\> `ReadonlyMap`\<[`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid), [`Plugin`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#plugin)\> | The app’s plugins, by the ids of their classes, each with its class’s name, as R’s reply to `hello` names them, in the order of the rows that [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md) takes. It returns the same map while the board is open, and an empty one while no board is open. | [srcts/types/core-api.ts:233](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L233) |
| `plugins.pluginClass` | `public` | (`plugin`) =\> [`PluginClass`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Plugins.html#pluginclass) | The definition of the class of a plugin that runs. It throws for a plugin that the app does not run. | [srcts/types/core-api.ts:238](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L238) |
| `plugins.storage` | `public` | () =\> { `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); `storage`: [`Storage`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storage); } \| `undefined` | The app’s storage plugin, whose controls a frontend draws, or undefined where the app runs none, where a frontend draws no storage control. It gives the id of the plugin’s class, which the storage’s controls() takes, beside the class’s `storage`, and the same object while the board is open. The guide Storage shows which plugin is the app’s storage plugin, and how core’s basic frontend draws its controls (<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.html>). | [srcts/types/core-api.ts:249](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L249) |
|  `lock` | `readonly` | [`Lock`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#lock) | The locks that the app sets, from R’s reply to `hello`: whether the board lock and the load lock are on. The store’s locked() says which blocks the board lock leaves open. | [srcts/types/core-api.ts:261](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L261) |
|  `outputEvents` | `readonly` | [`OutputEvents`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputevents) | What renderers report that the user did, such as a selection, for plugins to act on. | [srcts/types/core-api.ts:266](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L266) |
|  `notifications` | `readonly` | `object` | Every notification of the open board, whoever raised it, which a frontend draws as it chooses, as Notifications has it (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#notifications>): one for each condition of each block’s status, one for each condition of R’s reply to a request that fails, those that core raises where it fails at something that the user asked for or that the board needs, and those that the modules of packages raise, a plugin’s through notify() and one that core mounts through its host. Core holds them outside the board, in the order they came, so that one raised before the frontend draws still reaches it. It withdraws those that concern a block, a link or a stack as that leaves the board, and every one as the next board opens. | [srcts/types/core-api.ts:280](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L280) |
| `notifications.notify` | `public` | (`plugin`, `notification`) =\> () =\> `void` | Raises a notification of the plugin of the class `plugin`, which concerns the plugin unless it names another board object, and holds until the function that it returns runs. It throws for one whose members are of the wrong kind. One about a block, a link or a stack that the board no longer holds holds nothing, since the work that raises it can outlive what it concerns, which core logs at debug. Core logs at error one from a plugin that the app does not run or about a board object that the board has never held, since only a mistake in the plugin names one. | [srcts/types/core-api.ts:291](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L291) |
| `notifications.get` | `public` | () =\> readonly [`Notification`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Notifications.html#notification)\[\] | Those that hold, the same array until one comes or goes. | [srcts/types/core-api.ts:293](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L293) |
| `notifications.subscribe` | `public` | (`fn`) =\> () =\> `void` | Calls `fn` with those that hold whenever one comes or goes, as React’s useSyncExternalStore follows a store with get(). | [srcts/types/core-api.ts:298](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L298) |
|  `focus` | `readonly` | `object` | Which block has focus, which the frontend sets as the user moves into a block, and which a plugin such as the assistant reads to tell which block the user is looking at. Core holds it for the page, outside the board, so that nothing saves or undoes it, and no block has focus as a board opens. | [srcts/types/core-api.ts:317](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L317) |
| `focus.get` | `public` | () =\> `string` \| `null` | The block that has focus, or null for none. | [srcts/types/core-api.ts:319](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L319) |
| `focus.set` | `public` | (`block`) =\> `void` | Gives the block focus, or with null takes focus from every block. It throws for a block that the board does not hold. | [srcts/types/core-api.ts:324](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L324) |
| `focus.subscribe` | `public` | (`fn`) =\> () =\> `void` | Calls `fn` with the block that has focus whenever that changes, as where the block with focus leaves the board, which leaves no block with focus. | [srcts/types/core-api.ts:329](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L329) |
|  `selection` | `readonly` | `object` | The board objects that the user selected, which whatever selects sets, as the DAG does as the user selects nodes, links and stacks. The DAG opens the menu of a selection with what it holds (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#the-advanced-action>). Core’s basic frontend selects nothing. Core holds the selection for the page, outside the board, as it holds focus, so that nothing saves or undoes it, and nothing is selected as a board opens. | [srcts/types/core-api.ts:340](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L340) |
| `selection.get` | `public` | () =\> readonly [`BoardObject`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#boardobject)\[\] | The board objects that the user selected, the same array until they change, which is empty where nothing is selected. | [srcts/types/core-api.ts:345](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L345) |
| `selection.set` | `public` | (`objects`) =\> `void` | Selects the board objects given in place of those selected, or with an empty array selects nothing. A board object given twice is selected once, and the same board objects in another order change nothing, so that get() still gives the same array. It throws for what is no array of board objects, and for a board object that the board does not hold: a block, a link or a stack that the board lacks, a board option whose value the board lacks, or a plugin that the app does not run. The selection then stays as it was. | [srcts/types/core-api.ts:356](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L356) |
| `selection.subscribe` | `public` | (`fn`) =\> () =\> `void` | Calls `fn` with the board objects selected whenever they change, as where a selected board object leaves the board, which leaves the selection with it. | [srcts/types/core-api.ts:362](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L362) |
|  `onScreen` | `readonly` | [`OnScreen`](#onscreen) | Which blocks and plugins are on screen, which the user sees now as the frontend lays them out, and which a plugin such as the assistant reads to tell what the user sees: under the dock, the panel that each tab group of the active view shows and that of each open rail, and under core’s basic frontend, the cards and sections in the browser’s viewport (<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#what-a-frontend-offers-other-plugins>). Core holds it for the page, outside the board, as it holds focus. Core asks R for a block’s output only while it holds the block or the plugin whose UI holds the output, as [`CoreApi.mountOutput()`](#coreapimountoutput) has it. | [srcts/types/core-api.ts:375](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L375) |

### Methods

#### blockRegistry()

> **blockRegistry**():
> [`BlockRegistry`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockregistry)

Defined in:
[srcts/types/core-api.ts:204](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L204)

The block registry’s entries by registry id, for pickers, as R’s reply
to `hello` gives them for the board, in R’s order.

##### Returns

[`BlockRegistry`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Blocks.html#blockregistry)

#### log()

> **log**(`pkg`):
> [`Log`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#log)

Defined in:
[srcts/types/core-api.ts:310](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L310)

A log whose lines name the package, as
`core.log("blockr.dock").warn(...)` writes a warning of blockr.dock,
which the page’s logger writes out, to the browser’s console or to an
OpenTelemetry collector
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#logging>).
It throws for a package that is no non-empty string. The guide Logging
and tracing shows how core sets the page’s logger up from the blockr
options
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/logging-and-tracing.html>).

##### Parameters

| Parameter | Type     |
|-----------|----------|
| `pkg`     | `string` |

##### Returns

[`Log`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Log.html#log)

#### show()

> **show**(`object`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

Defined in:
[srcts/types/core-api.ts:392](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L392)

Has the frontend show a block or a plugin in its own way, as the DAG
shows a block as the user selects its node
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#showing-a-block-or-a-plugin>).
It throws for a block that the board does not hold, and for a plugin
that the app does not run or whose class has no `ui`. It gives a block
focus, and calls the show() of the frontend’s module where the module
has one, resolving once that has, and rejecting with why where that
fails. Under every frontend, showing takes no undo step, leaves the
keyboard’s focus where it is, stays within what the frontend shows now
and changes nothing that a lock fixes. Once the next board has opened,
it shows nothing. The guide Plugins and the basic frontend follows the
steps that core and the frontend take
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html>).

##### Parameters

| Parameter | Type |
|----|----|
| `object` | { `block`: `string`; } \| { `plugin`: [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid); } |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`void`\>

#### request()

> **request**\<`T`\>(`plugin`, `name`, `args?`, `opts?`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
> \| `T`\>

Defined in:
[srcts/types/core-api.ts:404](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L404)

A request of one of the app’s plugins, by the id of the plugin’s class,
which the method of R’s plugin_requests() for the class answers. Its
args go to the request’s function by name. Core has the blocks that it
reads evaluated first, and keeps none of its answers, since it may
write. Each condition of R’s reply, ok or error, raises a notification
about the plugin, unless the request’s notifier takes them. Core sends
it whether or not a board is open, so that the storage plugin’s
[`Storage.load()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Saving-and-opening.html#storageload)
can ask R as the page starts. While no board is open, it refuses a
request that reads blocks, since no board holds them.

##### Type Parameters

| Type Parameter | Default type |
|----|----|
|  `T` | [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json) |

##### Parameters

| Parameter | Type |
|----|----|
| `plugin` | [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid) |
| `name` | `string` |
| `args?` | [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`, [`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)\>\> |
| `opts?` | [`RequestOpts`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Requests.html#requestopts) |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Blob`](https://developer.mozilla.org/docs/Web/API/Blob)
\| `T`\>

#### id()

> **id**\<`P`\>(`pkg`, `id`):
> [`Id`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#id)\<`P`\>

Defined in:
[srcts/types/core-api.ts:417](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L417)

The id of what a package defines, by the package and the id within it,
as id(“blockr.dock”, “dock_plugin”). Core makes one object for each
pair, and every id that core gives for the pair is that object. So ===
compares two ids, and a Set or a Map finds an id among those that core
gives, as
[`Id`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#id)
has it. The package is null only for what an app script defines: a block
class, or a renderer whose module the script serves. It throws a
TypeError for a package or an id that is no non-empty string. A package
makes its ids here, not with a copy of core’s helpers in its own bundle.
A copy makes objects of its own, which are never === to core’s.

##### Type Parameters

| Type Parameter                    |
|-----------------------------------|
|  `P` *extends* `string` \| `null` |

##### Parameters

| Parameter | Type     |
|-----------|----------|
| `pkg`     | `P`      |
| `id`      | `string` |

##### Returns

[`Id`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#id)\<`P`\>

#### module()

> **module**\<`T`\>(`id`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`T`\>

Defined in:
[srcts/types/core-api.ts:422](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L422)

A module another package offers, by its id, as id(“blockr.core”,
“controls”) gives it.

##### Type Parameters

| Type Parameter | Default type |
|----------------|--------------|
|  `T`           | `unknown`    |

##### Parameters

| Parameter | Type |
|----|----|
| `id` | [`ModuleId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#moduleid) |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<`T`\>

#### blockrOption()

> **blockrOption**(`name`):
> [`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
> \| `undefined`\>

Defined in:
[srcts/types/core-api.ts:430](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L430)

A blockr option as R sent it, asked of R once per page, or undefined
where nothing sets it. The caller converts and checks the value, as one
that an environment variable sets arrives as a string, and takes a
fallback of its own where nothing sets it. It rejects where R cannot
give the value, as for a blockr option whose R option and environment
variable disagree.

##### Parameters

| Parameter | Type     |
|-----------|----------|
| `name`    | `string` |

##### Returns

[`Promise`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Promise)\<[`Json`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/JSON.html#json)
\| `undefined`\>

#### mintId()

> **mintId**(`taken`): `string`

Defined in:
[srcts/types/core-api.ts:439](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L439)

A new id, such as “calm_heron”, that `taken` does not hold, in the shape
that the blockr option rand_id names, as core’s commands mint ids. It
serves a caller that names an object before a batch adds it. A batch
hands no value from one command to the next, so a caller that adds a
block and links it in one batch mints the block’s id first, as the block
picker does.

##### Parameters

| Parameter | Type                 |
|-----------|----------------------|
| `taken`   | (`id`) =\> `boolean` |

##### Returns

`string`

#### mountBlock()

> **mountBlock**(`el`, `block`): () =\> `void`

Defined in:
[srcts/types/core-api.ts:447](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L447)

The UI module of the block’s class, mounted in the element until the
cleanup that the call returns runs. The guide Mounting modules follows
the steps of the mount, and says how long it lasts and what core does
where the module cannot draw
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html>).

##### Parameters

| Parameter | Type |
|----|----|
| `el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `block` | `string` |

##### Returns

() =\> `void`

#### mountOutput()

> **mountOutput**(`el`, `block`): () =\> `void`

Defined in:
[srcts/types/core-api.ts:480](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L480)

The block’s output, drawn by the renderer that R picked for it, mounted
in the element until the cleanup that the call returns runs. Core asks R
for the output only while the block reads ready and the output is on
screen, as far as core can tell. It mounts the renderer that draws the
output only while the output is on screen, whatever the block’s status.
The output is on screen while both of these hold: 1. The element
measures more than 0 by 0. So an output whose element a frontend or a
plugin takes out of the layout waits, as one in a closed section of a
card does. 2. CoreApi’s onScreen holds what the element sits in, or is
null, as where the frontend has said nothing. Core tells what the
element sits in from the elements in which it mounted the UIs of
plugins: - An element inside a plugin’s UI sits in that plugin. - An
element on the page that the frontend draws, outside the UI of every
other plugin, sits on its block’s card or panel, so onScreen has to hold
the block. - Core cannot tell where an element outside the page shows,
as one in a popover at the end of the page’s body. So this check holds
for it. An output that core has drawn stays drawn when one of these
stops holding. Core asks for a newer one once both hold again. Core also
asks while a request of the output waits for the output of the block’s
revision, wherever the element measures more than 0 by 0, whatever
onScreen holds, as a request that reads blocks has them evaluated even
off screen. The guide Evaluating a block follows a block from a
frontend’s demand until core mounts its output
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html>).
The guide Mounting modules follows the steps of the mount, and says when
core asks R for the output and how long the mount lasts
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html>).

##### Parameters

| Parameter | Type |
|----|----|
| `el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `block` | `string` |

##### Returns

() =\> `void`

#### mountOption()

> **mountOption**(`el`, `option`): () =\> `void`

Defined in:
[srcts/types/core-api.ts:488](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L488)

The board option’s UI, the `ui` of its definition, mounted in the
element until the cleanup that the call returns runs. The guide Mounting
modules follows the steps of the mount, and says how long it lasts
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html>).

##### Parameters

| Parameter | Type |
|----|----|
| `el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `option` | [`OptionId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#optionid) |

##### Returns

() =\> `void`

#### mountPlugin()

> **mountPlugin**(`el`, `plugin`): () =\> `void`

Defined in:
[srcts/types/core-api.ts:498](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L498)

The `ui` module of the class of a plugin that runs, by the id of the
class, mounted in the element that a frontend places the plugin in,
until the cleanup that the call returns runs. It throws for a plugin
that the app does not run, or whose class has no `ui`. The guide
Mounting modules follows the steps of the mount, and says how long it
lasts
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html>).

##### Parameters

| Parameter | Type |
|----|----|
| `el` | [`HTMLElement`](https://developer.mozilla.org/docs/Web/API/HTMLElement) |
| `plugin` | [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid) |

##### Returns

() =\> `void`

------------------------------------------------------------------------

## OnScreen

Defined in:
[srcts/types/core-api.ts:876](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L876)

Which blocks and plugins are on screen, which the frontend sets as what
it shows changes. It is null until the frontend sets it, so that a
plugin tells a frontend that says nothing from one that shows nothing,
and it goes back to null as the next board opens.

### Methods

#### get()

> **get**(): { `blocks`: readonly `string`\[\]; `plugins`: readonly
> [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid)\[\];
> } \| `null`

Defined in:
[srcts/types/core-api.ts:881](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L881)

The blocks and plugins that the user sees, the same object until they
change, or null where the frontend has said nothing.

##### Returns

###### Type Literal

{ `blocks`: readonly `string`\[\]; `plugins`: readonly
[`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid)\[\];
}

| Name | Type | Description | Defined in |
|----|----|----|----|
| `blocks` | readonly `string`\[\] | The blocks on screen, by their ids. | [srcts/types/core-api.ts:883](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L883) |
| `plugins` | readonly [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid)\[\] | The plugins on screen, by the ids of their classes. | [srcts/types/core-api.ts:885](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L885) |

------------------------------------------------------------------------

`null`

#### set()

> **set**(`shown`): `void`

Defined in:
[srcts/types/core-api.ts:893](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L893)

The frontend’s: the blocks and plugins that it now has on screen, by
their ids and the ids of the plugins’ classes, which it sets again as
what it shows changes, as when a block leaves the board. It throws for
what is no such pair of arrays of ids.

##### Parameters

| Parameter | Type |
|----|----|
| `shown` | { `blocks`: readonly `string`\[\]; `plugins`: readonly [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid)\[\]; } |
| `shown.blocks` | readonly `string`\[\] |
| `shown.plugins` | readonly [`PluginClassId`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board.html#pluginclassid)\[\] |

##### Returns

`void`

#### subscribe()

> **subscribe**(`fn`): () =\> `void`

Defined in:
[srcts/types/core-api.ts:895](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/types/core-api.ts#L895)

Calls `fn` with them whenever they change.

##### Parameters

| Parameter | Type                 |
|-----------|----------------------|
| `fn`      | (`shown`) =\> `void` |

##### Returns

() =\> `void`

------------------------------------------------------------------------

## ModuleError

Defined in:
[srcts/mount/load.ts:57](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/mount/load.ts#L57)

Why a module could not be used: it failed to load, declares another
major of core’s JS API, or failed as core called it. It names the
module, by its URL without the query that R adds, and its package.

### Extends

- [`Error`](https://developer.mozilla.org/docs/Web/JavaScript/Reference/Global_Objects/Error)

### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `module` | `readonly` | `string` | The module’s URL, without the query that R adds. | [srcts/mount/load.ts:59](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/mount/load.ts#L59) |
|  `package` | `readonly` | `string` \| `null` | The module’s package, or null for a module that an app script serves. | [srcts/mount/load.ts:61](https://github.com/BristolMyersSquibb/blockr.core/blob/0158536834bdc214cc6bf24391f86d88f9168dc4/srcts/mount/load.ts#L61) |
