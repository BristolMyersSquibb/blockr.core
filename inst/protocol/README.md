# The wire protocol between the client and R

Protocol version: `1.0`

This document is the contract between blockr.core's client, which holds the board in the browser, and R, which evaluates what the client sends: every message the two exchange, its properties, and what R does with it. Both sides are built and tested against it. The client's TypeScript types of the messages are in [`srcts/protocol/messages.ts`](../../srcts/protocol/messages.ts), with those of what they carry in [`srcts/types/`](../../srcts/types/), and the files in [`fixtures/`](fixtures/) give each message as JSON, which the R and the JS test suites both check (see [Fixtures](#fixtures)). Each decision is argued on the design page [Wire protocol between the client and R](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.9), and the decoding on [Serialization](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.4#state-values-between-the-client-and-r). Where this document says more than the pages, it is what both sides implement.

## Versions

The protocol has a version of its own, `MAJOR.MINOR`, apart from the JS API major that modules declare, the format and package versions that a JSON board records, and a block's revision, which names its result.
R gives it as `protocol_version()` and the client as `PROTOCOL_VERSION`, and both suites check them against the fixtures of the handshake. The major changes only for what an existing peer would misread, such as a property renamed, restructured or given another type, or a message removed. An addition that a peer can do without changes no major: an optional property, or a capability, under which a peer uses a new kind of request or behavior only where both sides named it. Both sides ignore a property and a capability they do not know, as [shinyreact's protocol](https://github.com/posit-dev/shinyreact/blob/e8812353d5f076f6e98a27a7e210d0a3e177ea1d/protocol/README.md) does, so nothing reads the minor, which may move with a notable addition.

## Messages

A message is a JSON array, of requests from the client or of replies and progress notes from R, so that several travel together. Every request names its `kind`, and every request but a `cancel` or a `forget`, which get no reply of their own, has an `id`, a string that the client chooses and that no other request it is waiting on has. R's reply echoes the id, so that replies may come in any order and in any message. R replies `error` to a request it cannot read, such as one that lacks a property its kind requires, where the request has an id, and ignores it where it has none.

| Kind | Asks R to | R replies |
|---|---|---|
| `hello` | start the session ([The handshake](#the-handshake)) | with everything the client needs before it draws a board, the opening board included |
| `blockr_options` | read blockr options ([Blockr options](#blockr-options)) | with the value of each it has one for |
| `evaluate` | evaluate a block from its recipe ([Evaluating a block](#evaluating-a-block)) | with the block's status, summary and conditions |
| `request` | run the function that answers a request of its type ([Requests](#requests)) | with its answer |
| `output` | make a block's output ([Outputs](#outputs)) | with the output |
| `cancel` | drop a request ([Cancelling](#cancelling)) | `cancelled` to that request |
| `forget` | drop the results of blocks ([Forgetting blocks](#forgetting-blocks)) | `cancelled` to each request it drops |

The client sends nothing but its `hello` until R has answered it, as an MCP client sends no request but pings before the server has answered its `initialize` ([MCP lifecycle](https://modelcontextprotocol.io/specification/2025-06-18/basic/lifecycle)). R ignores every message that comes before a session's `hello`, and takes a later `hello` as a fresh start of the session, which forgets every block. The client ignores a reply to a request it is not waiting on, such as one to a `hello` that Shiny replays after a reconnect.

A reply's `status` belongs to its request alone, so that a request or an output that fails never marks its block `failed`, which only an evaluation's reply does:

| Status | Means | Properties beside `id` and `status` |
|---|---|---|
| `ok` | the request succeeded | those of the request's kind |
| `error` | R raised an error, or refused the request, as it refuses an evaluation that breaks a lock | `conditions` ([Conditions](#conditions)), and an evaluation's properties in the reply to an `evaluate` |
| `invalid` | only to an `evaluate`: the block's state cannot run | an evaluation's properties |
| `waiting` | only to an `evaluate`: the block's state can run, but the block runs only once something else happens, such as a click on its save button | an evaluation's properties |
| `cancelled` | R dropped or stopped the request, after a `cancel` or a `forget` | none |
| `missing` | the request names a result that R does not hold ([Missing results](#missing-results)) | `missing` |

While the client records spans, an `evaluate`, a `request` and an `output` carry the context of the client's span of the request in `traceparent`, as W3C's [Trace Context](https://www.w3.org/TR/trace-context/) writes it in its header of that name, such as `"00-0af7651916cd43dd8448eb211c80319c-b7ad6b7169203331-01"` ([`evaluate-traced`](fixtures/evaluate-traced.json)).
So R's span of the request is a child of the client's, and one trace runs from the client through R.
The client sends `traceparent` on no other kind, since R records spans of these three alone.
R ignores it while R records no spans, and ignores one that the Trace Context does not write, which leaves R's span without a parent.
No reply carries it.

## The handshake

A connection starts with a `hello`, after MCP's `initialize`: the client names the protocol version and the capabilities it speaks, and R answers with its own and with everything the client needs before it draws a board.

| Property | Holds |
|---|---|
| `protocol` | the version the client speaks, as `"1.0"` |
| `capabilities` | the capabilities it speaks, as `["cancel", "interrupt", "progress"]` |

R replies `ok` with:

| Property | Holds |
|---|---|
| `protocol` | the version R speaks |
| `capabilities` | the capabilities R speaks |
| `packages` | the version of every package that the reply's block classes, the renderers of their outputs, modules, plugin classes and board options come from, by package |
| `block_registry` | the entries of the app's block registry, as an array in R's order, each as `RegistryEntry` in [`srcts/types/registry.ts`](../../srcts/types/registry.ts) gives it ([Registration](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.5#registration)), with the package of its class in `package`, `null` for a class that an app script defines, and the class's id within that package in `id`, which together are the class's registry id, with the board options that the class's UI module reads itself in `options`, each by its package and its id, as `{ "package": "blockr.core", "id": "n_rows" }`, which the client puts on the board with those that the class's requests read before the module draws, the board options that the class's outputs read in `output_options`, the fields of the output's info that they read in `output_info` and the renderers that draw them in `renderers` ([Outputs](#outputs)): the block classes that the app offers: those of `serve()`'s `blocks`, which R registers as `serve()` builds the registry, those that the app script registered, and the class of each block of the board, which R registers from its registration, a package's listing or the block registry of the process; or for a block that `serve()` serves alone, the block's class alone |
| `modules` | where each module that the available packages offer each other's UIs, as R read them as `serve()` built the app, is served, by the package that offers it and then by the module's name, its id within that package, as `{ "blockr.core": { "controls": { "module": "...", "css": "..." } } }`, which a module loads through `host.module()` by its package and its id ([What a package declares in R](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#what-a-package-declares-in-r)) |
| `plugins` | the app's plugins, which run on every board that the client opens, as an array in the order of the rows that `serve()` takes, each with the package of its class in `package` and the class's id in `id`, the class's name, which titles its panel, the version of the class's state, which the class's method of `plugin_version()` gives, 1 for a class without one, the board options that its plugin reads, each by its package and its id, which the class's method of `plugin_options()` names and the client puts on the board before it starts the plugin, `frontend` and `storage`, each `true` where R runs the plugin as the app's frontend or as its storage plugin and left out otherwise, which R tells by whether the plugin's class extends `frontend_plugin` or `storage_plugin` in R, and where R serves the module of the class, whose default export is the class's `PluginClass` without its package and id, as `[{ "package": "blockr.core", "id": "basic_frontend_plugin", "name": "Basic frontend", "version": 1, "options": [{ "package": "blockr.core", "id": "dark_mode" }], "frontend": true, "module": "...", "css": "..." }]`, and none for a block that `serve()` serves alone ([Which plugins a board has](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#which-plugins-a-board-has)) |
| `frontend` | what the app's frontend reads of the arguments that `serve()` hands it, as the method of `frontend_args()` for the frontend's class returns it, by name, as `{ "title": "Trials" }`, which the client passes to the `render()` of the frontend's module in `args`, with `{}` for core's basic frontend, which takes none, and for a block that `serve()` serves alone ([The frontend](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#the-frontend)) |
| `options` | the board options that the available packages list in their `._BLOCKR_MODULES_`, as R read them as `serve()` built the app, core's among them, by the package that lists each and then by the board option's id within it, each with where R serves its module, whose default export is the board option's `Option` without its id, and the version of the shape of its value, which the board option's entry in its package's listing gives, 1 for one without, as `{ "blockr.dag": { "grid_gap": { "module": "...", "version": 2 } } }` ([Migrations](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.4#migrations)) |
| `lock` | the locks that the app sets, as `{ "board": true, "load": true }`, with `false` for a lock that the app does not set ([Locked boards](#locked-boards)) |
| `board` | the opening board, as a JSON board, `JsonBoard` in [`srcts/types/board.ts`](../../srcts/types/board.ts) ([Files](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.4#files)): the board that the app script built, which R writes with `blockr_ser()`, or the JSON board that `serve()` was given, which R passes on as it is (below) |
| `bound` | only for a block that `serve()` serves alone, the inputs that R binds itself to the data it was given, as `["data"]`, which the client counts as linked and names in a recipe by the input alone ([Data passed to `serve()`](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.3#data-passed-to-serve)) |

A module's URL, like its stylesheet's in `css`, which a module without one leaves out, is R's to choose, and holds a hash of the file's content, so that a changed file is never read from a browser's cache.
R serves the other files in the directory of a package's module as well, each at its path, so that a module or its stylesheet can import a file beside it by a relative URL.
Such a file has no hash in its URL, so a package names it with a hash of its content.
The client imports each URL once, and loads the stylesheet with its module.
Where R finds no file for a module, it sends a URL at which nothing is served, so that the client reports the module as failing to load where it would mount it.

Both sides use only the capabilities that both named, so that a capability can arrive without a major version:

| Capability | R names it where | It lets |
|---|---|---|
| `cancel` | it can drop a request it has not started | the client cancel such a request ([Cancelling](#cancelling)) |
| `interrupt` | a worker runs its requests that can stop a running one, as mirai's `stop_mirai()` interrupts a running task, which the session's process cannot | the client cancel a request that R has started |
| `progress` | it reports progress | R send progress notes ([Progress](#progress)) |

R replies with the version it speaks whatever the client named.
On a major other than its own, in the first session or a later one, the client stops and says what to do, such as reload the page.
It then sends R nothing more: neither what it held for the session nor the `hello` of a later session.

R draws each id that an app script leaves out with `rand_names()`, in the shape in which the client mints one, as `new_board()` and the constructors of blocks, links and stacks call it, and names a board without a name after its id ([Ids](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.1#ids)).
So the board that an app script built reaches the client as a JSON board that holds every id, with its collections keyed by id, as a JSON board that the client saves does.
R passes the JSON board that `serve()` was given on as it is, having read nothing of it but its format, unless the load lock and the board lock are both on, where it reads its blocks and links too ([Locked boards](#locked-boards)).
The client opens either as it opens any JSON board ([Opening a board](#opening-a-board)).

A client that holds a board already, as when the server ended its session while the page lived on, keeps it and its undo history.
R sends the opening board all the same, which that client does not open.
A package that R has loaded at another version than the page loaded makes the client ask for the page to be reloaded, rather than load a second copy of the package.
Until the page is reloaded, the client keeps using the reply to `hello` that it used before.
It loads no module of that package that it has not loaded already, since R now serves the files of the new version.

A new session holds no results. So after its `hello`, the client gives every block a new revision, and every block reads `stale` until the new session has evaluated it again ([Scheduling](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10#scheduling)). The new session answers none of the requests that the session before it held either. The client sends again every output and every request of a block class or an output class that still waits for its reply. Where such a request names a block's old revision, R replies `missing`, and the request goes back to the code that sent it. That code asks again once the blocks are evaluated at their new revisions. The client rejects an evaluation with parameters, an action, and a board option's request or a plugin's that still waits, since they may have run and may write.

## Opening a board

The client opens every board itself, as a JSON board: one that the user opens or that the app's storage plugin names as the page starts, which the store's `open()` opens from its text, and the opening board that R sends ([Board updates](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.2#opening-a-board)).
R holds no board, and loads no package for one, since installing the packages whose block classes an app offers is the deployment's job, and R loads the packages of the block classes that the app offers in `serve()`'s `blocks` and builds the app's own block registry from them as the app starts.
So no message opens a board: the client opens a JSON board with what R's reply to `hello` holds, its block registry and the versions of the packages R loaded.
A board that the client opens in place of another starts core again, with a `hello` that starts the session afresh, so that R drops every result and queued request of the board before ([Forgetting blocks](#forgetting-blocks), [Opening a board](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#opening-a-board)).
The client opens that board with R's reply to that `hello`.
Where that reply names a package at another version than the page loaded, the client opens the board with the reply that it used before ([The handshake](#the-handshake)).

The client has registered the class of each of the app's plugins and each board option that the reply names, from the module that R serves for it, before it opens the opening board ([Plugins](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.2#plugins)).
It opens no board where the class of one of the app's plugins has `frontend` or `storage` and the plugin's entry in `plugins` does not say it, or where the entry says it and the class lacks the member.
The app's plugins in the reply to `hello` run on every board that the client opens, the opening board among them, whatever plugins' state a board holds ([Which plugins a board has](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#which-plugins-a-board-has)).
A JSON board holds the state of each plugin under the package of the plugin's class and then under the class's id, as `{ "blockr.dag": { "dag_plugin": { "state": ..., "version": 1 } } }`.
So the client keeps the state that the JSON board holds under the package and the id of the class of each of the app's plugins, where the client registered the class and the class has a state.
It drops every other state, and names each plugin whose state it drops by the package and the id of its class, but for a plugin that the app runs whose class keeps no state, which it drops unnamed.
It migrates what the JSON board holds in an older shape, by the versions of the shapes that it records: the state of each plugin that it keeps whose `version` is below the one that the app's plugin of the class carries in `plugins`, the state of each block whose `version` is below the one that its class's entry in the block registry gives, and the value of each board option whose `version` is below the one that R gives in `options`, with the `migrate` of the plugin's class, the `migrate` that the UI module of the block's class exports, which the client imports before it opens the board, and the `migrate` of the board option.
It names each package that the JSON board lists and R did not load, with the version that the JSON board records.
Each block names its class by its registry id, the class's package and its id, as `{ "package": "blockr.core", "id": "head_block" }`, with a package of `null` for a class that an app script defines.
It drops each block whose class the block registry lacks, with its links, its places in stacks and what the app's plugins keep about it, naming the package to install, which its registry id holds.
It drops each board option value that no package registered, naming the board option by its id, its package and its id within the package.
It then gives its class's default state to each other plugin of the app whose class the client registered and has a state.
So a board that the storage plugin names, or that the user opens, runs the app's plugins, each with the state that the board gives it where it gives one, and the client replaces its board.
The client refuses a board that holds a value that its schema refuses once migrated, and names every such value.
The schema of a block's state is the one in its class's entry of the block registry, the schema of a plugin's state is its class's, and the schema of a board option's value is its definition's.
A file of today's stack is converted to a JSON board before it is opened, outside core.

Under the load lock, the client opens no board but the opening board ([Locked boards](#locked-boards)).

## Blockr options

The client reads a blockr option by asking R for it, since it can read neither an R option nor an environment variable of the server ([Blockr options](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.3#blockr-options)). A `blockr_options` request names them:

| Property | Holds |
|---|---|
| `names` | the blockr options to read, as `["evaluation_queue", "gate_visibility"]` |

R replies `ok` with the value of each that it has one for, as `blockr_option()` reads it, in `values`, by name, and sends no value for the others, which nothing sets.
R sends a value as it is set, so that one set through an environment variable arrives as a string, and writes `Inf`, `NA` and `NaN` as `null` ([Encoding](#encoding)).
R answers for any blockr option, since a client can read whatever the R process can ([State in JS](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1#proposal)).

R replies `error` to the request where it cannot give one of the values.
It cannot give a value where `blockr_option()` refuses the blockr option, as where its R option and its environment variable disagree, nor where yyjsonr cannot write the value, as for a function, and the error then names the blockr option.
R checks nothing else: it writes every other value as yyjsonr writes it, so that a date arrives as a string.
The client then fails every read in the request, with R's message.

The client gives each value to the code that reads the blockr option as R sent it, and that code converts and checks it.
It reads a string, as an environment variable gives, as the number or the logical that it holds, and a value that it then does not take fails, such as `"a"` or `null` for `evaluation_queue`.
Since JSON holds no infinite number, -1 stands for no limit where a blockr option of core has one, as `evaluation_queue` and `background_evaluation_delay` do.
So the code takes a fallback of its own only where nothing sets the blockr option, and never in place of a value that was set ([Blockr options](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.13#blockr-options)).

The client asks for a blockr option once per page, the first time its code reads it through `CoreApi.blockrOption()`, and keeps the value, since a blockr option is fixed for the app.
Core asks for those its scheduler reads, `evaluation_queue`, `background_evaluation_delay` and `gate_visibility`, as soon as R has answered its `hello`, so that they are there before the scheduler starts ([Scheduling](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10#scheduling)).
It asks for `rand_id`, the shape of the ids that core's commands mint, in the same request ([Ids](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.1#ids)).
It asks for `board_action_menu` in that request too, which names the module that draws the menus of board actions by its package and its id, among those in the reply's `modules`, and which is core's own menu, `{ "package": "blockr.core", "id": "board_action_menu" }`, unless the app names another ([What a frontend gives](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#what-a-frontend-gives)).
An R option gives it as a list of the two, `list(package = "mykit", id = "menu")`, which arrives as that object, and an environment variable as its JSON, `{"package": "mykit", "id": "menu"}`, which arrives as the string that the variable holds.
Where the module cannot draw the menus, as where no package offers it, the client opens no board and says why in its place.

## Evaluating a block

An `evaluate` names the block and its revision and carries the recipe:

| Property | Holds |
|---|---|
| `block` | the block's id |
| `revision` | its revision ([Revisions](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10#revisions)) |
| `locked` | the block's lock, `true`, `false` or `null`, which R reads only under the board lock, and which travels outside the recipe, so that a change of it bumps no revision ([Locked boards](#locked-boards)) |
| `recipe` | the block's `registry_id`, the package and the id of its class, as `{ "package": "blockr.core", "id": "merge_block" }`, with a package of `null` for a class that an app script defines, its `state`, and its `inputs` (below) |
| `params` | optional, the parameters of a one-time evaluation, such as the write block's `{ "save": true }`, which R passes to `block_eval()` |

The recipe's `inputs` name the upstream results that the block's data inputs bind, each by the input it feeds, as `{ "input": "x", "block": "a", "revision": 2 }`, in the order of the class's inputs, and a variadic block's in link order, where a positional link's input is empty ([Links](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.1#links)). An input that R binds itself, for a block that `serve()` serves alone, is named by the input alone, as `{ "input": "data" }`.

R looks the class up by its registry id, runs the checks of a function the class gives as `inputs` with the linked results, calls its `expr` with the state, interpolates what it returns into the block expression, with the upstream ids in it, and evaluates that with `block_eval()`, with each upstream result bound to its id ([Evaluation](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.5#evaluation)). It keeps the result under the block's id, with its revision, its block expression and the block's registry id, which an output, an output class's request and a plugin's request that reads the block need, and keeps the block's previous result while the next computes. It replies with what the client shows about the block, which holds no code, since exporting a block's code is blockr.code's, through a request of its own ([Requests](#requests)):

| Property | Holds |
|---|---|
| `block`, `revision` | as the request named them |
| `summary` | the result's summary from `result_summary()`, such as `"<data.frame> [150 × 5]"`, or `null` where there is no result or its summary failed |
| `reason` | why the block is `invalid` or `waiting`, as `"Upload a file."`, and `null` in a reply of any other status (below) |
| `conditions` | every condition raised ([Conditions](#conditions)) |
| `stdout`, `stderr` | the standard output and error |

The status is `invalid` where the class's `expr` or its `block_eval()` method signals `blockr_invalid()`, or `expr` uses an arg that the state leaves unset, all before the block expression runs, so that R runs nothing.
It is `waiting` where either signals `blockr_waiting()`, for a state that can run once something else happens, such as a write block in manual mode, which writes only once its save button asks.
It is `error` where an error is raised before a result exists, as when the checks of the inputs fail or the block expression does, and `ok` otherwise, also where `result_summary()` fails, which leaves `summary` null and reports its error.
The error that makes a block `invalid` or `waiting` is no condition of the reply, since it is part of the block's status, as a ready block's summary is.
R sends its message as the reply's `reason` instead.
The reply's `conditions` hold only what R raised, each with the severity of its class.

### Conditions

| Property | Holds |
|---|---|
| `severity` | `"error"`, `"warning"` or `"message"` |
| `class` | the condition's class vector in R, as `["simpleWarning", "warning", "condition"]` |
| `phase` | what raised it (below), or nothing where R raised it itself, as for an evaluation that a lock refuses |
| `message` | its message |

| Phase | Names |
|---|---|
| `inputs` | the body of the function that the class gives as `inputs`, which checks the data |
| `expr` | the class's `expr`, which builds the block expression, and interpolation |
| `block_eval` | `block_eval()`, which runs the block expression |
| `result_summary` | `result_summary()`, which describes the result |
| `output` | the output family that makes an output, in the reply to an `output` |
| `request` | the request's function, in the reply to a `request` |

A reply carries every condition raised, and no tracebacks, which R writes to its log only with debug logging on. The conditions of an evaluation's reply replace those of the block's earlier reply, as the Language Server Protocol replaces diagnostics ([LSP](https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#textDocument_publishDiagnostics)).

### Missing results

R replies `missing` to any request that names a block's revision it does not hold, such as a result it has forgotten or replaced. It names what it lacks in `missing`, as `[{ "block": "b", "revision": 4 }]`. The client's scheduler hands the reply back to the code that sent the request. That code asks again once the blocks are evaluated at their current revisions. Only a fault in R makes R lack a result that reads `ready` at the block's current revision. The scheduler then invalidates that block first, so that it is evaluated again. The client never sends a request that reads a `failed`, `invalid` or `waiting` block ([Demand](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10#demand)).

## Requests

A `request` asks R for an answer that its caller needs, rather than for a block's result ([Requests](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.9#requests)).
Every request names its type in `type`, one of core's five.
No package adds a type of its own, and R replies `error` to a request of any other type.
R reads the request into an object of class `{type}_request`, which holds the request's properties.
It answers the request through the generic `request_call()`, whose method for that class finds the function that answers the request and binds the function's arguments.
Core keeps the generic to itself.
Each of core's types names the request in `name`, such as `"n_max"`:

| Type | A request of | How R finds the function | Properties beside `name`, `args` and `body` |
|---|---|---|---|
| `block_class` | a block class | among the requests of the class that `registry_id` names by its package and its id, with `block` naming the block that asks | `registry_id`, `block`, `reads` and `options` |
| `output_class` | an output class | among those that the method of `output_requests()` gave for the latest output that R made from the result that `output` names, as `{ "block": "c", "revision": 7 }`, a subclass's before its class's | `output`, `options` and `params` |
| `renderer` | a renderer of an output class | among the requests of the renderer that draws that output, which has to be the one that `renderer` names by the package of its module and its name, as `{ "package": "mypkg", "id": "labelled_table" }` for the renderer `labelled_table` of a package mypkg, never among those of the output class | `renderer`, `output`, `options` and `params` |
| `option` | a board option | among the requests of the board option that `option` names by its package and its id, as `{ "package": "blockr.io", "id": "data_dir" }`, which R read as `serve()` built the app from the board option's entry in the listing of that package | `option` |
| `plugin` | a plugin class | among the requests of the app's plugin whose class `plugin` names by its package and its id, as `{ "package": "blockr.md", "id": "md_plugin" }`, which R got as `serve()` built the app from the method of `plugin_requests()` for the class, which the package of the class has, called on the plugin that the class's constructor makes | `plugin` and `reads` |

A plugin's request belongs to one of the app's plugins.
The code that sends it names the plugin by the package and the id of its class, through `CoreApi.request()`, and the request names it so in `plugin`, by which R finds the request, since R holds no board ([A plugin's requests](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#a-plugins-requests)).
R refuses a request of a plugin class that the app does not run.

The properties of core's types:

| Property | Holds |
|---|---|
| `args` | what the request's function takes by name: for a block class's request, the state args its function names, which the host fills in from the block's state where the module passes none, and the parameters the UI gives it |
| `reads` | the results that the request reads: for a block class's request by the input each feeds, as a recipe's inputs are, and for a plugin's request each by block and revision |
| `options` | the values of the board options it reads, by the package of each and then by its id, as `{ "blockr.core": { "n_rows": 50 } }`, since R holds none: for a block class's request where it reads any, and for an output class's or a renderer's request those its output was asked with |
| `params` | the parameters that the output of an output class's or a renderer's request was asked with |
| `body` | optional, a binary body that the request carries ([Binary bodies](#binary-bodies)), such as the file an upload action receives |

R calls a block class's request with each of its inputs bound to the result the request reads there, a variadic block's `...` in link order, its state args and parameters from `args` and its board options from `options`.
It calls a board option's request with its args by name, and an output class's request with its args, the result its output was made from, and the board option values and parameters that output was asked with ([What a package declares in R](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#what-a-package-declares-in-r)).
It calls a plugin's request with its args by name, and with the results that the request reads in the argument `reads`, where its function takes one.
That argument holds each result by block id, as a list of the block's `result` and the block expression `expr` that R built for it.
R runs every request later, from its event loop, where Shiny sets no session.
A plugin's request runs inside the Shiny session that it comes from all the same, so that its function finds the session through `shiny::getDefaultReactiveDomain()`.
There the function reads what the server attached to the session, such as the headers of the HTTP request that opened it.
R calls a renderer's request as it calls an output class's, and the client keeps its answer as it keeps an output class's.
A renderer brings requests of its own for what its output does not hold, such as the labels of a table's columns ([Renderers](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#renderers)).
R checks the results that a request of any type reads, and replies `missing` where it lacks one, so that a request's function gets only results that R holds.
R resolves the request of an output class, or of a renderer, against what it kept of the latest output that it made from that result: the requests that the method of `output_requests()` gave for that output as R made it, or the renderer that drew the output.
It replies `error` where it has made none.
R passes the body that a request carries to a block class's request in the argument that its `new_block_request()` names for a file, and to the request of an output class, a renderer, a board option or a plugin in the argument `file`, where its function takes one.
That argument is a list of the path of the file that R wrote the bytes to, in `datapath`, and the file's `name`, `type` and `size`.
R replies `error` to a block class's request that carries a body but names no argument for a file, and the client sends no such request.

R replies `ok` with the answer in `value`, which no schema describes, so that R writes it with every vector as an array, a length-one vector included, as `[150]`, and a module reads a single value as `answer[0]`. An answer that is a file, as a download is, comes as the reply's binary body, with no `value`.
The reply also carries `conditions`: every message and warning that the request's function raised, with the phase `request` ([Conditions](#conditions)).

What R runs for the client comes in these flavors, which differ in who defines and calls them, whether the client keeps what they answer, and whether they may write:

| Flavor | Defined by | Called by | Kept by the client | May write |
|---|---|---|---|---|
| Evaluation | The block's class, through its `expr` and `block_eval()` | The scheduler, for demand and one-time evaluations | Its reply sets the block's status, and R keeps the result | No |
| Evaluation with parameters | A `block_eval()` method of the block's class, such as the write block's | A one-time evaluation with parameters, such as a save button's | No, it runs once per call | Yes |
| Output | The output family that the block's class names | Core, for whatever draws the output | The last output, by revision, board options, `info` and parameters | No |
| Output class's request | The output class, through the method of `output_requests()` that the package that defines it gives | A renderer of the class, through its output host | Its answer, by block, revision, name, args, board options and parameters | No |
| Renderer's request | A renderer of the output class, as the package that offers it makes it | That renderer, through its output host | Its answer, by renderer, block, revision, name, args, board options and parameters | No |
| Block class's request | The class's `requests` | The block's UI, through its host | Its answer, by registry id, name, args, board options and the revisions read | No |
| Volatile request | A request that the class makes with `new_block_request(volatile = TRUE)` | The block's UI, through its host | No | No |
| Action | A request that the class makes with `new_block_request(action = TRUE)`, such as an upload | The block's UI, through its host | No, it runs once per call | Yes |
| Board option's request | The package that ships the board option, in the board option's entry of its listing | The board option's UI, through its `OptionHost` | No | Yes |
| Plugin's request | The plugin's package, through its method of `plugin_requests()` | The plugin, through `CoreApi` | No | Yes |

The block registry marks a block class's requests that are volatile or actions, with `volatile` or `action`, and those that take a file, with `file`.
Under the board lock, R holds an evaluation, with parameters or without, to the block's data inputs and a locked block to its state, and draws every output and runs every request as on any board, with the board option values that the request carries ([Locked boards](#locked-boards)).
A request that reads blocks, a block class's or a plugin's, has the client evaluate them first, even off screen, and goes to R at the revisions they then have, only where each reads `ready`, so that R never runs a request on a result it does not hold ([Demand](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10#demand)).
No request times out, since no reply is lost on a live connection and giving up on a request frees nothing in R, which runs it when its turn comes, while any request may send progress, which shows that a long one is still running.

## Outputs

An `output` asks for the output that the output family its block's class names in `output` makes from the block's result at a revision, which R knows by the registry id it keeps with the result ([Outputs](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.5#outputs)):

| Property | Holds |
|---|---|
| `block`, `revision` | the result the output is made from |
| `options` | the values of the board options, by the package of each and then by its id, since R holds none: those that the entry of the block's class names in `output_options` |
| `info` | what the client measured for the output's element: of `width` and `height` in CSS pixels, `pixel_ratio`, the colours `bg`, `fg` and `accent`, and `font`, those that the entry of the block's class names in `output_info` |
| `params` | the output's parameters, which its renderer keeps, such as a table's `{ "page": 2, "sort": { "column": "x" } }`, in the shape that the output class's contract gives |

R replies `ok` with the output in `output`, a description in JSON whose `renderer` is the renderer that draws it, that of the family whose class the output has, among the block class's output family and the families that it hands its results to, with the package of its module, its name as its id and where R serves its module, `{ "package": "blockr.core", "id": "table_output", "module": "blockr.core/js/basic-table.js?v=b7e2a915" }`, which the client mounts to draw it ([Renderers](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#renderers)), and whose other properties its output class's contract gives, with at most one binary body, such as a plot's PNG beside its output. An output family that fails, or that makes an output of a class that none of those families draws, makes R reply `error`, with the phase `output`, which leaves the block's status as it was.
R replies the same where the method of `output_requests()` for the output returns no named list of functions.
An `ok` reply carries `conditions` as well: every message and warning that the output family raised, with the phase `output`.

A block class's entry in the block registry names, in `output_options`, the board options of the outputs of the output family that the class names, each by its package and its id, with those of each family that it hands its results to, as the families hold their constructors.
They are the board options that the families read and those that the renderers of their outputs read, since no renderer names any of its own, and the renderer of an output reads their values through its host.
The client puts them on the board before it asks for a block's first output, and every output request carries their values, so that the family gets the board options it reads, such as the `n_rows` by which a table output pages, on a fresh board too.
The entry names, in `output_info`, the fields of `info` that those families read, as `plot_output` names all of them, since it draws its PNG at the element's size and in its colours and font.
An output request carries only those fields, and the client asks for an output again only when one of them changes, so a table output, which reads none, is not made again as its element changes size.
The entry names, in `renderers`, the renderer of each of those families that makes outputs of its own class: the one that the deployment names for the family in the blockr option `renderers`, or else the family's own.
A block class whose results can be anything, as a code block's can, names an open family.
An open family hands its results to every family that the available packages list, so the entry of such a class names the board options and the renderers of all of them.
The client loads them all before it asks for a block's first output, and the page loads those of the opening board's blocks as it starts.
Each output names the one that draws it, and where it names another, as an older R may, the client loads that one too.

The contracts of core's output classes, for tables, text and plots, are their TypeScript types in [`srcts/types/outputs.ts`](../../srcts/types/outputs.ts). The build generates the JSON Schema of each class's outputs from its type, into [`inst/outputs`](../outputs/), and R writes the outputs by it. Sample outputs of each class, which every renderer of the class is tested on, are in [`inst/outputs/fixtures`](../outputs/fixtures/).

## Binary bodies

Any reply may come with one binary body, such as a plot's PNG beside its output, or a file that a request answers with, as a download does, and a request may carry one, as an upload action does, or a chart's bitmap for its download. The reply or request announces it in `body`, with its MIME type and, for a download, a file name, as `{ "type": "image/png" }` or `{ "type": "text/csv", "name": "sales.csv" }`, and the bytes travel beside the message, as the transport carries them ([The Shiny transport](#the-shiny-transport)), so that no message depends on how.

## Progress

Where both sides named `progress`, R may send progress notes for any request while it runs, each by the request's id, as `{ "id": "28", "progress": { "value": 0.3, "message": "Rendering the report" } }`, with the share of the work done, from 0 to 1, in `value` and what it is doing in `message`, either of which it may leave out. A note is no reply: the request's reply still follows.

## One request at a time

R runs the requests that ask it for work one at a time, in the order they arrive, so that a request on a revision still computing waits for it, as the scheduler's topological order relies on, and a request that reads results waits behind a running evaluation, while a `cancel` or a `forget` acts as soon as R reads it. R keeps the queue itself, and runs each request as a function that returns a promise of its reply, so that where a request runs is R's choice: in the session's process for now, where it holds the process until it ends, and in a worker process later, such as a mirai daemon, which no message notices. A request's promise resolves to its reply whatever the block or the request's function did, an `error` included, and rejects only when R itself fails, in which case R replies `error` all the same, since nothing times out and the client waits for a reply to every request with an id. Between two requests, R returns to its event loop and handles the messages that came in meanwhile, so that a `cancel` or a `forget` drops a queued request before it starts, and a request that starts before its `cancel` arrives costs only time, since the client drops every reply for a revision it has superseded.

## Cancelling

A `cancel` names a request by its id, in `request`, as `{ "kind": "cancel", "request": "17" }`, and R drops that request if it has not started and replies `cancelled` to it, where both sides named `cancel`. Where both named `interrupt` too, R stops a request that has started as well, replying `cancelled`. In the session's process, a request that has started runs to its end, since R reads no message while it runs, and its reply is then the one it would have had, which the client keeps where the block's revision is still current and drops where it has been superseded. The client cancels an evaluation whose revision it has since superseded, and others as its scheduler decides, but never a one-time evaluation with parameters, which may write and so runs once per call ([Scheduling](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10#scheduling)).

## Forgetting blocks

When blocks leave the board, the client sends a `forget` naming them, as `{ "kind": "forget", "blocks": ["b", "c"] }`, and R drops their results and every queued request that evaluates or reads one of them, replying `cancelled` to each.
A board that the client opens in place of another has R forget every block of the one it replaces through the `hello` with which core starts again, rather than through a `forget`, since R takes a later `hello` as a fresh start of the session.
R then drops every result and every queued request, replying `cancelled` to each, while the block classes that packages and the app script registered stay.

## Locked boards

An app sets three locks, each on its own ([Locked boards and the properties of blocks](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.11#three-locks)):

- The load lock, the blockr option `lock_load`, which an app sets as `blockr.lock_load` and a deployment as `BLOCKR_LOCK_LOAD`, fixes the app to its opening board.
- The board lock, the blockr option `locked`, which an app sets as `blockr.locked` and a deployment as `BLOCKR_LOCKED`, fixes what every board that the app shows holds: its blocks and links, its name, every block's name and `locked`, and its stacks.
- A block's `locked` fixes the block's state under the board lock: `true` locks the block, `false` leaves it open, and `null`, which a block holds unless a script or a command sets another, follows the board lock.

Each lock is off unless the app or the deployment sets it.
R sends the locks with its reply to `hello`, as `{ "board": true, "load": true }`, with `false` for a lock that the app does not set, and an evaluation carries the block's `locked`, which R reads only under the board lock.

The client keeps to the locks.
Under the load lock, its store opens no JSON board's text, so that the app shows its opening board alone.
Under the board lock, its store refuses every change but one to the state of a block that the board lock leaves open, one to a board option's value and one to a plugin's state, which each plugin locks itself, and a frontend draws no control for what the locks fix.
Board options stay open on a locked board, since none reaches what R evaluates.

That stops only a client that plays by the rules, so R refuses what it can tell breaks the board lock or a block's lock, with an `error` whose condition names the lock and has no phase, as the fixture [`evaluate-locked`](fixtures/evaluate-locked.json) shows.
Under the board lock, R refuses an evaluation, with parameters or without, that binds a block's data inputs to other blocks or gives a locked block another state.
What R holds a block to depends on the load lock:

- Where the load lock is on too, R holds every block to the opening board, which it reads once, as the app starts.
  It reads every block's class, the ids its inputs bind to and its `locked`, and for a locked block its state and the block expression it builds from that state, or the `blockr_invalid()` or `blockr_waiting()` that building it signalled.
  Any other error from building a locked block's expression stops the app as it starts, naming each such block, since the board is broken and the operator fixes it.
  It then evaluates only that board's blocks, refusing one that the board lacks, with their opening links and the classes it read, whatever registry id a recipe names.
  It evaluates a locked block with the block expression it built as the app started, so that one whose opening state cannot run gets `invalid` to every evaluation, and a block left open with a block expression it builds from the request's state.
  It takes the parameters of every evaluation from the request.
- Without the load lock, R cannot tell which board the client shows, since no message opens a board.
  Once R has evaluated a block since the session started, it holds the block to the data inputs of that evaluation, and to the state of its first evaluation as a locked block where the request's `locked` says that the block is locked.
  A later `hello` starts that afresh.
  That holds against a defect in the client, but not against a client that sends another `locked`, so the board lock and the block locks are a guarantee only with the load lock.

Where both locks are on, R reads the blocks, the links and their `locked` of the JSON board that `serve()` was given, which it passes on as it is otherwise.
No migration runs in R, so it refuses such a board as the app starts where a block's class is one that the block registry lacks or its state's `version` is not the one that its class gives, naming each such block.
The deployer opens and saves the board once in an app of the same packages, which migrates it in the client.

R draws every output and runs every request as on any board, an action among them, with the board option values that the request carries, since the locks fix the board and its blocks' state, which no request changes.
A request that should not run on a locked board, such as one that evaluates what the client sends, is its package's to refuse, by reading the blockr option `locked`.

## Decoding

R decodes every message that the client sends, as `decode_message()` does, with yyjsonr, into plain values only: strings, numbers, logicals, lists and typed atomic vectors, never closures, calls, symbols or environments, so that nothing becomes code by being decoded and `bquote()` keeps a value a value. That is the protocol's only safety, since a block may still parse a string into code, so keeping the R process within bounds is the deployment's job. An array of one type becomes an atomic vector, an array of several types a list, an object a named list, and a string stays a string, while no array of objects becomes a data frame, no array of arrays a matrix, and a string in an array of numbers stays a string, where yyjsonr's defaults would read `"NA"` there as a missing number. A whole number too large for an R integer becomes a double. The client sends each message as text, and R decodes it itself, since Shiny's own decoding leaves every array a list and flattens a message that is itself an array.

A block class's `expr` gets the state as R decoded it, so its author writes `expr` against this decoding, as a Shiny author writes against an input's value. Each value, as a block's state holds it, decodes as:

| JSON | R |
|---|---|
| `["a"]` | `"a"` |
| `["a", "b"]` | `c("a", "b")` |
| `[]` | `list()` |
| `{}` | a named empty list |
| `[1, "a"]` | `list(1L, "a")` |
| `[1, "NA"]` | `list(1L, "NA")` |
| `[1, null]` | `c(1L, NA)` |
| `[1, 2.5]` | `c(1, 2.5)` |
| `[{"col": "a", "vals": ["x"]}]` | `list(list(col = "a", vals = "x"))` |
| `[[1, 2], [3, 4]]` | `list(1:2, 3:4)` |
| `3`, `3.0` | `3L`, `3` |
| `9007199254740993` | `9007199254740992`, a double |
| `true`, `null` | `TRUE`, `NULL` |
| `"~:x"`, `"~~a"` | `"~:x"`, `"~~a"`, strings, which typedjson would read as the symbol `x` and as `"~a"` |

So an arg that is a vector arrives as an atomic vector, of length one too, and an empty one as `list()`, which a body that needs a character vector turns into one, as `as.character()` does.

## Encoding

R writes what it sends with yyjsonr as well, as `encode_message()` does, which marks its text as JSON, so that Shiny's `session$sendCustomMessage()` sends it as it is. R's lack of scalars stays in R ([Principles](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1#principles)), so R writes every vector of length one bare, and marks with `I()` a value that has to stay an array, by the schema that gives its shape. An object is a named list, an empty one a named empty list, and `NULL` is written as `null`, as are `NA`, `NaN` and infinite numbers, so that a blockr option at `Inf` reaches the client as `null`, while a named atomic vector is written as an array without its names. A request's answer is one exception, which `encode_answer()` writes with every vector as an array ([Requests](#requests)). The opening board in `board` is another. In it, `blockr_ser()` writes a named vector as an object, so that a block's state keeps its names.
A string of class `json` goes in as it is, so that R passes on JSON it holds as text, such as the JSON board that `serve()` was given, without decoding it.

Where R cannot send a reply, as when its JSON cannot be written, or when its message would be larger than the transport sends ([The Shiny transport](#the-shiny-transport)), R sends an `error` in its place, since the client waits for a reply to every request with an id.
Its condition says why, and the reply to an `evaluate` carries the evaluation's properties, while R drops the evaluation's result, as an `error` leaves R none.

## The Shiny transport

Shiny carries the messages, through a module on each side, [`R/shiny-transport.R`](../../R/shiny-transport.R) in R and [`srcts/transport/shiny.ts`](../../srcts/transport/shiny.ts) in the client, so that leaving Shiny later replaces these two and nothing else. In the client, core's store, scheduler and `CoreApi` send their requests through the client of the protocol, [`srcts/protocol/client.ts`](../../srcts/protocol/client.ts), which runs over the transport, gives each request its id, holds everything but a session's `hello` until R has answered it, matches R's replies and progress notes to the requests waiting on them, and ignores a reply to a request it is not waiting on.

The client sends each message as its JSON text, with `Shiny.setInputValue("blockr", text, { priority: "event" })`, so that Shiny sends every message, one identical to the last included, and R decodes it as [Decoding](#decoding) has it and hands it to the session's evaluator from an observer that returns no promise, so that Shiny never holds the session's inputs while a request runs. R sends its messages with `session$sendCustomMessage("blockr", message)`, which writes to the websocket at once, so that progress reaches the client while a request runs, and the client hears them through `Shiny.addCustomMessageHandler("blockr", ...)`.

R starts each session with a message of its own, an object rather than an array, as `{ "body_url": "session/2f7c/dataobj/blockr-bodies?w=&nonce=9e1d", "max_request_size": 5242880, "max_message_size": 4194304 }`, which gives the URL that the client posts request bodies to, the largest body that Shiny takes there and the largest message that either side sends (below), and the client then sends its `hello`. R calls `session$allowReconnect(TRUE)`, so that a page whose session the server ended starts a new one, and ignores the value that the input starts a session with, since Shiny gives a new session the last value of every input, and so the last message that the page sent to the session before. A session ends when Shiny's websocket closes, as Shiny's `shiny:disconnected` event says, and the client then fails every request that waits on it, which may or may not have run, while it holds what it is asked to send until R has answered the next session's `hello`.

R's evaluator puts a reply's body in the reply's `body`, as `new_reply_body()` makes it. A reply's body of up to as many bytes as the blockr option `max_message_body` says, by default 1 MiB, or 4 MiB where bodies travel in binary frames (below), travels in the message, where the message then stays within `max_message_size` (below), so that it arrives with its reply, as a plot's PNG has to, while a larger one comes from a URL of the session's in its `url`, which R serves, from memory or from the body's file, until the client deletes it there once it has read the body, so that a request that the browser sends again after a broken connection is still answered, and so that the body holds up neither R nor the messages behind it on the websocket. A body travels in the message as the blockr option `message_body_encoding` says: as base64 in the body's `data` by default, or, with `"binary"`, in a binary frame of its own, which holds the length of the JSON of a message of the reply alone in four bytes, little-endian, that JSON and then the body's bytes. A frame costs R and the client less, but reaches the page only where Shiny's websocket is not wrapped in SockJS, as Shiny Server and Connect wrap it. The client takes the properties that carry a body out of it before it hands the reply on, with the bytes as a `Blob` of the body's type, or a `File` where the body names one. A request's body goes before the request, posted to the URL in `body_url` with the request's id in the query's `id`, and reaches R's evaluator in the request's `body`, which then holds the `name`, `size`, `type` and `datapath` of the file R wrote it to, as `shiny::fileInput()` gives a file, which stays until the session ends. Shiny refuses a body over its option `shiny.maxRequestSize`, 5 MB by default, as it refuses what `fileInput()` uploads, and the client refuses such a body itself before it posts it, which fails the request with the reason, since a refusal from Shiny can reach the page as a failed fetch. R replies `error` to a request that announces a body it never received.
A later `hello` starts the session afresh, so the transport drops the bodies that it holds for the session as the `hello` arrives: those that requests posted, with their files, and those that wait for the client to fetch them, whose URLs then answer as for a body that the client has fetched.
The client sends that `hello` once every message whose body it is sending has gone, and gives up every request that waits on R, which rejects as for a session that ended.

No message on the websocket is larger than the blockr option `max_message_size` says, by default 4 MiB, or `Inf` for no limit.
R sends nothing of a message that would be larger, and sends an `error` in place of the reply ([Encoding](#encoding)), whose condition, of class `protocol_message_too_large`, gives the message's size and the limit.
The client refuses to send a larger message itself, which fails each request in it with the reason.
A body never makes a message too large, since it comes from a URL where it would.

## Fixtures

Each file in [`fixtures/`](fixtures/) holds a message that the client sends, in `client`, the messages that R sends back, in `r`, each an array, and in `description` what it shows. The fixtures of evaluations, requests and outputs refer to the board in [`hello.json`](fixtures/hello.json), except where their description names another board, and their replies are what R sends, so that a test can stand in for R with them.

| Fixture | Shows |
|---|---|
| [`hello`](fixtures/hello.json) | the handshake of a core app, whose script left out some ids, which R drew |
| [`hello-locked`](fixtures/hello-locked.json) | the handshake of an app with both locks on, whose opening board leaves one block open |
| [`hello-block`](fixtures/hello-block.json) | the handshake of an app that serves a block alone, with `bound` |
| [`hello-file`](fixtures/hello-file.json) | the handshake of an app that serves a JSON board |
| [`hello-declared`](fixtures/hello-declared.json) | the handshake of an app whose script loaded a package that declares modules, with what R builds from what is registered and declared, and the URLs it serves each file at |
| [`blockr-options`](fixtures/blockr-options.json) | reading blockr options, one set as an R option, one through an environment variable and two not set |
| [`evaluate`](fixtures/evaluate.json) | an evaluation of a block with two inputs |
| [`evaluate-traced`](fixtures/evaluate-traced.json) | the evaluation of `evaluate`, sent while the client records spans, with the context of the client's span in `traceparent` |
| [`evaluate-warning`](fixtures/evaluate-warning.json) | an evaluation that raises a warning |
| [`evaluate-variadic`](fixtures/evaluate-variadic.json) | an evaluation of a variadic block |
| [`evaluate-error`](fixtures/evaluate-error.json) | an evaluation that fails |
| [`evaluate-invalid`](fixtures/evaluate-invalid.json) | an evaluation of a state that cannot run |
| [`evaluate-waiting`](fixtures/evaluate-waiting.json) | an evaluation of a block that runs only once asked, as a write block in manual mode does |
| [`evaluate-params`](fixtures/evaluate-params.json) | a one-time evaluation with parameters |
| [`evaluate-missing`](fixtures/evaluate-missing.json) | an evaluation that names a result R does not hold |
| [`evaluate-locked`](fixtures/evaluate-locked.json) | an evaluation that gives a locked block another state, which R refuses under both locks |
| [`several-requests`](fixtures/several-requests.json) | several requests in one message |
| [`request`](fixtures/request.json) | a block class's request |
| [`request-error`](fixtures/request-error.json) | a block class's request that fails |
| [`request-action`](fixtures/request-action.json) | an action that receives a file |
| [`request-option`](fixtures/request-option.json) | a board option's request |
| [`request-plugin`](fixtures/request-plugin.json) | a plugin's request |
| [`request-progress`](fixtures/request-progress.json) | progress notes, and an answer that is a file |
| [`request-output`](fixtures/request-output.json) | an output class's request that carries a file |
| [`request-renderer`](fixtures/request-renderer.json) | a renderer's own request |
| [`output`](fixtures/output.json) | a table output |
| [`output-plot`](fixtures/output-plot.json) | a plot output with its PNG |
| [`output-warning`](fixtures/output-warning.json) | an output whose output family warns |
| [`output-error`](fixtures/output-error.json) | an output that fails |
| [`cancel`](fixtures/cancel.json) | cancelling a request |
| [`forget`](fixtures/forget.json) | forgetting blocks |

R's test suite decodes each message that the client sends and checks that it holds plain values only, and writes each message that R sends from R values, which [`helper-protocol.R`](../../tests/testthat/helper-protocol.R) gives, and checks that it holds the same JSON as its fixture, arrays and objects alike ([`test-protocol.R`](../../tests/testthat/test-protocol.R)). The JS test suite type-checks every fixture as a value of the types of its messages, so that a fixture fails on a property that its type lacks as it does on one that its type requires and the fixture leaves out ([`fixtures.test.ts`](../../srcts/protocol/fixtures.test.ts)). Both check that the fixtures of the handshake speak their side's protocol version. A message whose shape changes changes its fixture, its R values and its types together, or a suite fails.
