# Evaluating a block

This guide follows the third of the three flows that [the overview of
core’s
client](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/client.md)
names: from a frontend’s demand until core mounts the block’s output.
Three modules carry the flow:

- The scheduler decides what R evaluates, and keeps the revision and the
  status of each block.
- The protocol’s client sends the messages of the wire protocol, and
  hands each of R’s replies to the request that waits on it.
- The Shiny transport carries the messages between the page and R.

The design page [Evaluation in the
client](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10)
gives what the scheduler does. The design page [Wire
protocol](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.9)
gives the reasons for the protocol. The file
[`inst/protocol/README.md`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md)
specifies each message of the protocol, with its properties and what R
does with it. This guide links that file rather than repeat it. It
explains how core’s client sends the messages, and what it does with R’s
replies.

## The steps

A frontend has core draw a block’s output with two calls. It demands the
block from the scheduler, and it has core mount the block’s output where
it shows the block. From there, the modules take these steps:

``` mermaid
sequenceDiagram
    participant F as Frontend
    participant S as Scheduler
    participant C as Protocol's client
    participant T as Shiny transport
    participant R
    participant M as Mount of the output
    F->>S: demand()
    F->>M: mountOutput()
    S->>C: request() of an evaluate
    C->>T: send()
    T->>R: The evaluate
    R->>T: The block's status
    T->>C: The reply
    C->>S: The reply
    S->>M: The block's status changed
    M->>S: request() of an output
    S->>C: request() of an output
    C->>T: send()
    T->>R: The output request
    R->>T: The output
    T->>C: The reply, with its body
    C->>S: The reply
    S->>M: The output
    M->>M: Mounts the renderer that the output names
```

1.  The frontend demands the blocks that it shows, through
    [`demand()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulerdemand)
    of `CoreApi.scheduler`, at an evaluation priority. Core’s basic
    frontend demands every block at 1, and the blocks whose cards are in
    view at 2.
2.  The frontend has core mount the output of each block that it shows,
    with
    [`CoreApi.mountOutput()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapimountoutput).
    Core asks R for no output yet, since the block does not read
    `ready`.
3.  Once the task in which the demand changed has ended, the scheduler
    works out what to send, in a pass. The pass finds the blocks that
    are needed: each block that something demands, with every block
    upstream of it.
4.  The pass sends an evaluation of each needed block that reads `stale`
    or `unevaluated`. The blocks at the highest evaluation priority go
    first, and upstream blocks go before downstream ones. Each
    evaluation carries the block’s recipe: the block’s class, its state,
    and for each input the upstream block that it binds, with that
    block’s revision.
5.  The protocol’s client gives the `evaluate` an id, and the Shiny
    transport sends it to R.
6.  R evaluates the block in its turn, with each input bound to the
    result that R holds of the upstream block, at that revision. R keeps
    the result. It replies with the block’s status, the result’s summary
    and the conditions that the evaluation raised ([Evaluating a
    block](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md#evaluating-a-block)).
7.  The Shiny transport hears R’s reply, and the protocol’s client
    resolves the scheduler’s request with it.
8.  The scheduler takes the reply, since it is for the block’s current
    revision. The block reads `ready`, and the scheduler tells its
    subscribers that the block’s status changed.
9.  The mount of the output hears that the block reads `ready`, and asks
    R for the output through the scheduler while the output is on screen
    ([Mounting a block’s
    output](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html#mounting-a-blocks-output)).
10. R makes the output with the output family of the block’s class, and
    replies with it
    ([Outputs](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md#outputs)).
    The output names the renderer that draws it.
11. Core mounts that renderer in the element, and the renderer reads the
    output through its
    [`OutputHost`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Outputs.html#outputhost).

The sections below take the modules in the order of the steps.

## The scheduler

Core creates one scheduler for each board, beside the store, with
`createScheduler()` of
[`scheduler.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/scheduler.ts).
Core ends the scheduler as the next board opens. Frontends and plugins
reach five of the scheduler’s methods through `CoreApi.scheduler`:
[`demand()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulerdemand),
[`evaluate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulerevaluate),
[`invalidate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulerinvalidate),
[`status()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulerstatus)
and
[`subscribe()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulersubscribe).
Core alone calls the other four:
[`request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulerrequest),
[`inputs()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulerinputs),
[`start()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulerstart)
and
[`session()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulersession).
The
[`Scheduler`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#scheduler)
of the reference gives the signature of each.

The scheduler keeps what it knows in signals of @preact/signals-core:

- The board as the scheduler last saw it, and the block registry that
  the board opened with.
- The inputs that R binds itself, for a block that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  serves alone.
- The revision of each block, R’s latest reply for the block, and the
  evaluation of the block that the transport could not send since, if
  any.
- The evaluations, the outputs and the requests that the scheduler sent
  and R has not answered yet.
- The demands and the one-time evaluations.
- Whether the scheduler holds its evaluations back.

The rest follows from these with `computed()`: the graph of the board’s
links, the inputs of each block, the status of each block and the blocks
that are needed. One effect runs whenever any of it changes. The effect
settles each one-time evaluation whose blocks are current, tells the
subscribers which statuses changed, and has a pass work out what to
send. Plain functions in the files beside `scheduler.ts` make the
decisions:

| File | What it decides |
|----|----|
| [`revisions.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/revisions.ts) | The revisions of the blocks after a change to the board |
| [`recipes.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/recipes.ts) | The inputs of each block’s recipe, and the inputs that no link feeds |
| [`needs.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/needs.ts) | The blocks that are needed, each at its evaluation priority |
| [`status.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/status.ts) | The status of each block |
| [`evaluations.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/evaluations.ts) | What happens to the one-time evaluations |
| [`plan.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/plan.ts) | What a pass cancels, rejects and sends |

### Revisions

Each block has a revision, a number that the scheduler keeps for the
page and never saves
([Revisions](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10#revisions)).
Every revision comes from one counter for the page. The function
[`start()` of
`start.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
creates the counter, and hands it to the scheduler of each board. So the
scheduler of a board that opens later gives each block a revision above
any that its id had.

A block gets a new revision in five cases, and so does every block
downstream of it:

- A board opens. Every block of the board gets its first revision, and
  reads `unevaluated`.
- A delta changes the block’s class or its state, or the upstream block
  that one of its inputs binds, as a new link does. A block that the
  delta adds gets its first revision.
- A frontend or a plugin invalidates the block, with
  [`invalidate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulerinvalidate).
- R replies `missing` for the block’s current revision, while the block
  reads `ready`. Only a fault in R causes that.
- A new session starts. Every block gets a new revision.

Nothing else changes a revision: not a rename, a block’s `locked`, a
stack, a plugin’s state or a board option. A block that leaves the board
loses its revision and its status. The scheduler then has R forget the
block, with a `forget` ([Forgetting
blocks](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md#forgetting-blocks)).
The counter stops at 2⁵³ − 1, the largest whole number that a double
holds exactly. The scheduler then stops, with an error that asks for the
page to be reloaded.

### Demands and one-time evaluations

The scheduler keeps evaluated what something demands, with everything
upstream of it
([Demand](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10#demand)).
It evaluates nothing else, but for one-time evaluations and evaluation
in the background.

A demand has an owner, such as “blockr.dock”, and an evaluation
priority, which is 0 unless the owner gives another. Its blocks are a
set of ids, or a function of the board. The scheduler calls such a
function again after every change to the board. A function that throws
demands nothing until it returns, and the scheduler logs an error that
names its owner. The
[`Demand`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#demand)
that `demand()` returns replaces its blocks with `set()`, and ends with
`release()`. Three parts of core hold demands:

- Core’s basic frontend demands every block, and the blocks whose cards
  are in view above them ([Drawing the
  page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#drawing-the-page)).
- The card of a block that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  serves alone demands that block at 0
  ([`srcts/page/alone.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/page/alone.ts)).
- With the blockr option `gate_visibility` set to `FALSE`, the scheduler
  demands every block itself, at 0.

A one-time evaluation,
[`evaluate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulerevaluate),
comes in two kinds:

- Without parameters, it brings the blocks and everything upstream of
  them up to date, without keeping them so. It resolves with the status
  of each block, once none of them reads `stale` or `unevaluated`. Core
  runs one before each request that reads blocks, whether the request is
  of a block class ([A request of a block
  class](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/core-api.html#a-request-of-a-block-class))
  or of a plugin ([A plugin’s
  requests](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#a-plugins-requests)).
- With parameters, it evaluates each block once, whether the block is
  current or not, as a write block’s save button asks through its host.
  R passes the parameters to the block’s
  [`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
  method. The scheduler sends such an evaluation once R holds what the
  block reads, and never cancels it. The one-time evaluation resolves
  with the statuses that R’s replies give. It rejects where an unlinked
  input or a block upstream keeps one of its blocks `waiting` before the
  block’s evaluation goes, since no result is in sight. It also rejects
  where the session ends before R replies, since the evaluation may have
  run.

A block takes the highest evaluation priority of anything that needs it.
That is the priority of a demand or a one-time evaluation of the block
itself, or of a block downstream of it. So what a frontend shows goes
first, with everything upstream of it.

### Statuses

The method
[`status()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulerstatus)
gives a block’s
[`BlockStatus`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#blockstatus)
([Statuses](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10#statuses)).
The method
[`subscribe()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulersubscribe)
calls back with the blocks whose status changed. A block’s status is the
first of these that holds
([`status.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/status.ts)):

1.  It reads `waiting` while an unlinked input, or a block upstream that
    reads `failed`, `invalid` or `waiting`, keeps it from running. Its
    `keptWaiting` names what keeps it waiting, and its `reason` says so
    in words.
2.  It reads `failed` while the transport could not send the evaluation
    of its current revision, as for a message larger than R takes. Its
    `unsent` says why. Once its revision moves on, it reads `stale`
    until R replies.
3.  It reads `unevaluated` before R’s first reply for it.
4.  It reads `stale` while its revision is newer than that of R’s latest
    reply. It keeps that reply’s conditions and summary, so a block that
    failed before it went stale shows why.
5.  Otherwise, it reads what R’s latest reply says: `ready` for `ok`,
    `failed` for `error`, `invalid` for `invalid` and `waiting` for
    `waiting`.

The scheduler takes a reply only where the reply is for the block’s
current revision. It also drops the reply where an input or a block
upstream keeps the block waiting by the time the reply arrives. A reply
of `cancelled` or `missing` counts as none.

The scheduler keeps a status as the same object until the status
changes, as React’s `useSyncExternalStore()` needs. The hook
[`useStatus()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/React-SDK.html#usestatus)
of core’s React SDK reads a block’s status that way. The notifications
of the board follow the statuses too
([`srcts/core/notifications.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/notifications.ts)).
They hold one notification for each condition of each block’s status,
and one of core’s for each `unsent`.

### A pass

The scheduler works out what to send in a pass, with `evaluationPlan()`
of
[`plan.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/plan.ts).
A pass runs once the task in which something changed has ended. By then,
every subscriber of the store has heard of the change. So a frontend
that changes its demand from its own subscription to the store is heard
first. A pass also runs at the time that something waits for, such as
the end of the delay of evaluation in the background. Each pass takes
four steps:

1.  It cancels three kinds of evaluation, but never one with parameters:
    - An evaluation whose block’s revision has moved on.
    - An evaluation that nothing needs any more, unless R may be running
      it already. The scheduler counts the oldest of what it sent and R
      has not answered as the one that R runs.
    - An evaluation below evaluation priority 0, behind which an output,
      a request or an evaluation at a higher priority has waited 5 s
      in R. The scheduler cancels such an evaluation only where R names
      the capability `interrupt`.
2.  It rejects each one-time evaluation with parameters whose block an
    unlinked input or a block upstream keeps waiting.
3.  It sends an evaluation of each needed block that reads `stale` or
    `unevaluated`, and of each block that a one-time evaluation with
    parameters waits for. The blocks at the highest evaluation priority
    go first, in topological order within one priority. A block goes
    only once R holds the results that it reads, at their current
    revisions, or will compute them before it. The blockr option
    `evaluation_queue`, 2 by default, says how many evaluations the
    scheduler keeps waiting in R behind the one that R runs. With 0, the
    scheduler sends the next evaluation only once R’s last reply is
    back. With -1, it sends every evaluation at once.
4.  It evaluates in the background, where the blockr option
    `background_evaluation_delay` sets a delay. Once R has had nothing
    else to run for that many seconds, the scheduler evaluates a block
    that nothing needs and that reads `stale` or `unevaluated`, at
    evaluation priority -1. It sends one such evaluation at a time,
    upstream blocks first. Once anything else arrives, it stops, and
    waits the delay again.

Until core calls
[`start()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulerstart),
a pass does not send anything ([The
steps](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-steps),
step 17).

A pass cancels an evaluation through the protocol’s client, which sends
R a `cancel`
([Cancelling](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md#cancelling)).
Where R has not started the evaluation, R drops it and replies
`cancelled`. The session’s evaluator in R names no `interrupt`, since
the session’s process cannot stop what it has started. So R runs an
evaluation that it has started to its end. With this evaluator, the
scheduler never cancels an evaluation in the background to make way for
other work.

### Outputs and requests

Each output and each request goes to R through the scheduler’s
[`request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulerrequest),
so that the scheduler sees all that R is asked to run:

- Each output, which the mount of the output asks for
  ([`srcts/mount/output.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/output.ts)).
- Each request of a block class, an output class or a renderer, whose
  answers core keeps for the board
  ([`srcts/mount/answers.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/answers.ts)).
- Each request of a board option, which the host of the board option’s
  UI sends
  ([`srcts/mount/option.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/mount/option.ts)).
- Each request of a plugin, which `CoreApi.request()` sends
  ([`srcts/core/requests.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/requests.ts)).

While R has not answered one of them, R is not idle for evaluation in
the background. Where R names `interrupt`, the scheduler cancels an
evaluation below evaluation priority 0 once one of them has waited 5 s
behind it.

Where R replies `missing`, `request()` hands the reply back to its
caller ([Missing
results](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md#missing-results)).
The caller asks again once the blocks are evaluated at their current
revisions. Where R lacks the result of a block that reads `ready` at
that revision, the scheduler first invalidates the block. Where the
session ends before R replies, the scheduler sends the request to the
next session again. That holds for an output, a request of an output
class or a renderer, and a block class’s request that is no action. The
scheduler rejects an action, a board option’s request and a plugin’s
request instead, since they may have run and may write.

Core reads blockr options through the protocol’s client directly,
without the scheduler ([The blockr options that core reads as it
starts](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-blockr-options-that-core-reads-as-it-starts)).

### A new session and the end

R may start a new session while the page lives, as after the server
ended the last one ([A later
session](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#a-later-session)).
Once R has answered the new session’s hello, core calls
[`session()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.html#schedulersession).
The new session holds no results, so the scheduler gives every block a
new revision
([Scheduling](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.10#scheduling)).
Every block that R evaluated then reads `stale`, and frontends keep
drawing the last outputs that core holds. What is demanded is evaluated
again, at the new revisions.

As another board opens, core aborts the scheduler’s signal ([Starting
again for a board that opens
later](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#starting-again-for-a-board-that-opens-later)).
The scheduler then sends R nothing more, and tells its subscribers
nothing more. It rejects every one-time evaluation and every request,
and takes no reply to what it sent.

## The protocol’s client

Core creates the protocol’s client once for the page, with
`createClient()` of
[`srcts/protocol/client.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/protocol/client.ts).
The client runs over the Shiny transport, and outlives every board that
opens.

In each session, the client takes these steps:

1.  R starts the session, and the transport tells the client.
2.  The client sends `hello`, which names the version of the protocol
    that core speaks and the capabilities `cancel`, `interrupt` and
    `progress` ([The
    handshake](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md#the-handshake)).
3.  Until R has answered the hello, the client holds every other request
    that it is asked to send.
4.  R answers the hello, and the client keeps the capabilities that both
    sides named.
5.  The client sends what it held. The requests without a body go in one
    message, and each request with a body goes in a message of its own.
6.  The client hands R’s reply to core, which goes on as [Starting the
    page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.md)
    has it.

Where R speaks another major of the protocol, the client stops for good.
It rejects what it held, and sends R nothing more.

Each request gets an id from a count for the page, and R’s reply echoes
the id. The client resolves the request’s promise with R’s reply,
whatever its status, and with the reply’s binary body, if any. It
ignores a reply that no request waits on, such as one to a hello that
Shiny sent again after a reconnect. It hands each progress note of R to
the request’s `progress`, a function that the caller passes
([Progress](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md#progress)).

A caller gives a request up by aborting the signal that it passed. Where
the client still holds the request, the request ends `cancelled`, and
the client sends nothing. Where R holds the request, the client sends R
a `cancel`, if both sides named `cancel`, and the request ends with
whatever R replies. The client sends a `forget` the same way as a
request, but waits for no reply.

When a session ends, the client rejects each request that waits on R
with a `SessionEndedError`, since the request may or may not have run.
The client keeps what it holds for the next session. As another board
opens, core calls the client’s `hello()`, and the client starts the
session afresh:

1.  It rejects everything that waits on R and everything that it holds,
    with a `SessionEndedError`.
2.  It sends another `hello`, once every message whose body the
    transport is sending has gone. So R hears those messages before the
    hello, which drops them.
3.  It holds what it is asked to send, until R has answered the hello.

## The Shiny transport

The Shiny transport carries the messages between the page and R, in two
files:
[`srcts/transport/shiny.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/transport/shiny.ts)
in the client and
[`R/shiny-transport.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/R/shiny-transport.R)
in R ([The Shiny
transport](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md#the-shiny-transport)).
Leaving Shiny later replaces these two files and nothing else.

The client’s half sends a message in three steps:

1.  It writes the message as JSON text. It refuses a message larger than
    the blockr option `max_message_size` allows, which fails each
    request in the message.
2.  It posts the body of each request in the message to the URL that R
    gave the session, with the request’s id. It refuses a body larger
    than Shiny takes.
3.  It sends the text with
    `Shiny.setInputValue("blockr", text, { priority: "event" })`. The
    priority `"event"` has Shiny send every message, even one identical
    to the last.

R’s half decodes the message with `decode_message()` of
[`R/protocol.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/R/protocol.R),
and hands it to the session’s evaluator. R sends its messages with
`session$sendCustomMessage("blockr", message)`. The client’s half hears
them through `Shiny.addCustomMessageHandler("blockr", ...)`, and tells
three kinds of message apart:

- An array holds R’s replies and progress notes, which the transport
  hands to the protocol’s client in order.
- A binary frame holds a reply and the reply’s body.
- An object with `body_url` starts a session. It gives the URL for the
  bodies of requests, the largest body and the largest message that R
  takes, and Shiny’s token of the session. The client’s log records name
  the session by that token.

A reply’s body comes as base64 in the body’s `data`, in a binary frame,
or from a URL of the session in the body’s `url`, as R’s blockr options
say. The transport fetches a body from its URL, and then deletes the
body there. It hands the reply on without these properties, with the
body as a `Blob`, or as a `File` where the body has a name. A session
ends when Shiny’s websocket closes, as Shiny’s `shiny:disconnected`
event says.

## What R does

R’s half of the flow runs in the session’s evaluator, which
`new_evaluator()` of
[`R/evaluator-class.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/R/evaluator-class.R)
makes for each Shiny session. The evaluator acts at once on a `hello`, a
`cancel` and a `forget`. It queues every other request, and runs the
queued requests one at a time, in the order they arrive, in the
session’s process ([One request at a
time](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md#one-request-at-a-time)).
Between two requests, it returns to R’s event loop. So a `cancel` or a
`forget` that arrives meanwhile drops a queued request before it starts.
The evaluator names the capabilities `cancel` and `progress`, and no
`interrupt`.

The functions of
[`R/evaluator-answer.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/R/evaluator-answer.R)
answer each kind of request:

- For an `evaluate`, `answer_evaluate()` replies `missing` where R lacks
  a result that the recipe names. Otherwise, it binds each input to that
  result, and evaluates the block, as
  [`evaluate_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
  does. Where R replies `ok`, it keeps the result under the block’s id,
  with the revision, the block expression and the registry id of the
  block’s class. Otherwise, it drops the result that it held of the
  block.
- For an `output`, `answer_output()` makes the output from the block’s
  result at the revision named, with the output family of the block’s
  class. It adds the renderer that draws the output, and keeps that
  renderer with the result, for the renderer’s own requests.

## Spans

While the page records spans, the protocol’s client records a span of
each `evaluate`, `output` and `request`, from the call until R replies
([Tracing](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#tracing)).
The span’s name is `evaluate`, `output`, or `request` with the request’s
name, as `request columns`, which is how R names its own span of the
message. The client records no span of `hello` or of any other kind of
message, and R records none of those either. The request carries the
span’s context in `traceparent`, so that R’s span of the request is a
child of it ([The `traceparent` of a
request](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/logging-and-tracing.html#the-traceparent-of-a-request)).

- The span of an evaluation starts a trace of its own, with a link to
  the span of the edit that caused it (below).
- The span of an output or a request goes under the span that was active
  as its caller called, in every session that it goes to. The span of an
  output names the registry id of the block’s class too.

Each span holds the ids that its message names: the block’s id and its
revision, the registry id of the block’s class for an evaluation, and
the type and the name of a request, with what the request belongs to.
Once R replies, the span holds R’s status of the reply as
`blockr.reply.status`. The client marks the span failed where R replies
`error`, or where no reply comes.

### From an edit to its evaluations

The span of an evaluation does not go under the span that is active as
the scheduler sends the evaluation. It links to the span of the edit
that caused it instead:

1.  A command runs, and its span is active while the store applies and
    announces the command’s deltas.
2.  The scheduler hears each delta. It gives a new revision to each
    block whose recipe the delta changed, and to each block downstream
    of it ([Revisions](#revisions)).
3.  The scheduler keeps, for each of those blocks, the context of the
    span that was active as the block got its revision, with
    `activeSpanContext()` of
    [`srcts/trace`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/trace).
    That is the command’s span.
4.  Later, in its next pass, the scheduler has the protocol’s client
    send R the block’s evaluation, with a link to that span.
5.  The protocol’s client starts the span `evaluate` as the root of a
    new trace, with that link.

So a trace leads from an edit to every evaluation that the edit caused.
Where no span was active as a block got its revision, the span of its
evaluation links to none.

``` mermaid
sequenceDiagram
    participant P as Plugin
    participant Cmd as Command registry
    participant S as Store
    participant Sch as Scheduler
    participant PC as Protocol's client
    participant R
    P->>Cmd: run(), inside a span of its own
    Cmd->>Cmd: Starts the command's span, under the plugin's
    Cmd->>S: The command's deltas
    S->>Sch: Announces each delta
    Sch->>Sch: New revisions, each with the command's span
    Cmd->>P: Ends the command's span, and resolves
    Sch->>PC: The evaluation, with a link to the command's span
    PC->>PC: Starts the span evaluate, in a new trace
    PC->>R: evaluate, with the span's context in traceparent
    R->>PC: The reply
    PC->>PC: Ends the span, with R's status
```

## The modules

### The scheduler

- **Entry point:** `createScheduler()` of
  [`scheduler.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/scheduler.ts),
  which
  [`srcts/scheduler/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/scheduler)
  offers. Core calls it in `boot()` of
  [`start.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts),
  before the store opens the board.
- **Data:** what the scheduler knows, and what follows from it, as
  above. Beside those, it holds its subscribers, the controller of each
  evaluation that it sent, and the function that settles each one-time
  evaluation. For each block, it also holds the context of the span to
  which the block’s evaluation links.
- **Calls:** the store, whose changes it follows, the protocol’s client,
  and the graph of the board’s links, from
  [`srcts/graph`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/graph).
  It writes through the page’s log, and reads the active span from
  core’s tracing.
- **Tests:**
  [`scheduler.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/scheduler.test.ts)
  plays R over the protocol’s own client, with `playR()` of
  [`srcts/testing/r.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/testing/r.ts),
  on the board of the protocol’s fixtures. Its tests sit under
  `revisions`, `statuses`, `demand and scheduling`,
  `one-time evaluations`, `the end`,
  `one-time evaluations with parameters`,
  `evaluation in the background`, `a new session`, `requests` and
  `spans`. Each file of plain functions has tests of its own beside it,
  such as
  [`plan.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/scheduler/plan.test.ts)
  for what a pass sends and cancels.
- **Reference:**
  [Evaluation](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Evaluation.md),
  the scheduler with its demands and statuses. The `scheduler` of
  [`CoreApi`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Core-API.html#coreapi)
  gives frontends and plugins five of its methods.

### The protocol’s client

- **Entry point:** `createClient()` of
  [`client.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/protocol/client.ts),
  which
  [`srcts/protocol/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/protocol)
  offers, with the types of the messages from
  [`messages.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/protocol/messages.ts).
  Core calls it once for the page, in [`start()` of
  `start.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts).
- **Data:** the count of the ids of requests, whether a session runs and
  whether R has answered its hello, and the capabilities that both sides
  named. It also holds the requests that wait on R, the requests that it
  holds, the messages with bodies that the transport is sending, and why
  it stopped, if it did.
- **Calls:** the transport that it runs over. It writes through the
  page’s log, and records its spans through core’s tracing.
- **Tests:**
  [`client.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/protocol/client.test.ts)
  plays R over a transport that keeps what the client sends. Its tests
  sit under `the handshake`, `replies`, `bodies`, `a session that ends`,
  `another hello in the session`,
  `a hello that R answers at another major of the protocol`,
  `a request given up`, `the protocol's fixtures` and `spans`. The tests
  in
  [`fixtures.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/protocol/fixtures.test.ts)
  type-check each of [the protocol’s
  fixtures](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/inst/protocol/fixtures)
  against the types of the messages.
- **Reference:** none. No entry of the reference exports the client,
  since modules reach R through their hosts and `CoreApi`.

### The Shiny transport

- **Entry point:** `shinyTransport()` of
  [`shiny.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/transport/shiny.ts),
  which
  [`srcts/transport/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/transport)
  offers. The function `startPage()` creates the transport, and passes
  it to [`start()` of
  `start.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
  ([Starting the
  page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#how-the-page-starts-core)).
- **Data:** R’s message that started the session that runs, with the URL
  for the bodies of requests, the limits and the session’s token. It
  also holds a count of the sessions that started and ended, so that a
  message whose body outlived its session goes nowhere.
- **Calls:** Shiny’s JS API, `fetch()`, and the jQuery that Shiny puts
  on the page.
- **Tests:**
  [`shiny.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/transport/shiny.test.ts)
  plays Shiny’s JS API, R’s half and the browser’s `fetch()`. Its tests
  sit under `the Shiny transport` and `the Shiny transport on the page`.
  R’s half has its tests in
  [`test-shiny-transport.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/tests/testthat/test-shiny-transport.R).
  The test in
  [`test-shiny-transport-browser.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/tests/testthat/test-shiny-transport-browser.R)
  runs both halves, with core’s client on a page in Chrome.
- **Reference:** none.
