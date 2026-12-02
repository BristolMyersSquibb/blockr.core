# Block class fixtures

A block class's two halves, its R side and its UI module, meet only in
JSON, so its R tests and its module tests share one fixture file, which
lists states and records what the class's requests answer. Called in a
test, `expect_block_fixture()` checks that the block expression built
for each listed state runs on the sample inputs and, where every one
does, records the answer of each listed request call and keeps both as a
testthat file snapshot (see
[`testthat::expect_snapshot_file()`](https://testthat.r-lib.org/reference/expect_snapshot_file.html)),
`_snaps/<test file>/<name>.json` in the package's `tests/testthat/`. The
module tests read it through the stub of the block's host that core
ships, `stubBlockHost()` of `@blockr/core/stubs`, which answers the
module's requests from it and refuses a submit of a state it does not
list. A change to what a request answers then fails the test until the
snapshot is accepted.

## Usage

``` r
expect_block_fixture(
  x,
  states,
  inputs = list(),
  requests = list(),
  name = NULL
)
```

## Arguments

- x:

  A block class or a registry id

- states:

  A list of states, each a named list of the state args' values

- inputs:

  Sample upstream results by data input, with a variadic block's under
  `...`

- requests:

  A list of request calls, each a list of the request's `name` and,
  optionally, its `args`, `options` and `file` (see
  [`run_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md))

- name:

  The fixture's file name, without extension, which defaults to the
  class's id

## Value

Called for its expectations, returning invisibly.

## Details

The fixture is a JSON object holding the `states` and the `requests`.
Each state is written as a board's JSON holds the state of a block given
those args (see
[`blockr_ser()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_ser.md)):
as its constructor takes it from the frame `expr` ran in, so that an arg
left out takes its default, and by the JSON Schema that the class's UI
module ships. A module test then compares the state a module submits
with it as it is. Each request is written with its `name`, the `args`
and `options` it was called with, the `file` it was sent, where it was
sent one, and its `answer`, with every vector as an array, as R writes a
request's answer.

In a test file, such as `tests/testthat/test-head-block.R`:

    test_that("the head block's fixture", {
      expect_block_fixture(
        head_block,
        states = list(list(n = 6L), list(n = 10L)),
        inputs = list(data = datasets::iris),
        requests = list(list(name = "n_max"))
      )
    })
