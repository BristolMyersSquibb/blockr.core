# Blockr conditions

Wrappers for
[`rlang::abort()`](https://rlang.r-lib.org/reference/abort.html),
[`rlang::warn()`](https://rlang.r-lib.org/reference/abort.html) and
[`rlang::inform()`](https://rlang.r-lib.org/reference/abort.html). In
addition to `class`, conditions inherit from "blockr_error",
"blockr_warning" or "blockr_message".

## Usage

``` r
blockr_abort(..., class = character(), envir = parent.frame())

blockr_invalid(..., class = character(), envir = parent.frame())

blockr_waiting(..., class = character(), envir = parent.frame())

blockr_warn(
  ...,
  class = character(),
  envir = parent.frame(),
  frequency = "always",
  frequency_id = NULL
)

blockr_inform(
  ...,
  class = character(),
  envir = parent.frame(),
  frequency = "always",
  frequency_id = NULL
)
```

## Arguments

- ...:

  Forwarded to
  [`cli::pluralize()`](https://cli.r-lib.org/reference/pluralize.html)

- class:

  Condition class

- envir:

  Forwarded to
  [`cli::pluralize()`](https://cli.r-lib.org/reference/pluralize.html)

- frequency, frequency_id:

  Forwarded to
  [`rlang::warn()`](https://rlang.r-lib.org/reference/abort.html)

## Value

Called for side-effect of signaling conditions.

## Details

Two more wrappers stop a block without failing it. Each signals an error
that also inherits from "blockr_invalid" or "blockr_waiting", and R then
runs nothing more of the block and reports it with the status of that
name. R records neither error as a condition of the evaluation, but
keeps its message as the block's reason (see
[`evaluate_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)).

- The signal `blockr_invalid()` says that a block's state cannot run
  yet, such as a selection the user emptied.

- The signal `blockr_waiting()` says that a block's state can run, but
  that the block runs only once something else happens. An example is
  the write block of blockr.io in manual mode: it writes only once its
  save button passes `save` to its
  [`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
  method.

A block class signals either from its `expr` or a
[`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
method, while the check of a function given as its `inputs` signals an
error with `blockr_abort()` (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).

## Examples

``` r
merge_block <- new_block_class(
  "merge_block",
  inputs = function(x, y) {
    if (!is.data.frame(x) || !is.data.frame(y)) {
      blockr_abort("The merge block joins two data frames.",
                   class = "merge_block_inputs_invalid")
    }
  },
  expr = function(by) {
    if (!length(by)) {
      blockr_invalid("Choose at least one column to join by.")
    }
    bbquote(merge(.(x), .(y), by = .(by)))
  },
  ui = js_module("merge-block.js")
)

evaluate_block(merge_block, list(by = character()), list(x = "a", y = "b"),
               list(a = datasets::BOD, b = datasets::BOD))
#> <block_evaluation> invalid
#> Reason: Choose at least one column to join by.

evaluate_block(merge_block, list(by = "Time"), list(x = "a", y = "b"),
               list(a = datasets::BOD, b = 1:3))
#> <block_evaluation> error
#> Conditions:
#>   error in inputs: The merge block joins two data frames.
```
