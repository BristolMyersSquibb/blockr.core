# Block evaluation

A block is evaluated from its class, its state and the results of the
blocks upstream of it, building no block. Given a registry id or a block
class, `evaluate_block()` runs the checks of a function given as the
class's `inputs` with the upstream results, calls the class's `expr`
with the state, interpolates what it returns into the block expression
(see
[`interpolate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/interpolate.md))
and runs that with the generic `block_eval()`, before describing the
result with the generic `result_summary()`.

## Usage

``` r
evaluate_block(x, state = list(), inputs = list(), results = list(), ...)

block_eval(x, expr, env, ...)

# S3 method for class 'block'
block_eval(x, expr, env, ...)

eval_env(data)

result_summary(result)

# Default S3 method
result_summary(result)
```

## Arguments

- x:

  For `evaluate_block()`, a block class, or the registry id of one that
  the block registry holds, as
  [`registry_id_from_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  gives it, and for `block_eval()`, a block's state with its class's
  class vector

- state:

  The block's state, a named list of its state args' values

- inputs:

  Upstream block ids by data input, as
  [`interpolate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/interpolate.md)
  takes them

- results:

  Upstream results by block id

- ...:

  For `evaluate_block()` and `block_eval()`, the parameters of a
  one-time evaluation

- expr:

  Block expression to evaluate in `env`

- env:

  Environment in which to evaluate `expr`

- data:

  Input data (a named list)

- result:

  A block's result

## Value

The evaluation `evaluate_block()` returns an object of class
`block_evaluation`, a list holding its `status`, `"ok"`, `"invalid"`,
`"waiting"` or `"error"`, the block expression as `expr`, the `result`,
its `summary`, the `reason` and the `conditions` raised, where what was
not reached is `NULL`. The reason is a string for an evaluation that is
`invalid` or `waiting`, and `NULL` otherwise. The result is what
`block_eval()` returns, while `result_summary()` returns a string and
`eval_env()` an environment.

## Details

A
[`blockr_invalid()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
that `expr` or a `block_eval()` method signals, or an unset arg that the
body of `expr` uses or interpolation fills in, makes R run nothing and
report the status `invalid`. A
[`blockr_waiting()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
that either signals makes R report `waiting`. A failed check in
`inputs`, or any other error, reports `error`, and a block that runs
reports `ok`. A check in `inputs` returns `NULL`, and any other value
fails it too. Every condition raised on the way is recorded with its
severity, its class, its message and the phase that raised it: `inputs`,
`expr`, which covers interpolation, `block_eval` or `result_summary`.
Warnings and messages are recorded rather than signaled. The error that
makes a block `invalid` or `waiting` is no condition of the evaluation.
Its message is the block's reason, which is part of the block's status,
as a ready block's summary is.

The `block_eval()` generic runs the block expression, `expr`, in `env`,
where each upstream block's result is bound to its id, dispatching on
the block's class, as `x` is the block's state with its class's class
vector, and gets in `...` the parameters of the one-time evaluation that
asked for the block, if any. Core's method evaluates the block
expression, and a package adds a method where its class runs otherwise,
deciding whether and how the block expression runs, never what it
computes. Each evaluation environment is created by `eval_env()`.

The `result_summary()` generic describes a result in a few words, such
as `<data.frame> [150 x 5]`, dispatching on the result's class, so that
a package describes its results wherever they appear, such as in a
block's header and in the cells of a table. Core's method names the
result's class in full, or its type for an object without a class, with
`<function>` for any function and `<tibble>` for a tibble. It adds the
result's dimensions, or the length of a vector. A method returns a
string, and any other value fails the summary, as an error does. The
block's status then stays `ok`, since the block ran, but its evaluation
holds no summary.

## Examples

``` r
head_block <- new_block_class(
  "head_block",
  inputs = "data",
  expr = function(n = 6L) bbquote(utils::head(.(data), n = .(n))),
  ui = js_module("head-block.js")
)

evaluate_block(head_block, list(n = 3L), list(data = "a"),
               list(a = datasets::iris))
#> <block_evaluation> ok
#> Block expression: utils::head(a, n = 3L)
#> Summary: <data.frame> [3 × 5]

evaluate_block(head_block, list(n = 3L, m = 2L), list(data = "a"),
               list(a = datasets::iris))
#> <block_evaluation> error
#> Conditions:
#>   error in expr: unused argument (m = base::quote(2))

result_summary(datasets::mtcars)
#> [1] "<data.frame> [32 × 11]"
```
