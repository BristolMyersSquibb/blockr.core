# Block utilities

Several utilities for working (and manipulating) `block` objects are
exported and developers are encouraged to use these instead of relying
on object implementation to extract or modify attributes. If
functionality for working with blocks in lacking, please consider
opening an
[issue](https://github.com/BristolMyersSquibb/blockr.core/issues/new).

## Usage

``` r
block_name(x)

block_arity(x)
```

## Arguments

- x:

  An object inheriting from `"block"`

## Value

Return types vary among the set of exported utilities:

- `block_name()`: string valued block name,

- `block_arity()`: a scalar integer with `NA` in case of variadic
  behavior.

## Block name

Each block can have a name (by default constructed from the class
vector) intended for users to easily identify different blocks. No
uniqueness restrictions are in place and the block name can be retrieved
with `block_name()`.

## Block arity

The number of data inputs of a block is available as `block_arity()`,
which reads the inputs of the block's class. In case of variadic blocks
(i.e. blocks that take a variable number of inputs like for example a
block providing
[`base::rbind()`](https://rdrr.io/r/base/cbind.html)-like
functionality), `block_arity()` returns `NA`.

## Examples

``` r
blk <- new_dataset_block()
block_name(blk)
#> [1] "Dataset"

block_arity(new_dataset_block())
#> [1] 0
block_arity(new_merge_block())
#> [1] 2
block_arity(new_rbind_block())
#> [1] NA
```
