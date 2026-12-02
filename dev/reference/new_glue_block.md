# Glue block

The glue block fills in a text template with values computed from its
data inputs, as
[`glue::glue()`](https://glue.tidyverse.org/reference/glue.html) does.
The block class `glue_block` defines it, and its constructor
`new_glue_block()` makes a block of the class (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).

## Usage

``` r
glue_block

new_glue_block(text = "", block_name = NULL, locked = NA)
```

## Arguments

- text:

  String evaluated using
  [`glue::glue()`](https://glue.tidyverse.org/reference/glue.html)

- block_name:

  Name of the block, which defaults to one made from the name of its
  class, such as "Head"

- locked:

  The block's lock, which fixes its state where the board lock is on:
  `TRUE` locks the block, `FALSE` leaves it open to readers, and `NA`,
  the default, follows the board lock, which then locks it (see
  [locked-board](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md))

## Value

The block class `glue_block` is an object of class `block_class`, and
its constructor `new_glue_block()` returns a block of that class.

## Details

Using [`glue::glue()`](https://glue.tidyverse.org/reference/glue.html),
this block allows evaluation of a text string in the context of datasets
to produce text as block result. The text refers to an input by the name
of its link's input, as in `"{nrow(data)} rows"`, so every link into the
block needs a name.

## Block class

The block is variadic, so it waits for one link before it runs. Its
block expression evaluates the text in an environment that binds every
input by the name of its link's input. A text cannot refer to an input
whose link has no name, so such an input makes the block fail. Its
results show as text, through
[`text_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_text_output.md).

## Examples

``` r
new_glue_block("{nrow(data)} rows")
#> <glue_block<block>>
#> Name: "Glue"
#> Indefinite arity
#> Block state:
#>  $ text: chr "{nrow(data)} rows"

evaluate_block(glue_block, list(text = "{nrow(data)} rows"),
               list(... = list(data = "a")), list(a = datasets::iris))
#> <block_evaluation> ok
#> Block expression: glue::glue("{nrow(data)} rows", .envir = list2env(list(data = a), parent = environment()))
#> Summary: <glue> [1]
```
