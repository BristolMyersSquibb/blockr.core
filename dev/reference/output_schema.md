# Output classes in R

The package that defines an output class gives R what it needs of the
class through its methods of two generics, which it registers as it
registers any S3 method, so that S3 dispatch gives a subclass what its
class gives, unless it gives its own. R calls each method on an output
that it makes.

## Usage

``` r
output_schema(x, ...)

# S3 method for class 'block_output'
output_schema(x, ...)

output_requests(x, ...)

# S3 method for class 'block_output'
output_requests(x, ...)

read_json_schema(path, package = pkg_name(parent.frame()))

run_output_class_request(
  x,
  name,
  result,
  args = list(),
  options = list(),
  params = list(),
  file = NULL,
  renderer = NULL
)
```

## Arguments

- x:

  An output

- ...:

  Generic consistency

- path:

  The path of the file that holds a JSON Schema, relative to the
  package's `inst/`, or as given outside a package

- package:

  The package that ships the file (`NULL` outside a package)

- name:

  The name of the request

- result:

  The result that the output was made from

- args:

  Further arguments by name, which the renderer passes

- options:

  The board option values that the output was asked with, by package and
  then by board option ID

- params:

  The parameters that the output was asked with

- file:

  A file that the renderer sends, or `NULL`

- renderer:

  The renderer whose own request it is, made by
  [`new_renderer()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_renderer.md),
  or `NULL` for a request of the output class

## Value

The generic `output_schema()` returns a JSON Schema, as a list,
`output_requests()` a named list of functions, `read_json_schema()` the
JSON Schema that it reads, as a list, and `run_output_class_request()`
the request's answer.

## Details

The method of `output_schema()` returns the JSON Schema of the class's
outputs, by which R writes each output, as it writes a block's state by
the schema that the block class's UI ships, so that a vector of length
one stays an array where the schema has an array, and a data frame
becomes an array of its rows. The function `read_json_schema()` reads
one from a file that the package ships, relative to its `inst/`, as core
reads those that its build generates into `inst/outputs`. R sends no
output whose classes give no schema.

The method of `output_requests()` returns the class's requests, a named
list of functions that its renderers call through their host, for what
the output does not hold, such as a download of what they show. A
subclass that adds requests puts them before those of its class, which
[`NextMethod()`](https://rdrr.io/r/base/UseMethod.html) returns, so that
a request of its own takes the place of one of the same name. R keeps
the requests that the method returns for an output with the block's
result, and answers the requests of that output by them. So a method may
give requests by what the output holds, as a table's might give one that
counts the rows only where the output holds no `total`. A request's
function may capture the output, which R then keeps with the requests. R
fails to make an output whose method returns no named list of functions.
R calls a request's function with these arguments, each where the
function takes it:

- The result that the output was made from, in `result`.

- The board option values that the output was asked with, in `options`,
  by package and then by ID.

- The parameters that the output was asked with, in `params`.

- A file that the renderer sends, such as the bitmap of a chart, in
  `file`.

- Any other argument, from the `args` that the renderer passes.

A request may answer with a reply body, such as a file to download. The
client keeps a request's answers, as it keeps the output. No request of
an output class writes. The function `run_output_class_request()` runs a
request as R does, to test an output class, or the requests of a
renderer, without Shiny. It takes an output, on which it calls the
method of `output_requests()`, as R does on each output that it makes.

The renderer that draws the class's outputs comes from the output family
that makes them, which a deployment may replace (see
[`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md)).

## Examples

``` r
words_output <- new_output_family(
  function(result, ...) {
    new_block_output(list(words = as.character(result)), "words_output")
  },
  "words_output",
  renderer = new_renderer("words_output", js_module("words.js", NULL))
)

output_schema.words_output <- function(x, ...) {
  list(type = "object", properties = list(words = list(type = "array")))
}

output_requests.words_output <- function(x, ...) {
  list(count = function(result) length(result))
}

words <- words_output("hello")

output_schema(words)
#> $type
#> [1] "object"
#> 
#> $properties
#> $properties$words
#> $properties$words$type
#> [1] "array"
#> 
#> 
#> 
run_output_class_request(words, "count", result = c("hello", "world"))
#> Error in blockr_abort("Output class {class[1L]} has no request {name}.",     class = "output_class_request_unknown"): Output class words_output has no request count.
```
