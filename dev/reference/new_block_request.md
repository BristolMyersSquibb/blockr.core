# Block class requests

A request is a function that a block class's UI calls through its host
for whatever it needs from R, such as the maximum of a numeric input,
which never enters the block's state. A class names its requests in its
`requests` property (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)),
each a function or an object made by `new_block_request()`, which says
what else R and the client need to know about it, and
`run_block_request()` runs one with its arguments bound by name: an
input to the result of the upstream block that feeds it, a variadic
block's `...` to its inputs in link order, named by their links' inputs,
a state arg to the value `args` holds for it, which is left missing
where `args` holds none, and any other argument to a parameter that
`args` holds, where its default applies otherwise.

## Usage

``` r
new_block_request(
  fun,
  options = NULL,
  volatile = FALSE,
  action = FALSE,
  file = NULL
)

run_block_request(
  x,
  name,
  inputs = list(),
  args = list(),
  options = list(),
  file = NULL
)
```

## Arguments

- fun:

  The request's function

- options:

  For `new_block_request()`, the constructor of the board option the
  request reads, or a list of constructors named by the arguments that
  take their values, and for `run_block_request()`, the values of the
  board options it reads, by package and then by ID, as
  `list(blockr.core = list(n_rows = 5L))`

- volatile, action:

  Whether the request is volatile or an action

- file:

  For `new_block_request()`, the name of the argument of `fun` that
  takes a file that the client sends, or `NULL` for a request that takes
  none, and for `run_block_request()`, that file, as a list of its
  `datapath`, `name`, `type` and `size`, or `NULL`

- x:

  A block class, or the registry id of one that the block registry
  holds, as
  [`registry_id_from_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  gives it

- name:

  The name of the request

- inputs:

  Upstream results by data input

- args:

  Values of the state args and parameters by name

## Value

An object of class `block_request` for `new_block_request()`, and the
answer of the request for `run_block_request()`.

## Details

A request reads board options only where `new_block_request()` names
them, by their constructors. Given one constructor, the request takes
the board option's value in its argument `options`, and given a named
list of them, it takes each value in the argument of that name. A value
comes whole, whatever its shape, a single value, several, `NULL` or a
list. The client sends exactly the values of the board options a request
reads, by the package of each and then by its ID, as a board holds them,
and keeps its answers by them, so that a board option it does not read
changes none of them, and an argument whose board option the client
sends no value for is left missing.

A request's answer is kept by the client, but for a `volatile` request,
which goes to R every time and suits a cheap lookup outside the board,
such as a directory listing, and for an `action`, which acts rather than
reads, such as an upload. R runs an action once per call, and it may
write.

A request takes a file that the client sends, such as the file that a
user picked for an upload, only where `new_block_request()` names the
argument that takes it, in `file`. That argument may have any name. It
gets a list of the path of the temporary file that R wrote the bytes to,
in `datapath`, and the file's `name`, `type` and `size`, as
[`shiny::fileInput()`](https://rdrr.io/pkg/shiny/man/fileInput.html)
gives a file. The client passes no value of its own for that argument,
and sends no file with a request that names none.

## Examples

``` r
dir_block <- new_block_class(
  "dir_block",
  expr = function(path = character()) bbquote(readLines(.(path))),
  ui = js_module("dir-block.js"),
  requests = list(
    files = new_block_request(
      function(dir = ".", pattern = "") list.files(dir, pattern),
      volatile = TRUE
    ),
    preview = new_block_request(
      function(path, options) readLines(path, options),
      options = new_n_rows_option
    ),
    head = new_block_request(
      function(path, rows) readLines(path, rows),
      options = list(rows = new_n_rows_option)
    ),
    count = new_block_request(
      function(upload) length(readLines(upload$datapath)),
      file = "upload"
    )
  )
)

dir_block$requests$head
#> <block_request>
#> Arguments: "path" and "rows" (board option)
dir_block$requests$count
#> <block_request>
#> Arguments: "upload" (file)

pkg <- system.file(package = "blockr.core")
rows <- list(blockr.core = list(n_rows = 3L))

run_block_request(dir_block, "files", args = list(dir = pkg))
#>  [1] "DESCRIPTION" "INDEX"       "Meta"        "NAMESPACE"   "NEWS.md"    
#>  [6] "R"           "README.md"   "SHA256"      "WORDLIST"    "board"      
#> [11] "help"        "html"        "ids"         "js"          "outputs"    
#> [16] "protocol"    "registry"    "types"      
run_block_request(dir_block, "preview",
                  args = list(path = file.path(pkg, "DESCRIPTION")),
                  options = rows)
#> [1] "Package: blockr.core"                                                  
#> [2] "Title: Graphical Web-Framework for Data Manipulation and Visualization"
#> [3] "Version: 0.2.0"                                                        
run_block_request(dir_block, "head",
                  args = list(path = file.path(pkg, "DESCRIPTION")),
                  options = rows)
#> [1] "Package: blockr.core"                                                  
#> [2] "Title: Graphical Web-Framework for Data Manipulation and Visualization"
#> [3] "Version: 0.2.0"                                                        
run_block_request(dir_block, "count",
                  file = list(datapath = file.path(pkg, "DESCRIPTION"),
                              name = "DESCRIPTION"))
#> [1] 75
```
