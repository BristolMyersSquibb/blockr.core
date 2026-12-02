# Progress of a request

A request's function reports how far it has come with
`report_progress()`, as a long export of a report does. R sends each
report to the client as a progress note, for the request that R is
running. The note holds the share of the work done, from 0 to 1, in
`value`, and what the function is doing in `message`. Either may be left
out. The request's reply follows its notes.

## Usage

``` r
report_progress(value = NULL, message = NULL)
```

## Arguments

- value:

  The share of the work done, a number from 0 to 1, or `NULL`

- message:

  What the request's function is doing, a string, or `NULL`

## Value

`TRUE` where R sent a note and `FALSE` otherwise, invisibly.

## Details

R sends a note only where the client named the capability `progress`, in
its `hello`. Outside a request, as where a test calls a request's
function itself, `report_progress()` sends nothing. So any code that a
request's function calls can report progress, as Shiny's
[`shiny::setProgress()`](https://rdrr.io/pkg/shiny/man/withProgress.html)
does, without being passed anything.

## Examples

``` r
export_report <- function(reads, format = "pptx") {
  report_progress(0.3, "Rendering the report")
  report_progress(0.8, "Converting to PowerPoint")
  format
}

# Outside a request, R sends nothing.
export_report(list())
#> [1] "pptx"
```
