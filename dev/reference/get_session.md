# Shiny utilities

The function `get_session()` wraps
[`shiny::getDefaultReactiveDomain()`](https://rdrr.io/pkg/shiny/man/domains.html).

## Usage

``` r
get_session()
```

## Value

Either `NULL` or a shiny session object.
