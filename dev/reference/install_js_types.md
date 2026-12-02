# Install the types that a package's client is written against

A package whose client is written in TypeScript, or in JS that `tsc`
checks, type-checks, lints, tests and builds it against the types that
core ships in `system.file("types", package = "blockr.core")`, which it
resolves as `@blockr/core`. Calling `install_js_types()` installs them
into the package's `node_modules`, with the types of every other package
it depends on, directly or not, that ships a `types` directory with a
`package.json`. It follows the Depends and Imports of the package's
`DESCRIPTION`, and those of the installed packages they name.

## Usage

``` r
install_js_types(path = ".")
```

## Arguments

- path:

  The package's directory, which holds its `DESCRIPTION` and its
  `package.json`

## Value

The directories of the types it installed, named by their packages,
invisibly.

## Details

It installs all of them with one call of
`npm install --no-save --install-links --ignore-scripts`, since each
such call removes what the call before it installed. The flag
`--install-links` installs a copy rather than a link into the R library,
so that TypeScript and Vitest find React in the package's
`node_modules`, where npm installs it as the peer of `@blockr/core`. The
flag `--ignore-scripts` keeps npm from running the install scripts of
what it adds: the types, and the packages that the types depend on. No
lockfile of the package pins those packages, so each call resolves them
to the newest versions that their ranges allow.

A copy does not follow an update of the R package it comes from, and npm
removes it at its next install. So a package installs the types before
each script that reads them, through the `pre` scripts that npm runs
before the script of the same name:

    "scripts": {
      "pretypecheck": "Rscript -e 'blockr.core::install_js_types()'",
      "prelint": "Rscript -e 'blockr.core::install_js_types()'",
      "pretest": "Rscript -e 'blockr.core::install_js_types()'",
      "prebuild": "Rscript -e 'blockr.core::install_js_types()'"
    }

Before it calls npm, each call of `install_js_types()` removes from
`node_modules` the copies that an earlier call made. Otherwise npm would
keep the old copies, even after an update of the R packages they came
from.

## Examples

``` r
if (FALSE) { # \dontrun{
# From the directory of a package that imports blockr.core
install_js_types()
} # }
```
