# Block registration roclet

A custom roxygen2 roclet that turns block registration metadata,
declared as tags on block constructors, into a YAML registry
(`inst/registry/blocks.yml`) that the package's `.onLoad()` reads into
the `blocks` of its `._BLOCKR_MODULES_` with
[`read_blocks_yml()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/read_blocks_yml.md),
from which
[`available_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
lists the package's classes, as
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
starts an app (see
[`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)).
Each entry gives the id of the class that its constructor makes, which
the roclet reads off the loaded package, since nothing ties a class's id
to its constructor's name (see
[`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)).
It runs alongside the standard roclets during
[`roxygen2::roxygenise()`](https://roxygen2.r-lib.org/reference/roxygenize.html)
(or `devtools::document()`) for any package that lists
`blockr.core::block_registration_roclet` in the `Roxygen` field of its
`DESCRIPTION`.

## Usage

``` r
block_registration_roclet()
```

## Value

`block_registration_roclet()` returns a roclet object.

## Tags

Placed in the roxygen block above a block constructor:

- `@block <name>`:

  Human-readable block name. Required: its presence is what marks a
  constructor for registration.

- `@blockDescr <text>`:

  Short block description. Required.

- `@blockCategory <category>`:

  One of the
  [`suggested_categories()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md).
  Required.

- `@blockIcon <icon>`:

  Bootstrap icon name. Optional, defaulting to the category icon (see
  [`default_icon()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)).

- `@blockGuidance <text>`:

  Model-facing construction guidance – do and don't rules, enumerations,
  pitfalls. Optional.

- `@blockKeywords <terms>`:

  Comma-separated search terms for block discovery; a term may contain
  spaces. Optional.

- `@blockLink <url>`:

  URL of the block's help or documentation page. Optional; when omitted
  it is derived from the package's pkgdown `url` (`_pkgdown.yml` or
  `DESCRIPTION`) and the documented topic, as
  `<url>/reference/<topic>.html`.

- `@blockCtor <name>`:

  Constructor name override. Optional: the documented object otherwise
  supplies the name.

No tag describes a state arg. The schema of the block's state, which the
class's UI module ships, gives each state arg's type and description
(see
[`vignette("create-block")`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/create-block.md)).

## The file

The roclet writes `inst/registry/blocks.yml` as a mapping of each block
constructor, by name, to the registry metadata of the class that it
makes: the class's `id`, `name`, `description` and `category`, each a
string, and, where the tags give them, its `icon`, `link` and
`guidance`, each a string, and its `keywords`, a list of strings. A
package that writes the file by hand, or lists its block classes in its
`._BLOCKR_MODULES_` without one, gives the same fields. R reads the
listing as
[`available_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
lists the package's classes and as
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
registers them, and stops on an entry that lacks one of the first four
or gives it as anything but a string, with each such fault, while it
checks the others as
[`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
does.
