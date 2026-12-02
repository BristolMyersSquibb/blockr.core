# What a package lists for core

A package lists what it offers core in one object that it exports,
`._BLOCKR_MODULES_`: its block classes, its plugin classes, its board
options, the modules that it offers other packages' UIs and its output
families. R finds the packages that export it, the available packages,
without loading any: the installed packages whose `Meta/nsInfo.rds`
lists the object among their exports, and the loaded packages that
export it, among them those that
[`pkgload::load_all()`](https://pkgload.r-lib.org/reference/load_all.html)
loaded, which sit in no library. It checks no package's dependencies,
since only a blockr package exports the object. R reads an object only
from a loaded namespace, so it loads each available package as it reads
the package's object, as
[`available_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
and
[`available_plugins()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
do as an app starts.

## Usage

``` r
read_blocks_yml(pkg)
```

## Arguments

- pkg:

  The name of the package

## Value

The function `read_blocks_yml()` returns the block classes that the
package lists in its `inst/registry/blocks.yml`, a list by constructor,
which is empty where the package ships no such file.

## Details

The object is a list, or an environment that the package's `.onLoad()`
fills, of up to five parts, each a list or, for the output families, a
character vector:

- Its block classes, in `blocks`: each block constructor by name, with
  the registry metadata of the class that it makes, as the block
  registration roclet writes them into the package's
  `inst/registry/blocks.yml`, from which `read_blocks_yml()` reads them
  (see
  [`block_registration_roclet()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/block_roclet.md)).

- Its plugin classes, in `plugins`: each plugin constructor by name,
  with the `id` of the class of the plugins that it makes, the class's
  `name`, the human-readable form of its id, and the class's `module`
  (see
  [`new_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)).

- Its board options, in `options`: each board option by its ID within
  the package, with its `module` (see
  [`new_board_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)).
  An entry may give the version of the shape of the board option's
  value, in `version`, a whole number from 1, which is 1 where the entry
  gives none. The package raises it as it changes that shape, so that
  the client migrates the values that a JSON board holds of an older
  version. An entry may give the board option's own requests too, in
  `requests`, as a list of functions by name (see
  [request-types](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/request-types.md)).

- The modules that it offers other packages' UIs, in `modules`: each by
  a name, which identifies it within the package, as a block class's id
  does. The client reaches it by the package and that name, through
  `host.module()` and `CoreApi.module()`. Such a module may draw the
  menus of board actions, as core's own menu, `board_action_menu` of
  blockr.core, does. The client draws them with the module that the
  blockr option `board_action_menu` names by its package and its name,
  which is core's menu unless an app names another, as in
  `options(blockr.board_action_menu = list(package = "mykit", id = "menu"))`.
  An environment variable gives the option as JSON, as
  `BLOCKR_BOARD_ACTION_MENU='{"package": "mykit", "id": "menu"}'`. Its
  default export has the type `MenuModule` of `@blockr/core`, and
  `menuModuleTests()` of `@blockr/core/stubs` tests it.

- Its output families, in `families`: the name of each output family
  that it offers, which is the family's class, and under which its
  namespace binds the family (see
  [`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md)).
  An open family hands its results to every family that the available
  packages list there.

A module is given by its path in the package's `inst/`, as
[`js_module()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
takes it, so that `"js/dag.js"` is the file that the package installs as
`js/dag.js`. A plugin class's module has the class's `PluginClass`
without its id as its default export, and a board option's module the
board option's `Option` without its ID, each beside the major of core's
JS API that it was built against. The client registers a plugin class's
module under the package and the id of the class, and a board option's
under the package and the board option's ID, so that two packages may
each list a board option of one ID. The JSON Schema of the state of the
plugins of a plugin class, or of the value of a board option, sits
beside its module, as `dag.schema.json` beside `dag.js`, as a block
class's UI module ships the schema of the block's state beside it. R
writes the state of the plugins and the values of the board options of
the board that an app script builds by it, so that a value of length one
stays an array where a schema has one (see
[`blockr_ser()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_ser.md)).
It reads nothing else out of them.

A package may define the object in its code, as a list, or export an
empty environment and fill it from its `.onLoad()`, as core does. Core
reads its block classes there from its `inst/registry/blocks.yml`, with
`read_blocks_yml()`, as in this sketch of a package with a block class
and a plugin class:

    ._BLOCKR_MODULES_ <- new.env(parent = emptyenv())

    .onLoad <- function(libname, pkgname) {
      ._BLOCKR_MODULES_$blocks <- blockr.core::read_blocks_yml(pkgname)
      ._BLOCKR_MODULES_$plugins <- list(
        new_dag_plugin = list(
          id = "dag_plugin",
          name = "DAG",
          module = "js/dag.js"
        )
      )
    }

R checks no part against the constructors that it names, since a stale
part is a defect of the package's build, while a part that R cannot read
stops what reads it, with a classed error that names the package and
each fault.

R tells the client, in its reply to `hello`, where it serves the module
of the class of each plugin that the app runs, of each board option that
an available package lists and of each module that an available package
offers others, as
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
read them as it built the app, with the versions of the packages they
come from. It names where it serves a renderer's module in each output
that the renderer draws (see
[`new_renderer()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_renderer.md)).
It serves a module, and the stylesheet beside it, under the package's
name, at the module's path in the package, with a hash of the file's
content in the URL, so that no browser runs a changed file from its
cache. It serves the other files in the module's directory as well, each
at its path, so that a module or its stylesheet can import a file beside
it. Such a file has no hash in its URL, so the package names it with a
hash of its content, as blockr.core names the bundle that holds React
`vendor-<hash>.js`. It serves nothing else of the package.

R reads the output families that the available packages list as
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
builds the app, as it reads their board options. It gets each family
from the namespace of the package that lists it, by the name that the
package lists. It names their board options and renderers in the entry
of each block class whose family is open, in the block registry (see
[`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md)).
Two packages that list a family of one class stop the app, naming both,
since R tells families apart by their class.

## Examples

``` r
names(read_blocks_yml("blockr.core"))
#>  [1] "new_dataset_block"     "new_static_block"      "new_filebrowser_block"
#>  [4] "new_upload_block"      "new_csv_block"         "new_scatter_block"    
#>  [7] "new_glue_block"        "new_fixed_block"       "new_head_block"       
#> [10] "new_merge_block"       "new_rbind_block"       "new_subset_block"     
```
