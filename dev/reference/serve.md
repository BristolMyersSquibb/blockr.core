# Serve a board or a block

The generic `serve()` starts an app, as an app script does at its top
level. Its methods take a board, the path of a JSON board, or a single
block, and return a Shiny app. The app's page holds core's client, which
draws the board with the app's frontend. The app's server function hands
what the client sends to the evaluator of the session, which evaluates
the blocks.

## Usage

``` r
serve(x, ...)

# S3 method for class 'board'
serve(
  x,
  ...,
  blocks = available_blocks(),
  plugins = available_plugins(),
  theme = blockr_option("theme", blockr.ui::new_blockr_theme())
)

# S3 method for class 'character'
serve(
  x,
  ...,
  blocks = available_blocks(),
  plugins = available_plugins(),
  theme = blockr_option("theme", blockr.ui::new_blockr_theme())
)

# S3 method for class 'block'
serve(
  x,
  ...,
  data = list(),
  theme = blockr_option("theme", blockr.ui::new_blockr_theme())
)
```

## Arguments

- x:

  A board, the path of a JSON board, or a block

- ...:

  For a board or the path of a JSON board, the arguments of the app's
  frontend, which R hands to the method of
  [`frontend_args()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  for the frontend's class. For a block, its data where `data` is empty.
  R ignores it otherwise, with a warning.

- blocks:

  The block classes that the app offers, as rows with the class's
  package in `package` and its id in `id`, such as those of
  [`available_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md),
  or as the path of a YAML file that lists them

- plugins:

  The plugins that the app runs, as rows with the package of each
  plugin's class in `package` and the class's id in `id`, such as those
  of
  [`available_plugins()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)

- theme:

  The app's theme, as
  [`blockr.ui::new_blockr_theme()`](https://bristolmyerssquibb.github.io/blockr.ui/reference/new_blockr_theme.html)
  makes it

- data:

  The block's data, a list by input

## Value

A Shiny app, as
[`shiny::shinyApp()`](https://rdrr.io/pkg/shiny/man/shinyApp.html)
returns it.

## Details

An app offers every block class of its block registry. The methods for a
board and for a path take those of packages in `blocks`, which defaults
to every block class of every available package, as
[`available_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
gives them. A script narrows them with plain R, as
`subset(available_blocks(), package != "blockr.ggplot")` offers every
class but those of blockr.ggplot, or gives the path of a YAML file that
lists them (see
[`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)).
As `serve()` is called, R loads the packages of these classes and builds
the app's own block registry from them, from the classes that the app
script defined and registered itself (see
[`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md))
and from the board (below). The app's sessions read that registry alone,
so a later `serve()` or
[`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
changes no app that `serve()` built before. A class that no available
package lists stops the app, naming it.

Which plugins run is the app's choice, never a board's. The methods for
a board and for a path take the app's plugins in `plugins`, which run on
every board that the app opens, the opening board among them, each with
the state that the board holds for it. They default to every plugin
class that an available package lists, as
[`available_plugins()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
gives them. A script narrows them with plain R, as
`subset(available_plugins(), package != "blockr.session")` runs every
plugin but those of blockr.session. Core's basic frontend runs only
where no other row is a frontend, and core's storage plugin only where
no other row is a storage plugin (see
[`new_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)).
A row that names a class that no available package lists stops the app,
naming it, and so do rows that name one class twice, or that then hold
no frontend, two frontends or two storage plugins. A board that the
script builds gives only the state of its plugins, and a board with a
plugin of a class that the app does not run stops the app too, naming
the class. A block that `serve()` serves alone runs no plugin.

The methods for a board and for a path hand every argument in `...` to
the app's frontend, as the dock takes the items of its bar in `navbar`.
As `serve()` is called, R hands them to the method of
[`frontend_args()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
for the class of the app's frontend. The method refuses each argument
that the frontend does not know, naming the frontend. Core's basic
frontend knows none, so an app that runs it and passes `navbar` fails as
`serve()` is called. R sends what the method returns in its reply to
`hello`, so that every board that the app opens gets the same.

An app gives the page a theme of its own in `theme`, as
[`blockr.ui::new_blockr_theme()`](https://bristolmyerssquibb.github.io/blockr.ui/reference/new_blockr_theme.html)
makes it. A theme sets values of the theme variables, in light mode and
in dark mode. Each method takes the app's theme, so that a block that
`serve()` serves alone draws in it too. The argument defaults to the
blockr option `theme`. Where nothing sets that option, it falls back on
a theme with no values. A site-wide R profile can set the option for
every app that runs on its installation of R, and an app's script
overrides it. Only an R option sets it, as
`options(blockr.theme = theme)` does. An environment variable gives a
string, which is no theme. Each method refuses a `theme` that is not a
theme, naming what it got.

The frontend gives the values that it wants its own as a theme too. The
methods for a board and for a path call the method of
[`frontend_theme()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
for the class of the app's frontend as `serve()` is called, and a method
that returns anything but a theme stops the app, naming the frontend. R
writes the rules of the frontend's theme and then those of the app's
theme into the page's head, after the stylesheet of blockr.ui. So the
page draws in them from the first paint, its loading note included. A
value of the app's theme wins over the frontend's, and both win over the
defaults of blockr.ui. A theme with no values writes no rules. For each
font of the two themes, R serves the font's file and writes the font's
face with `@font-face`. R also names the file in the page's head, so
that the browser fetches it as the page loads. Until the file has
loaded, the text draws in the next face of the stack. A font that gives
no family or no file stops the app, and so does a font whose file does
not exist.

For a board, R writes the board's JSON once, as `serve()` is called, and
sends it to the client as each session starts. So a board that R cannot
write as JSON fails as the script runs (see
[`blockr_ser()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_ser.md)).
Before it writes the board, R registers each class of the board's blocks
that the app's block registry lacks, from the class's registration (see
[`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)):
from the block registry of the process where that holds the class, and
from the listing of the class's package otherwise. So every block on the
served board runs, with the name and the other metadata that its class's
registration gives, and so does a block that `serve()` serves alone. The
app offers these classes too, so that a user can add a block of any
class that the board shows. A board with a block of a class that nothing
registers fails, naming the block and the class. So a script registers a
class that it defines itself with
[`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
before it serves a board with a block of the class. A class from a
package keeps its package in its registry id, so that a board saved from
the app opens in an app that offers the package. A class from outside a
package, whose registry id has no package, replaces another class that
the script registered under that registry id, and keeps the metadata
that the script registered. So a script that redefines a class after it
registered it runs the new definition. A board with blocks of two such
classes of one id fails, since the client and the evaluator know a
block's class by its registry id alone. For the path of a JSON board, R
reads only the file's format, and sends the file's text as it is, for
the client to open. It loads no package for the file. The board's ID,
the state of its plugins and its board options come from the board (see
[`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)),
and the client reads the query of the page's URL itself. Where the board
lock and the load lock are both on, R reads the board's blocks and links
once, as `serve()` is called, and holds every evaluation to them.

A single block is served alone, with fixed data and no board around it,
so that its developer can try it out. Its block registry holds the
block's class alone, which R registers from the class's registration, as
for a board. The page shows the block in a card of its own: its name,
its UI, its output and a line of its status. R keeps the data for the
process, and binds each entry to the block's input of that name. For a
variadic block, an entry whose name is none of the block's inputs goes
into the block's `...`, under that name. So each entry needs a name, as
in `serve(new_rbind_block(), a = iris, b = mtcars)`.

Like its block registry and its plugins, the app holds the board options
that the available packages list, and the modules that they offer each
other, as `serve()` read them (see
[`read_blocks_yml()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/read_blocks_yml.md)).
So the replies to `hello` name the same ones wherever the app runs,
including in another R process, as when a script hands the app to
[`callr::r_bg()`](https://callr.r-lib.org/reference/r_bg.html), or
shinytest2 runs it. The app stops where one of its components reads a
board option that no available package lists, and the error names the
component and the board option. Those components are the UI module of
each block class in the app's block registry, the class's requests and
the output families that make its outputs, and each plugin that the app
runs.

The blockr option `renderers` names the renderers that draw the outputs
of output families, each under the class of a family (see
[`new_renderer()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_renderer.md)).
The app's output families are those that the available packages list and
those that the block classes in its block registry reach. R ignores a
key of the option that names no output family of the app that gives a
renderer, such as the typo `tabel_output`. As `serve()` is called, R
warns of each such key, naming it. The app still serves, and draws with
the renderers that it would draw with anyway.

## End-to-end tests

In Shiny's test mode, as the package shinytest2 starts an app, the app
gives end-to-end tests what they check. R exports `result` through
[`shiny::exportTestValues()`](https://rdrr.io/pkg/shiny/man/exportTestValues.html),
which a test reads with `AppDriver$get_values(export = TRUE)`. For a
board, `result` holds the latest result of each block, by block ID. For
a block that `serve()` serves alone, `result` is the block's result. R
holds no result of a block whose latest evaluation failed, so `result`
leaves that block out. The client holds the board and each block's
status. It also holds three parts of what a frontend offers other
plugins: which block has focus, which blocks and plugins are on screen,
and the notifications. So the page puts the object `blockrTest` on
`window`, which a test reads with `AppDriver$get_js()`. Its function
`board()` gives a copy of the board that the client holds, and its
function `statuses()` gives each block's status by block ID, as in
`app$get_js("blockrTest.statuses()")`. Its function `focus()` gives the
ID of the block that has focus, or `null` where none has. Its function
`onScreen()` gives the IDs of the blocks on screen, in `blocks`, and the
plugins on screen, each by the package and the id of its class, in
`plugins`, or `null` until the frontend sets them. Its function
`notifications()` gives the notifications that hold, in the order they
came. Its function `show()` has the frontend show a block or a plugin,
as a plugin asks it to, as in
`app$get_js("blockrTest.show({ block: 'a' })")`. Showing takes no undo
step, and under core's basic frontend it changes nothing on the board.
Another frontend may change the state that the board holds for it, as
the dock does where it brings a panel forward.

## Examples

``` r
if (interactive()) {
  serve(
    new_board(
      blocks = c(
        a = new_dataset_block("BOD"),
        b = new_dataset_block("ChickWeight"),
        c = new_merge_block("Time")
      ),
      links = c(
        ac = new_link("a", "c", "x"),
        bc = new_link("b", "c", "y")
      )
    )
  )

  serve(
    new_merge_block("Time"),
    data = list(x = datasets::BOD, y = datasets::ChickWeight)
  )
}
```
