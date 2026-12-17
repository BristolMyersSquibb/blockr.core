# Changelog

## blockr.core 0.2.0

- R no longer runs a board. The board and block servers are gone, with
  `board_server()`, `block_server()`, the plugins and the `callbacks`
  through which a frontend hooked into the board server, and so are the
  generics that draw UI, such as `board_ui()`, `block_ui()`,
  `block_output()`, `blockr_app_ui()` and `blockr_app_server()`, the
  tabular display, the Shiny UIs and servers of board options and the
  `thematic`, `page_size`, `filter_rows` and `llm_model` board options.
  Since nothing changes a board in R, the setters and modifiers of board
  objects, such as `board_blocks<-()` and `modify_board_links()`, are
  gone as well, as are the board loaders, the methods of
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  and the test helpers on a mock Shiny session. The constructors and
  accessors of board objects, `new_block()`,
  [`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md),
  the block registry, serialization and
  [`export_code()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/export_code.md)
  stay
  ([\#418](https://github.com/BristolMyersSquibb/blockr.core/issues/418)).

- Boards have an ID and a name, which
  [`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)
  takes as `id` and `name` and
  [`board_id()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  and
  [`board_name()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  read. The ID takes the place of the one
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  took until now, and the name that of the `board_name` board option,
  which is gone with `new_board_name_option()`. Where a script leaves
  out the ID of a board, a block, a link or a stack,
  [`rand_names()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/rand_names.md)
  draws it, and a board without a name is named after its ID, as
  `"Calm heron"` for `calm_heron`. An ID, a board’s, a block’s, a link’s
  or a stack’s, is a string that is neither empty nor made of digits
  alone, and the constructors refuse any other, naming it
  ([\#427](https://github.com/BristolMyersSquibb/blockr.core/issues/427),
  [\#429](https://github.com/BristolMyersSquibb/blockr.core/issues/429)).

- The IDs that
  [`rand_names()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/rand_names.md)
  draws take the shapes in which the client mints them, so that an ID
  looks the same whichever side drew it. The blockr option `rand_id`, or
  the argument of that name, names the shape, where the option took a
  function before: `adjective_animal`, the default, as `calm_heron`,
  `adjective_adjective_animal`, `letters_6`, `letters_8` or
  `letters_12`, `bytes_4` or `bytes_8`, as random bytes in hex, or
  `uuid`. The words are familiar ones of at most six letters, picked
  from those of the ids package, which blockr.core ships in `inst/ids`.
  Where every draw is taken,
  [`rand_names()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/rand_names.md)
  counts the ID up, as `calm_heron_2`, where it failed before. The
  `id_fun` argument and `sample_letters()` go, and the ids package is no
  longer suggested
  ([\#429](https://github.com/BristolMyersSquibb/blockr.core/issues/429)).

- A block class is a value made by
  [`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md),
  holding what every block of the class shares: its data inputs, the
  `expr` from whose result interpolation makes the block expression, the
  UI module
  [`js_module()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  names, its requests, which name the board options they read, and the
  output family of its outputs. The constructor that app scripts call is
  made from it by
  [`block_constructor()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  and keeps as a block’s state what the checks in `expr` leave. The
  [`interpolate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/interpolate.md)
  generic turns what `expr` returns into the block expression,
  [`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
  returns a `bquoted_expr`, whose placeholders it fills in with the
  upstream ids, and
  [`evaluate_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
  evaluates a block from its class, state and upstream results through
  [`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md).
  A state reads `invalid` where `expr` signals
  [`blockr_invalid()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
  or uses an unset arg, and `waiting` where it signals
  [`blockr_waiting()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md).
  R reports why as the block’s reason, which is no condition. With them
  come
  [`result_summary()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md),
  [`new_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)
  and
  [`run_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md),
  and
  [`expect_block_fixture()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/expect_block_fixture.md),
  which tests a class without Shiny
  ([\#421](https://github.com/BristolMyersSquibb/blockr.core/issues/421)).

- Coverage counts the functions of a block class through covr’s full
  traversal, which `Config/covr/full_traversal: true` turns on. The
  `trace_block_classes()` export and its calls in `.onLoad()` are gone
  ([\#726](https://github.com/BristolMyersSquibb/blockr.core/issues/726)).

- Registration reads a block class from its constructor and builds no
  block. It keeps one entry per class under the registry id
  `{pkg}-{name}`, holding what R needs to evaluate a block and resolve
  its requests, and drops the `classes` argument of
  [`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md).
  Core’s built-in blocks, still made by `new_block()`, are not
  registered until they are block classes too. Gone are
  `external_ctrl_vars()`, `has_external_ctrl()`, `block_inputs()`,
  `block_metadata()`, the `block_meta_*()` accessors and
  `registry_metadata()`, the `expr_type`, `external_ctrl` and
  `block_metadata` arguments of `new_block()`, and the `*` by which
  [`str_value()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/str_value.md)
  flagged externally controlled args, while
  [`export_code()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/export_code.md)
  assigns each block expression to its block id in the order it is
  given, needing no board
  ([\#421](https://github.com/BristolMyersSquibb/blockr.core/issues/421)).

- Outputs show a block’s result in the client. The output family that a
  block class names in `output`, a generic that
  [`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md)
  gives a class of its own, makes an output from a result, of whatever
  data model, and R sends the output as JSON, so nothing assumes a
  table. A family holds the constructors of the board options that it
  reads, as `table_output` holds `new_n_rows_option`, and the renderer
  that draws its outputs, and R reads both from the family as its
  package defines it now, so that a block class built against an older
  version of that package reads the current ones. A family that hands
  its results to other families, as a wrapper does, names them in
  `families`, reads their board options too, and has each of its outputs
  drawn by the renderer of the family whose class the output has, and
  [`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md)
  refuses a class that another family has. A family that takes results
  of any class, as a code block’s does, is open: it gives
  `families = TRUE`, and hands its results to every family that the
  available packages list, with their board options and renderers. The
  class vector of an output ends in `block_output`, and
  [`new_block_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_output.md)
  makes one. An output may hold one binary body, which
  [`new_reply_body()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_output.md)
  makes from a raw vector or a file. The package that defines an output
  class gives what R needs of it through its methods of two generics, so
  that a subclass has what its class has unless it gives its own:
  [`output_schema()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)
  gives the JSON Schema that R writes the outputs by, which
  [`read_json_schema()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)
  reads from a file that the package ships, and
  [`output_requests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)
  the requests that the class’s renderers call. R calls
  [`output_requests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)
  on each output that it makes and keeps the requests with the block’s
  result, so a class may give an output’s requests by what the output
  holds. The function
  [`run_output_class_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)
  runs such a request as R does
  ([\#422](https://github.com/BristolMyersSquibb/blockr.core/issues/422),
  [\#440](https://github.com/BristolMyersSquibb/blockr.core/issues/440),
  [\#465](https://github.com/BristolMyersSquibb/blockr.core/issues/465),
  [\#685](https://github.com/BristolMyersSquibb/blockr.core/issues/685),
  [\#707](https://github.com/BristolMyersSquibb/blockr.core/issues/707),
  [\#712](https://github.com/BristolMyersSquibb/blockr.core/issues/712)).

- Core defines three output classes. A table output holds one page of
  rows and the total row count, which may be unknown, as for a lazy
  table, with the page it shows and how many rows a page holds, by which
  a renderer draws its pager. Its family
  [`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md)
  pages a data frame by the board option `n_rows` and sorts it by the
  renderer’s parameters. A text output holds what
  [`base::print()`](https://rdrr.io/r/base/print.html) shows, and
  [`text_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_text_output.md)
  shows the results of a block class without an `output`. A plot output
  holds a PNG, which
  [`plot_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plot_output.md)
  draws at the size and in the colors that the client gives. A block
  class that draws a base plot captures it with
  [`capture_plot()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plot_output.md)
  in its
  [`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
  method, so that a change of theme draws the plot again without
  evaluating the block
  ([\#422](https://github.com/BristolMyersSquibb/blockr.core/issues/422)).

- A package lists what it offers core in one object that it exports,
  `._BLOCKR_MODULES_`, a list or an environment that its `.onLoad()`
  fills: its block classes, its plugin classes and its board options,
  each with its module, the modules that it offers other packages’ UIs,
  each under the ID `{pkg}-{name}`, and its output families, by the name
  of each, which is the family’s class. The new
  [`read_blocks_yml()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/read_blocks_yml.md)
  reads a package’s block classes from its `inst/registry/blocks.yml`,
  from which core’s own `.onLoad()` fills core’s object. R finds the
  available packages by that export, from the `Meta/nsInfo.rds` of each
  installed package, which it reads without loading the package, and
  among the loaded packages, those that
  [`pkgload::load_all()`](https://pkgload.r-lib.org/reference/load_all.html)
  loaded included, and loads each as it reads its object. A plugin
  class’s module has the class without its id as its default export, as
  a board option’s module has the board option, and the schema of a
  class’s state or of a board option’s value sits beside the module. A
  board option’s `default` that is a function gets `CoreApi`, as
  `n_rows` reads its blockr option through it. Core lists its basic
  frontend, its storage plugin and its Edit board plugin, its board
  options `n_rows` and `dark_mode`, its inputs for modules written
  without React, which it offers as `blockr.core-controls`, and its
  output families `table_output`, `text_output` and `plot_output`. R
  reads the output families that the available packages list as
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  builds the app, and two packages that list a family of one class stop
  the app. The startup modules go, with `register_startup_module()`,
  `register_module()` and the order of packages by their NAMESPACE
  ([\#424](https://github.com/BristolMyersSquibb/blockr.core/issues/424),
  [\#504](https://github.com/BristolMyersSquibb/blockr.core/issues/504),
  [\#560](https://github.com/BristolMyersSquibb/blockr.core/issues/560),
  [\#712](https://github.com/BristolMyersSquibb/blockr.core/issues/712)).

- A renderer, which
  [`new_renderer()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_renderer.md)
  makes, is a module that draws the outputs of an output family, under
  the ID `{pkg}-{name}`. An output family holds the renderer that draws
  its outputs, as core’s hold `blockr.core-table_output`,
  `blockr.core-text_output` and `blockr.core-plot_output`, and R sends
  it in each output, with where it serves the renderer’s module. R also
  names the renderers of a block class’s outputs in its entry, so that
  the client loads them, and adds the board options that they name to
  the board, before it asks for a block’s first output. A renderer names
  no board options of its own: the output family names those of its
  outputs, which every renderer of them reads. Another package offers a
  renderer through a function that makes it, and an app draws with it by
  naming it in the blockr option `renderers`, under the family’s class,
  which R reads before the family’s own renderer, so loading a package
  changes nothing and no package takes the app’s choice away. Such a
  renderer may bring requests of its own, which
  [`run_output_class_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)
  runs when given the renderer. R ignores a key of the option that names
  no output family of the app that gives a renderer, such as the typo
  `tabel_output`. As
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  is called, R warns of each such key, naming it
  ([\#425](https://github.com/BristolMyersSquibb/blockr.core/issues/425),
  [\#440](https://github.com/BristolMyersSquibb/blockr.core/issues/440),
  [\#465](https://github.com/BristolMyersSquibb/blockr.core/issues/465),
  [\#664](https://github.com/BristolMyersSquibb/blockr.core/issues/664),
  [\#880](https://github.com/BristolMyersSquibb/blockr.core/issues/880)).

- R builds what it tells the client about the packages it has loaded, in
  its reply to `hello`, without building a block. That is each block
  class’s entry in the block registry, with the metadata that
  registration gives, `link` as `url`, its inputs, the schema of its
  state, the state a new block starts with and its requests. Beside the
  entries come the versions of the packages, the modules that the
  available packages offer each other, the app’s plugins, each with its
  class’s name and version and where R serves its class’s module, the
  board options that the available packages list, each with its package,
  its module and the version of its shape, and the renderers that the
  app names for board options
  ([\#560](https://github.com/BristolMyersSquibb/blockr.core/issues/560)).
  R serves each module and stylesheet at a URL that holds a hash of the
  file’s content, so that no browser runs a changed file from its cache.
  It serves a package’s files under the package’s name, with the other
  files in a module’s directory, so that a module or its stylesheet can
  import a file beside it. It serves the module of a block class from
  outside a package at a URL of its own, read from the path given, and
  nothing beside it. Registration refuses a class whose starting state
  is not a plain value
  ([\#426](https://github.com/BristolMyersSquibb/blockr.core/issues/426),
  [\#465](https://github.com/BristolMyersSquibb/blockr.core/issues/465),
  [\#504](https://github.com/BristolMyersSquibb/blockr.core/issues/504),
  [\#558](https://github.com/BristolMyersSquibb/blockr.core/issues/558),
  [\#634](https://github.com/BristolMyersSquibb/blockr.core/issues/634)).

- Like its block registry and its plugins, an app holds the board
  options that the available packages list, and the modules that they
  offer each other, as
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  read them as it built the app. So the replies to `hello` name the same
  ones wherever the app runs, in another R process too, as when a script
  hands the app to
  [`callr::r_bg()`](https://callr.r-lib.org/reference/r_bg.html), or
  shinytest2 runs it, and a package that is installed or loaded after
  the app starts reaches none of them. The app holds the requests of
  each board option and of each of its plugins as well, which
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  gets from the methods of `board_option_requests()` and
  [`plugin_requests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/request-types.md).
  R answers such a request with the function that the app holds, so that
  it loads no package and reads no package’s listing for it, and refuses
  a request of a plugin class that the app does not run
  ([\#671](https://github.com/BristolMyersSquibb/blockr.core/issues/671)).

- R writes the board that an app script builds with
  [`blockr_ser()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_ser.md)
  as a JSON board, the format in which the client saves a board. A JSON
  board holds the board, with its ID and name, its blocks, links and
  stacks by ID, the state of its plugins by the IDs of their classes,
  for each plugin whose constructor gives it any, and the values of the
  board options the script gives, beside the version of the format and
  the versions of the packages that the board’s content comes from:
  those of the plugins’ classes, which the ID of each class names, those
  of the blocks’ classes, and those that list the board options whose
  values it holds. The board records the version of each plugin class
  whose plugin’s state it holds, which a method of the generic
  [`plugin_version()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  gives, each block the version of its class’s state, which
  [`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  takes as `version`, and each board option’s value the version of its
  shape, which a method of the generic `board_option_version()` gives,
  so that the client migrates what a JSON board holds by the versions of
  its shapes rather than of packages. Beside each board option’s value,
  it records the package that lists the board option, since a board
  option’s ID names no package, unlike the IDs of block classes and
  plugin classes. It writes each value by a JSON Schema, so that no
  shape depends on R’s JSON writer: core’s objects by the schema of a
  JSON board that the build generates from its TypeScript types into
  `inst/board`, a block’s state by the schema its class’s UI ships, and
  a plugin’s state or a board option’s value by the schema that its
  package ships beside the module that it lists for the plugin’s class
  or the board option, as core ships those of its board options beside
  their modules
  ([\#560](https://github.com/BristolMyersSquibb/blockr.core/issues/560),
  [\#665](https://github.com/BristolMyersSquibb/blockr.core/issues/665)).
  Under `anyOf` or `oneOf`, R writes a named list by the branch that it
  fits: the one object schema whose required properties are all among
  the list’s names, as a split or a tab group in the dock’s grids
  ([\#597](https://github.com/BristolMyersSquibb/blockr.core/issues/597)).
  A named list that fits no branch or several stays as it is, and so
  does any other value, such as a vector of length one where a string or
  an array of strings will do. Writing a board registers the block
  classes that its blocks refer to, from the blocks themselves, and
  fails on a value that JSON cannot hold, such as a function, so that
  such a board fails as the script runs. The board, link and stack
  constructors lose `ctor` and `pkg`, and `board_ctor()` and
  `forward_ctor()` go. A board option is its ID and the value a script
  gives, since its constructor takes the value alone and computes
  nothing. So `board_option_default()`, `board_option_category()`,
  `board_option_label()`, `board_option_transform()`,
  `board_option_ctor()`, `validate_board_option()`,
  `default_board_options()` and `blockr_app_options()` go,
  [`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)
  takes no board options by default, and
  [`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md)
  pages a data frame by the `n_rows` that the client sends. Nothing in R
  reads a board back, since the client opens every board itself, so
  `blockr_deser()` goes, and a file of today’s stack is converted by a
  script of its own
  ([\#428](https://github.com/BristolMyersSquibb/blockr.core/issues/428),
  [\#429](https://github.com/BristolMyersSquibb/blockr.core/issues/429),
  [\#465](https://github.com/BristolMyersSquibb/blockr.core/issues/465),
  [\#504](https://github.com/BristolMyersSquibb/blockr.core/issues/504),
  [\#558](https://github.com/BristolMyersSquibb/blockr.core/issues/558)).

- Core’s twelve built-in blocks are block classes. Core exports each
  class beside its constructor, such as `head_block` beside
  [`new_head_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_head_block.md),
  and registers them when it loads, under IDs such as
  `blockr.core-head_block`. Each class names its UI module, which a
  later version ships, its requests, such as the head block’s `n_max`,
  and the output family of its outputs: a table for most, a plot for the
  scatter block and text for the glue, file browser and upload blocks.
  Each class has a fixture file of states and request answers, which the
  tests of its module will read
  ([\#423](https://github.com/BristolMyersSquibb/blockr.core/issues/423)).

- With the built-in blocks ported, `new_block()` is gone, and so are its
  specializations `new_data_block()`, `new_file_block()`,
  `new_parser_block()`, `new_plot_block()`, `new_text_block()` and
  `new_transform_block()`, with `validate_data_inputs()`
  ([\#423](https://github.com/BristolMyersSquibb/blockr.core/issues/423)).

- A function given as a block class’s `inputs` signals an error where
  the inputs do not fit and otherwise returns `NULL`. Any other value it
  returns now fails the check too, so that a predicate that returns
  `FALSE` no longer lets every input through. Core’s blocks signal
  classed errors there, such as `head_block_inputs_invalid`. Where a
  user empties a selection or has yet to make one, they signal
  [`blockr_invalid()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md),
  a sibling of
  [`blockr_abort()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md),
  which replaces `invalid()` and makes R report the block as `invalid`
  ([\#423](https://github.com/BristolMyersSquibb/blockr.core/issues/423),
  [\#572](https://github.com/BristolMyersSquibb/blockr.core/issues/572)).

- Some built-in blocks change behavior. The static block takes an R
  expression as a string, in its argument `expression`, such as
  `new_static_block("datasets::iris")`, in place of a data frame, which
  its constructor now refuses. The fixed block holds its code as a
  string as well. A dataset block waits for a dataset, a merge block for
  the columns to join by and a scatter block for both of its columns,
  where each had a default before. The glue block waits for a link, and
  its text refers to each input by its link’s name, so that an input
  whose link has no name, which it called `.arg1` before, now makes the
  block fail. It shows its text as printed text rather than as Markdown.
  The upload block keeps each uploaded file in a folder of its own, in
  the session’s temporary directory or in the directory that the new
  blockr option `upload_dir` names, and holds the file’s path as its
  state, `file_path`. The file browser lists directories through a
  request of its own
  ([\#423](https://github.com/BristolMyersSquibb/blockr.core/issues/423)).

- Since a board names no constructor any more, the helpers that recorded
  and read one are gone: `resolve_ctor()`, `is_blockr_ctor()`,
  `ctor_name()`, `ctor_pkg()` and `ctor_fun()`
  ([\#469](https://github.com/BristolMyersSquibb/blockr.core/issues/469)).

- The package ships the TypeScript types that the UI modules of block
  classes are written against, in
  `system.file("types", package = "blockr.core")`. A package’s build
  resolves that directory as `@blockr/core`, and its module tests take
  stubs of the hosts from it, as `@blockr/core/stubs`. The function
  [`install_js_types()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/install_js_types.md)
  installs a copy of those types into a package’s `node_modules`, with
  the types of the package’s other dependencies that ship them, and a
  package calls it in the `pre` scripts that npm runs before each script
  that reads them
  ([\#495](https://github.com/BristolMyersSquibb/blockr.core/issues/495)).
  The fixture file that
  [`expect_block_fixture()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/expect_block_fixture.md)
  writes lists each state as a block given those args holds it, its
  defaults filled in and written by the schema of the class’s UI module.
  The stub of a block’s host then refuses a submit of a state that the
  file does not list
  ([\#437](https://github.com/BristolMyersSquibb/blockr.core/issues/437)).

- R’s reply to an evaluation carries why a block is invalid or waiting
  in a field of its own, `reason`, beside `summary`, rather than as a
  condition. The reason is the message of the
  [`blockr_invalid()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
  or
  [`blockr_waiting()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
  that stopped the block, or of R’s error for an unset arg. A new
  signal,
  [`blockr_waiting()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md),
  has R reply `waiting` for a state that can run once something else
  happens, such as a write block in manual mode, which writes only once
  its save button asks. The reply’s conditions hold only what R raised,
  each with the severity of its class, and R logs the reason at debug. A
  block’s status in the client holds the reason beside its summary. The
  scheduler writes the reason of a block that an input or a block
  upstream keeps waiting, in place of a condition. The status names
  those inputs or blocks in `keptWaiting`, as `{ upstream: ["u"] }`. For
  a block that R says waits, `keptWaiting` is null. A one-time
  evaluation with parameters runs a block that R says waits, and the
  block takes its reply. A card counts the reason in the pill of the
  messages, and draws its pills on a line below the output’s box rather
  than on the line of the footer inside it
  ([\#596](https://github.com/BristolMyersSquibb/blockr.core/issues/596),
  [\#669](https://github.com/BristolMyersSquibb/blockr.core/issues/669)).

- R’s `ok` reply to a request or an output carries `conditions`, as its
  reply to an evaluation does: every message and warning that the
  request’s function or the output’s coercion raised. R logs each of
  them. Core raises a notification for each condition of an `ok` reply
  to a request or an output
  ([\#601](https://github.com/BristolMyersSquibb/blockr.core/issues/601),
  [\#606](https://github.com/BristolMyersSquibb/blockr.core/issues/606)).
  On the `CoreApi` for tests, R’s reply to a request carries the
  messages and warnings that the option `conditions` of `stubCore()`
  gives, before the error of an `answer` that throws. Its reply to an
  output carries those that the option `output` gives beside the output
  ([\#654](https://github.com/BristolMyersSquibb/blockr.core/issues/654)).

- R answers the client through an evaluator, one per session, which
  takes the messages of the wire protocol that the Shiny transport
  carries. It keeps the latest result of each block by block id and
  revision, with the block expression and the registry id, and drops it
  when the client forgets the block. It evaluates a block from its
  recipe, makes the block’s output with the output family that its class
  names, answers requests and reads blockr options. It runs one request
  at a time, in the order they arrive, and handles a `cancel` or a
  `forget` between two requests
  ([\#430](https://github.com/BristolMyersSquibb/blockr.core/issues/430)).

- Every request names its type, one of core’s: the requests of block
  classes, output classes, renderers, board options and plugins. No
  package adds a type of its own, and R replies `error` to a request of
  any other type. The package that ships a board option gives the board
  option’s requests with a method of `board_option_requests()` for the
  board option’s class, and the package of a plugin class gives the
  class’s requests with a method of
  [`plugin_requests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/request-types.md)
  for the class. R calls a plugin’s request with its args by name, the
  blocks that it reads in `reads`, each with its result and its block
  expression, and the request’s body in `file`. A request’s function
  reports how far it has come with
  [`report_progress()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/report_progress.md),
  which R sends to the client as progress notes
  ([\#430](https://github.com/BristolMyersSquibb/blockr.core/issues/430),
  [\#505](https://github.com/BristolMyersSquibb/blockr.core/issues/505)).
  R runs a plugin’s request inside the Shiny session that the request
  comes from, so that its function finds the session with
  [`get_session()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/get_session.md).
  There it reads what the server attached to the session, such as the
  session token that Posit Connect sends in a header of the HTTP request
  that opened it
  ([\#924](https://github.com/BristolMyersSquibb/blockr.core/issues/924)).

- Core’s client draws table, text and plot outputs with renderers of its
  own, written in React: a table that pages and sorts through its
  output’s parameters, printed text that scrolls at R’s width, and a
  plot’s PNG at the size it was drawn at. The package ships the one copy
  of React on the page, as an ES module for each of React’s entry points
  that core’s modules import, such as `react` and `react-dom/client`,
  all of which read React from one minified file. That file also holds
  the two libraries that core’s runtime uses beside React,
  `@preact/signals-core` and `@cfworker/json-schema`, so that the
  runtime holds core’s own code alone. Core’s React SDK holds what the
  renderers and core’s UIs draw with. Its hook `useOutput()` follows an
  output host, while `useValue()` binds a block’s state arg or a board
  option’s value and `useRequest()` follows a request, both through a
  binding that needs no framework. Its inputs each show and edit one
  value that `useValue()` binds, and `reactModule()` and
  `outputRenderer()` make a module and a renderer from a React
  component. Given two functions in place of a state arg’s name,
  `useValue()`, `bind()` and the controls of `controls()` bind the value
  that the first reads from the block’s state, such as the join that two
  state args make, or one condition of a list. As the binding submits,
  after the pause for typing too, the second builds the change of the
  state from the value and from the state as the host holds it then. So
  an input sets several state args in one submit, or edits part of a
  state arg and keeps an edit made in the meantime, such as a condition
  that the assistant added. Such an input says below itself why the host
  refused a submit, and submits nothing that the state holds already
  ([\#772](https://github.com/BristolMyersSquibb/blockr.core/issues/772)).
  Its hooks `useBoard()`, `useStatus()` and `useNotified()` follow the
  board, a block’s status and the notifications about a board object
  through `CoreApi`, as core’s own frontend and cards do. The hook
  `useNotified()` takes the board object as `{ block: id }` or
  `{ plugin: id }`, or null for every notification
  ([\#673](https://github.com/BristolMyersSquibb/blockr.core/issues/673),
  [\#710](https://github.com/BristolMyersSquibb/blockr.core/issues/710)).
  Given a function that takes a part of the board, such as each block’s
  name, `useBoard()` gives that part instead, and the component draws
  again only where that part changes
  ([\#857](https://github.com/BristolMyersSquibb/blockr.core/issues/857)).
  Core ships the SDK to packages beside its types, as
  `@blockr/core/react`, the binding as `@blockr/core/binding`, and as
  `@blockr/core/build` the build preset with which core bundles its own
  modules. Beside the preset, the build package exports the plugin
  `vendorCheck`, which fails a build that puts code from `node_modules`
  into one of a package’s own files, so that the libraries a package
  bundles go into its vendor file instead. The package also ships the
  SDK, the binding and the controls as ES modules of their own, and the
  preset leaves a module’s imports of them and of React imports. The
  page that R serves resolves those imports through an import map, to
  the files that the package ships, so that a module’s bundle holds none
  of React or of core’s code, and every module runs the one copy of each
  that the blockr.core it runs on ships
  ([\#495](https://github.com/BristolMyersSquibb/blockr.core/issues/495)).
  The preset fails a build that imports React Aria:
  `react-aria-components`, `react-aria` or `react-stately`, an entry
  point of one of them, such as `react-aria-components/Button`, or a
  package under `@react-aria/` or `@react-stately/`. Its error names
  `@blockr/core/react`, from which a package draws React Aria’s
  components. A second copy of React Aria would hold React contexts of
  its own, which the components of the SDK do not read. The preset
  leaves `@internationalized/date` and `@internationalized/number` to
  the package, since they hold no React context
  ([\#754](https://github.com/BristolMyersSquibb/blockr.core/issues/754)).
  The preset resolves an import of the React Compiler’s runtime,
  `react-compiler-runtime` or `react/compiler-runtime`, to the runtime
  of the React that the module imports. So a package can bundle a
  library that the React Compiler built, such as React Flow 13, and its
  bundle holds no copy of the runtime. A module that bundled the package
  `react-compiler-runtime` would fail as the page loads, since the
  package calls
  [`require("react")`](https://github.com/tadascience/react)
  ([\#836](https://github.com/BristolMyersSquibb/blockr.core/issues/836)).
  Core’s UIs take their colors from variables of core’s theme, named
  after the design tokens of blockr.ui, such as
  `--bc-color-border-default`, which follow the text around them unless
  a frontend sets them. What floats over the board, such as a menu or a
  dialog, draws on the background `--bc-color-bg-raised`. Its default is
  the page’s background, and under the dark theme it mixes in 10% of the
  text, so that a menu is lighter than the card below it. Core’s theme
  also holds a color for each status of a block, as
  `--bc-color-status-ready`, and for each category of block classes, as
  `--bc-color-category-input`, so that every plugin that draws a block’s
  status or the mark of its class draws them in the same colors. Their
  defaults are the colors that blockr.ui gives the statuses and the
  categories, and the statuses take lighter ones under the dark theme.
  The status badge on the cards of core’s basic frontend draws its dot
  in them, and its word in the muted text color
  ([\#657](https://github.com/BristolMyersSquibb/blockr.core/issues/657),
  [\#674](https://github.com/BristolMyersSquibb/blockr.core/issues/674)).
  The danger and the warning texts of the theme reach the contrast that
  WCAG’s level AA asks of text, 4.5:1, under either theme, on a card and
  on the tint of a card’s mark too. Under the light theme, they take
  Tailwind’s red-700 and amber-800, and under the dark theme the colors
  that blockr.ui gives them there, as the statuses do. A card marks a
  message in blue-700 under the light theme, for the same reason
  ([\#677](https://github.com/BristolMyersSquibb/blockr.core/issues/677)).
  The client defines core’s board options `n_rows` and `dark_mode`, each
  with its UI, and each takes its default from the blockr option of its
  name, as before. The board option `dark_mode` switches the page’s
  theme in `data-bc-theme`, an attribute of core’s own on the page’s
  root element, rather than in Bootstrap’s `data-bs-theme`
  ([\#589](https://github.com/BristolMyersSquibb/blockr.core/issues/589)).
  A package that styles the dark theme keys off the same attribute. The
  board option `n_rows` takes one row at least. A board option’s
  definition in the client holds its UI module and what a new value does
  on the page, and the host of a renderer gives it the board option
  values that its output was asked with
  ([\#439](https://github.com/BristolMyersSquibb/blockr.core/issues/439),
  [\#571](https://github.com/BristolMyersSquibb/blockr.core/issues/571)).

- Core’s built-in blocks have their UIs, one module each, written in
  React on core’s React SDK and styled with Tailwind CSS under core’s
  prefix. The most rows that the head block’s number input takes come
  from the request `n_max`, and the merge block’s columns to join by
  from the request `shared`, while the modules of the static, fixed and
  row-bind blocks draw nothing. The merge block offers its join in one
  select, “Join type”, of an inner, a left, a right and a full join, in
  place of a checkbox for each of `all_x` and `all_y`. A pick sets both
  state args in one submit, so that it is one edit and one undo step
  ([\#693](https://github.com/BristolMyersSquibb/blockr.core/issues/693)).
  The select binds both state args through `useValue()`, and says below
  itself why the host refused a join
  ([\#772](https://github.com/BristolMyersSquibb/blockr.core/issues/772)).
  Each module ships the JSON Schema of its block’s state beside it,
  which the build writes from the module’s type of the state. R writes
  the state of the blocks it builds by that schema, and writes a named
  vector that the schema has as an object, such as the file browser’s
  volumes, as an object. Core offers its inputs to packages that write
  their modules without React, through `controls()`, which draws the
  same inputs with core’s copy of React, as `@blockr/core/controls` in a
  build, or through the module `blockr.core-controls`, which
  `host.module()` reaches. Core’s UIs, its renderers included, take
  their face from the theme’s sans, `--bc-font-sans`, as their code
  takes its mono, `--bc-font-mono`, which a frontend sets to restyle
  them. The stub of a block’s host answers an upload by the file that a
  fixture records for it
  ([\#438](https://github.com/BristolMyersSquibb/blockr.core/issues/438),
  [\#663](https://github.com/BristolMyersSquibb/blockr.core/issues/663)).

- A stack may have a color, which frontends draw it in, as the stacks of
  blockr.dock had until now. The color is a hex color of six digits,
  such as `"#66c2a5"`. The constructor
  [`new_stack()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  takes it as `color`, and
  [`stack_color()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  reads it. A stack without a color is drawn in a default of the
  frontend’s. The JSON board holds every stack’s color, as `null` for a
  stack without one. Core’s commands that add and change a stack take a
  color, or `null` for none, and the client’s store refuses a stack
  whose color is no hex color
  ([\#487](https://github.com/BristolMyersSquibb/blockr.core/issues/487)).

- Core’s client starts the page through `startPage()` in its runtime.
  Once R has answered its hello, core asks R in one request for the
  blockr options that its scheduler reads. It then imports, once for the
  page, the module of the class of each of the app’s plugins and of each
  board option that R’s reply names, and registers each under its ID,
  with the commands of each plugin class. Where one of those modules
  fails, core opens no board, and the page shows why in its place. It
  opens the board that R sent, or the one that the `load()` of the app’s
  storage plugin names in its place, as the board that the page’s URL
  names, unless the load lock is on. The `load()` resolves with an
  object that holds the board’s text, and may hold a function
  `loaded()`. Once the board is open, core calls `loaded()` with whether
  that board is the one that `load()` named, so that the plugin holds
  that board as open only if it is
  ([\#971](https://github.com/BristolMyersSquibb/blockr.core/issues/971)).
  Before the store opens a board, core imports the UI module of each
  block class of which the board holds an older state, and the store
  migrates the state by the `migrate` that the module exports. It draws
  the board with the app’s frontend, and lets the scheduler send once
  the frontend’s `render()` has returned. A board opened later is drawn
  in the same way, and a later session that names a loaded package at
  another version has the page ask the user to reload it. Frontends and
  plugins work on the board through `CoreApi`. Its `mountBlock()`,
  `mountOutput()` and `mountOption()` mount a block’s UI, a block’s
  output and a board option’s UI, and its `blockrOption()` reads a
  blockr option once per page. Its `request()` sends a request of one of
  the app’s plugins, by the id of the plugin’s class, once the blocks
  that the request reads are evaluated, and keeps none of its answers.
  Its `mintId()` mints an ID in the shape that the blockr option
  `rand_id` names, as core’s commands do. A caller that adds a block and
  links it in one batch mints the block’s ID first, since a batch hands
  no value from one command to the next
  ([\#695](https://github.com/BristolMyersSquibb/blockr.core/issues/695)).
  An output is measured, asked of R and drawn by the renderer that R
  names in it, and a renderer calls its output class’s requests and its
  own through its host. Core ships a `CoreApi` for tests beside the
  stubs of its hosts, `stubCore()` in `@blockr/core/stubs`, which
  answers for R from the fixtures of the wire protocol, takes the
  modules of plugin classes and board options by their IDs and serves
  core’s own, as the page imports them. The package `@blockr/core` names
  the React that core’s runtime bundles, at that version, as its peer,
  so that npm installs that React with it and a package’s tests run on
  it with no React of their own, while npm refuses a second copy at
  another version
  ([\#440](https://github.com/BristolMyersSquibb/blockr.core/issues/440),
  [\#504](https://github.com/BristolMyersSquibb/blockr.core/issues/504),
  [\#505](https://github.com/BristolMyersSquibb/blockr.core/issues/505),
  [\#560](https://github.com/BristolMyersSquibb/blockr.core/issues/560)).
  It names `@preact/signals-core` and `@cfworker/json-schema`, which
  core’s code imports beside React, as its dependencies, at the versions
  that the runtime bundles. So npm installs them with it, and the stubs
  hold core’s own code alone
  ([\#636](https://github.com/BristolMyersSquibb/blockr.core/issues/636)).
  The host that core gives a block’s UI, a board option’s UI or a
  renderer carries the `CoreApi` of its board as `core`. Through it,
  such a module reaches the rest of the board as a plugin does. So the
  hooks of the React SDK that take `CoreApi` work in it too, as
  `useStatus(host.core, id)` follows the status of another block. The
  stubs of the hosts take a `CoreApi` in their option `core`, such as
  the `core` of `stubCore()`
  ([\#913](https://github.com/BristolMyersSquibb/blockr.core/issues/913)).

- Opening a board starts core’s client again in place, with no reload,
  so that nothing of the board before outlives the opening. The store on
  the page checks the board first, with its `check()`, and a board that
  it refuses leaves the page as it was, with the reason. One abort then
  ends everything that core ran for the board before: the frontend and
  what it mounted, the plugins, the store with its undo history, the
  command registry, the board options, the scheduler with its demands,
  which block has focus, and what core kept of outputs and answers. Core
  sends another hello, on which R drops every result, queued request and
  request body of the board before, and starts as the page does, with a
  new `CoreApi` for the frontend and the plugins. A store opens one
  board, and the scheduler of the next board gives each block a revision
  above any that the page has given
  ([\#497](https://github.com/BristolMyersSquibb/blockr.core/issues/497)).

- The store’s `open()` opens the board that R sent where it is given no
  text, so that a plugin opens that board without holding its text, as a
  storage plugin’s New does once the page has opened another board.
  Through `CoreApi`, core starts again in place for it, as for a board’s
  text, opens the board of R’s reply to the new hello, and calls no
  `load()` of the storage plugin. It opens that board under the load
  lock too, since the lock fixes the app to it. Given no text, the
  store’s `check()` checks that board. The store takes R’s reply to
  `hello` as it is created, and its `open()` no longer takes a reply
  ([\#925](https://github.com/BristolMyersSquibb/blockr.core/issues/925)).

- While core starts, as the page starts and as another board opens, the
  page shows a small gray spinner over the line “Loading the board…” in
  the middle of the window. It fades in after a moment, so that a board
  that opens at once shows none. R’s page holds it from the start, so
  that it shows before the client’s code has loaded. Until the board
  sets its theme, the page takes the theme of the board option
  `dark_mode` where R knows it, from the board’s value or else the
  blockr option `dark_mode`, and otherwise the theme of the user’s
  system. The spinner stays until the frontend draws, so that a frontend
  that first asks R for something, as the dock does, leaves no blank
  page. The page’s head also names the files that the page imports as it
  starts, as `<link rel="modulepreload">`, so that the browser fetches
  them at once rather than each once the file that imports it has
  loaded. These are the modules of the app’s plugins and of the board
  options, the UI modules and renderers of the classes of the opening
  board’s blocks, and what these and the runtime import up front, as the
  build of each file’s package lists it in the `preload.json` beside the
  file. A package’s build writes that file with `staticImports()` from
  `@blockr/core/build`
  ([\#648](https://github.com/BristolMyersSquibb/blockr.core/issues/648)).

- A later session whose R speaks another major of the wire protocol
  stops the page, as the first session’s does. Core’s client sends R
  nothing more, not even what it held for the session, and the page says
  to reload it. Where a later session names a package at another version
  than the page loaded, the page still asks the user to reload it. Until
  then, core keeps the modules of that package that it loaded, and loads
  no other module of it
  ([\#515](https://github.com/BristolMyersSquibb/blockr.core/issues/515)).

- Core’s basic frontend, `blockr.core-basic`, draws every board that
  holds no frontend. It is written in React on core’s React SDK and
  styled with Tailwind CSS under core’s prefix. Its toolbar sets the
  board options that the board holds, renames the board, and saves the
  board or opens another. It draws each stack as a group of its blocks’
  cards. A card shows its block’s name, class and status, the block’s UI
  and output with the summary of the block’s result below it, and the
  block’s conditions, whatever their severity. A card’s menu renames or
  removes its block, or adds a block before or after it. The output of a
  block that is not ready is grayed out, where the page cleared it until
  now. Undo and redo are bound to Mod+Z, and Mod+Shift+Z or Mod+Y, with
  Mod either Ctrl or Cmd. The frontend tells the user which edit the
  store refused. The frontend demands every block above the default
  evaluation priority, and the blocks in view higher still, where the
  page parked the blocks of collapsed stacks until now. On a locked
  board, it draws no control for what the lock fixes. It requires the
  board option `dark_mode`, so that a board that it draws gets it as it
  opens. The page’s color scheme follows the theme that `dark_mode`
  switches the page to, so that the browser draws the page’s background,
  form controls and scroll bars in that theme too. Where no blockr
  option sets `n_rows`, a table output’s page holds 10 rows, where it
  held 50
  ([\#441](https://github.com/BristolMyersSquibb/blockr.core/issues/441),
  [\#565](https://github.com/BristolMyersSquibb/blockr.core/issues/565)).

- A board has no class of its own, and plugins take the place of board
  classes as core’s way to extend a board as a whole, beside block
  classes. An app runs at most one plugin of each plugin class, so a
  plugin is identified by the ID of its class and named by its class. A
  package’s constructor `new_{name}_plugin()` makes a plugin with
  [`new_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md),
  of class `c("{name}_plugin", ..., "plugin")`, from its args, which are
  the plugin’s state, and the id of its class, as
  `new_plugin(list(positions = positions), "dag_plugin")`, whose class
  vector defaults to the id and serves S3 dispatch alone. The plugin’s
  class has the ID `{pkg}-{id}`, so
  [`new_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  refuses a constructor that lives outside a package. Core defines the
  plugin classes `frontend_plugin` and `storage_plugin` beside `plugin`.
  The board constructor
  [`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)
  takes the state of a board’s plugins in `plugins`, as a list of
  plugins, holds each under the ID of its class and refuses two plugins
  of one class, while it loses `class` and `...`, so that every board is
  of class `board`. The generics `board_front_end()` and
  `board_version()` go. The generic
  [`plugin_version()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  gives the version of a plugin class’s state, which R calls on the
  plugin that the class’s constructor makes, and sends with each of the
  app’s plugins in its reply to `hello`, in place of `board_classes`.
  Beside the module that it lists for each of its plugin classes and
  board options, a package ships the schema of the class’s state or of
  the board option’s value, as `dag.schema.json` beside `dag.js`, where
  it shipped one schema laid out like the board before. In the client,
  core registers each plugin class from the default export of its
  module, which holds the class’s `ui` or `frontend` itself and the
  commands that change its plugins’ state, and whose `state` the store
  reads: the schema and the default of the plugin’s state, its `update`
  and its `migrate`. The store keeps the state of each plugin whose
  class has `state` under the ID of its class in the board’s `plugins`,
  and nothing for any other plugin, and a change inside a plugin’s state
  is a patch under `/plugins/{id}`. It keeps an edit ID for each plugin,
  checks a plugin’s state against the schema of its class after every
  change, and calls the `update` of the class of each plugin whose state
  the board holds. The app’s plugins, which R sends in its reply to
  `hello`, are the plugins of every board that the app opens: opening a
  board keeps the state that it holds for each of them, migrating it by
  its class’s `migrate`, drops every other state and names its plugin,
  and gives each other plugin of the app whose class has `state` its
  class’s default state. So no patch adds or removes what the board
  holds for a plugin, and core’s command `blockr.core-set_plugin_state`
  changes a plugin’s state
  ([\#504](https://github.com/BristolMyersSquibb/blockr.core/issues/504),
  [\#558](https://github.com/BristolMyersSquibb/blockr.core/issues/558),
  [\#560](https://github.com/BristolMyersSquibb/blockr.core/issues/560)).

- A script may give a plugin a name in the `plugins` of
  [`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md),
  as `dag` in `list(new_dock_plugin(), dag = new_dag_plugin())`. The
  state of another plugin may then refer to the plugin by that name, as
  a grid of the dock places the panel of the DAG with `plg("dag")`. The
  board keeps no name, and the constructor refuses a name that the list
  gives to more than one plugin. Once the board is valid,
  [`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)
  calls the new generic
  [`complete_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  on each of the board’s plugins, with the board and the names, each
  mapped to the ID of its plugin’s class, as
  `c(dag = "blockr.dag-dag_plugin")`. The method of a plugin’s class
  returns the plugin with its state completed, such as with each name
  turned into the ID of a class. It may refuse a state that names what
  the board lacks, such as a block, so that a script’s mistake fails
  where the script builds its board. Each method gets the board before
  any plugin completed its state, so the order of the plugins does not
  matter. Core’s method for `plugin` returns the plugin as it is, and
  [`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)
  refuses a result that is no plugin of the same class
  ([\#603](https://github.com/BristolMyersSquibb/blockr.core/issues/603)).

- The methods of
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  for a board and for the path of a JSON board take the app’s plugins in
  `plugins`, as rows that give each plugin’s class by its package in
  `package` and its id in `id`. They default to
  [`available_plugins()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md),
  the plugin classes that the available packages list in their
  `._BLOCKR_MODULES_`, among them core’s: its basic frontend, which
  [`new_basic_frontend_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  makes, its storage plugin, which
  [`new_file_storage_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  makes, and its Edit board plugin, which
  [`new_edit_board_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  makes. Core’s basic frontend runs only where no other row is a
  frontend, and core’s storage plugin only where no other row is a
  storage plugin. As
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  runs, R refuses rows that name a class that no available package
  lists, or one class twice, or that hold no frontend, two frontends or
  two storage plugins, and a board that holds a plugin of a class that
  the app does not run. A block that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  serves alone runs no plugin. So a file that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  is given never sets which plugins run, and `plugin_name()` and
  `default_plugin_name()` go, since a plugin’s name is its class’s
  ([\#558](https://github.com/BristolMyersSquibb/blockr.core/issues/558),
  [\#565](https://github.com/BristolMyersSquibb/blockr.core/issues/565),
  [\#560](https://github.com/BristolMyersSquibb/blockr.core/issues/560)).

- The methods of
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  for a board and for the path of a JSON board hand every argument in
  `...` to the app’s frontend, through the generic
  [`frontend_args()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md),
  which R calls on the frontend’s plugin as
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  is called. A method of
  [`frontend_args()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  takes the arguments that its frontend knows and refuses the rest,
  naming the frontend. It returns what the frontend reads of them, as a
  list by name, which R sends in `frontend` in its reply to `hello`, so
  that every board that the app opens gets the same. Core calls the
  `render()` of the frontend, the `frontend` of its class, with it, in
  `args`. Core’s method for `frontend_plugin` takes no argument, so
  core’s basic frontend refuses every one, such as the dock’s `navbar`
  ([\#570](https://github.com/BristolMyersSquibb/blockr.core/issues/570),
  [\#582](https://github.com/BristolMyersSquibb/blockr.core/issues/582)).

- The frontend is a plugin: core draws every board with the app’s
  frontend, the plugin whose class has `frontend`, such as core’s basic
  frontend, whose class, `blockr.core-basic_frontend_plugin`, core
  registers as it starts, and the page shows why where the app runs
  none. Core calls a frontend’s `render()` with the page’s element,
  `CoreApi`, the ID of the frontend’s class and a signal, as it calls
  the `render()` of a plugin’s UI module, which a frontend places with
  the `mountPlugin()` of `CoreApi`. Once the frontend’s `render()` has
  returned, core calls the `start` of each plugin’s class, in the order
  of the app’s plugins, and as the next board opens it aborts the
  plugin’s signal and runs the cleanup that `start` returned. As a board
  opens, core adds to it the board options that the classes of the app’s
  plugins name through their methods of
  [`plugin_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md),
  core’s basic frontend’s among them, each with its default where the
  board lacks it, so that the store no longer writes `dark_mode` into
  every board. Where such a board option does not go onto the board,
  nothing that requires it draws or runs: the element of the frontend or
  of the plugin’s UI shows why, and core calls no `start` of the plugin
  and reports why. The `plugins` of `CoreApi` gain `appPlugins()`, the
  app’s plugins whose classes are registered, by the IDs of their
  classes, each with its class’s name, `pluginClass()`, the class of one
  of them, and `storage()`, the app’s storage plugin as the id of its
  class beside its storage, `{ plugin, storage }`, or `undefined` where
  the app runs none. Beside them, `CoreApi` gains `notifications`, which
  hold the notifications of the board, and `focus`, the block that has
  focus, which goes back to none where that block leaves the board. The
  `CoreApi` for tests runs the app’s plugins as the page does, and
  serves a module that a test gives by its id, such as a plugin’s UI
  ([\#506](https://github.com/BristolMyersSquibb/blockr.core/issues/506),
  [\#558](https://github.com/BristolMyersSquibb/blockr.core/issues/558),
  [\#717](https://github.com/BristolMyersSquibb/blockr.core/issues/717)).

- A storage plugin describes its storage controls, and every frontend
  draws them with its own components. The `storage` of a storage
  plugin’s class holds `controls()`, which gives the controls in order,
  and `subscribe()`, which calls back whenever they change, in place of
  `save()` and `open()`. A storage control is a button, a menu of
  further controls or a status. The controls save and open boards
  themselves, and leave out what a lock fixes. Core’s own storage
  plugin, whose class, `blockr.core-file_storage_plugin`, core registers
  as it starts, gives two buttons: Save, which saves the board as a
  download, and Open, which opens an upload and which it leaves out
  under the load lock
  ([\#567](https://github.com/BristolMyersSquibb/blockr.core/issues/567)).

- Core’s basic frontend draws the storage controls that
  `core.plugins.storage()` gives in its toolbar, before Undo, Redo and
  Options, and none where the app runs no storage plugin. It draws them
  again whenever `subscribe()` calls back, binds the `shortcut` of each
  button, such as `Mod+S`, and tells the user why a button failed. It
  shows the UI of each plugin whose class has a `ui` in a section of its
  own, beside the board on a wide page and above it on a narrow one. The
  user collapses or expands each plugin’s section, and each stack’s
  group of cards. A card gives its block focus as the user clicks into
  it or moves the keyboard’s focus into it. Beside the edits that the
  store refused, the frontend shows the notifications that the modules
  of packages raise, in the color of their severity, and the one in
  which core names what the store dropped as a board opened. On a locked
  board, the toolbar keeps the board options and the storage controls
  ([\#507](https://github.com/BristolMyersSquibb/blockr.core/issues/507),
  [\#558](https://github.com/BristolMyersSquibb/blockr.core/issues/558),
  [\#567](https://github.com/BristolMyersSquibb/blockr.core/issues/567),
  [\#976](https://github.com/BristolMyersSquibb/blockr.core/issues/976)).

- A plugin shows a block or a plugin under every frontend through the
  `show()` of `CoreApi`, which takes `{ block }` or `{ plugin }`, gives
  a block focus, and calls the `show()` of the frontend’s module where
  it has one. It reads which blocks and plugins the user sees in the
  `onScreen` of `CoreApi`, which the frontend sets, and which is `null`
  until it does. Core’s basic frontend opens the group of the block’s
  stack, or the plugin’s section, where the user collapsed it, and
  scrolls the card or the section into view, leaving the keyboard’s
  focus where it is. It has on screen the blocks whose cards and the
  plugins whose sections show in the browser’s viewport
  ([\#617](https://github.com/BristolMyersSquibb/blockr.core/issues/617)).

- Core’s Edit board plugin, which
  [`new_edit_board_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  makes, of class `c("edit_board_plugin", "plugin")`, adds, changes and
  removes blocks, links and stacks under every frontend, as the plugins
  `manage_blocks`, `manage_links` and `manage_stacks` did until now. It
  keeps no state, and an app runs it by default, since
  [`available_plugins()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  lists it. Every frontend places it as it places any plugin with a UI,
  as core’s basic frontend does in a section of its own. For blocks,
  links and stacks alike, it shows a form that adds one once the user
  submits it, and a table of those that the board holds, which a search
  narrows and which shows ten rows at a time. Its form for a block picks
  the class in a searchable dropdown of the block registry’s entries,
  grouped by category, and takes the new block’s ID and name, which the
  command mints, or takes from the block’s class, where the user leaves
  them empty. Its form for a link offers as the target only a block that
  takes a link, and no link that closes a cycle, and takes a name for
  the input of a variadic block, which the user may leave empty. Its
  form for a stack takes the stack’s name, its color and its blocks,
  which a searchable dropdown picks, and suggests a name and a color
  that no other stack has. A row of each table renames or removes its
  block, or opens a form that changes its link or its stack once the
  user saves it. The form that changes a link into a variadic block also
  takes the link’s position among the block’s links. The block takes its
  links in that order. Core’s command `blockr.core-change_link` moves
  the link to a new position through its `before`, and keeps the link’s
  ID. The form that changes a link into a block that is not variadic,
  such as a merge block, offers every input of the block. Where another
  link feeds the input that the user picks, the form says so, and saving
  swaps the inputs of the two links in one step. Core’s command
  `blockr.core-change_link` swaps them where the link keeps its block.
  Until now, the store refused that change, since an input takes one
  link. Each edit is one of core’s commands, so that undo takes back
  each one. Where the store or the command registry refuses one, the
  plugin says why close to the control that made it, until the user’s
  next edit there: below the buttons of a form that adds a block, a link
  or a stack, and below a table for an edit in its rows. It says so in a
  banner that marks an error as a card’s banners do, under a sentence
  that names the edit, with the reasons in a list where there are
  several. It takes the edit’s notification through the edit’s
  `notifier`, so that core raises none. Under the board lock, it draws
  no control and lists the board’s links and stacks alone. A card’s menu
  of core’s basic frontend still renames and removes its block, and adds
  a block before or after it, with the plugin’s form for a block. There,
  core still raises a notification for an edit that the store or the
  command registry refuses
  ([\#565](https://github.com/BristolMyersSquibb/blockr.core/issues/565),
  [\#573](https://github.com/BristolMyersSquibb/blockr.core/issues/573),
  [\#584](https://github.com/BristolMyersSquibb/blockr.core/issues/584),
  [\#711](https://github.com/BristolMyersSquibb/blockr.core/issues/711)).

- Block classes and plugin classes name the board options that they read
  in R, by their constructors, as requests and output families do. A
  block class names those that its UI module reads itself in the
  `options` of
  [`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md),
  and a plugin class through its method of the new generic
  [`plugin_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md).
  A renderer names none, since the output family names the board options
  of its outputs, those that its renderers read included. R names their
  IDs in its reply to `hello`, and core puts them on the board before
  the module draws, so that no module names a board option in JS. As
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  builds the app, it checks that an available package lists each board
  option that the app’s block classes, requests, output families and
  plugin classes read. Where none lists one, the app stops, and the
  error names the board option and what reads it. A module reads their
  values through its host, with `host.context().option(id)` for a
  block’s UI module and `host.option(id)` for a renderer. For any other
  ID, a misspelled one included, `option()` throws an error that names
  the component and the ID. So a block class’s UI module no longer
  repeats the board options that its requests read, and core no longer
  checks that it does
  ([\#704](https://github.com/BristolMyersSquibb/blockr.core/issues/704),
  [\#771](https://github.com/BristolMyersSquibb/blockr.core/issues/771)).

- The
  [`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
  function throws an error for a call to
  [`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
  or
  [`..()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
  that holds anything but a single name, such as `.(n + 1L)` or
  data.table’s `.(total = sum(value))`, `.(n = .N)` or `.(x, y)`. Until
  now, [`base::bquote()`](https://rdrr.io/r/base/bquote.html) evaluated
  the first argument of such a call, so that `.(total = sum(value))`
  failed with `could not find function "sum"` and `.(n = .N)` silently
  became `.(.N)`. A class that builds data.table code returns a call or
  a string instead
  ([\#496](https://github.com/BristolMyersSquibb/blockr.core/issues/496)).

- The constructors
  [`new_link()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_link.md)
  and
  [`new_stack()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  lose `...` and `class`, so that a link and a stack hold core’s
  properties and nothing else. A script that passes another argument to
  either constructor fails at that call, as a block constructor fails
  for a misspelled state arg. Until now,
  [`blockr_ser()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_ser.md)
  dropped what `...` added without a word, since a JSON board has no
  place for it. A stack given as a list fails as well for an entry other
  than `blocks`, `name` and `color`, which
  [`as_stack()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  dropped until now
  ([\#511](https://github.com/BristolMyersSquibb/blockr.core/issues/511)).

- Core’s client fails to read a blockr option where it cannot get the
  value that was set, rather than take the fallback of the code that
  reads it. A read fails where R replies `error` to the request, with
  R’s message, as for a blockr option whose R option and environment
  variable disagree. R writes every value that the client asks for as
  yyjsonr writes it, whatever its class, and replies `error`, naming the
  blockr option, where yyjsonr cannot write the value, as for a
  function. The client’s `CoreApi.blockrOption()` takes no fallback: it
  gives the value as R sent it, or `undefined` where nothing sets the
  blockr option, and the code that reads the blockr option converts and
  checks the value, and takes a fallback of its own only where nothing
  sets it. Core’s code reads a string, as an environment variable gives,
  as the number or the logical that it holds, and fails on an
  `evaluation_queue` that is then no whole number of 0 or more nor -1, a
  `background_evaluation_delay` that is no number of 0 or more nor -1, a
  `gate_visibility` that is neither `TRUE` nor `FALSE`, a `rand_id` that
  names no shape, and a value of `n_rows` or `dark_mode` that the board
  option’s schema refuses. Where core reads the blockr option as it
  starts, core does not start, and the page shows why
  ([\#510](https://github.com/BristolMyersSquibb/blockr.core/issues/510)).

- The blockr options `evaluation_queue` and
  `background_evaluation_delay` take -1 in place of `Inf`, for no limit
  and for no evaluation in the background, since JSON holds no infinite
  number and R writes `Inf` as `null`, which they refuse
  ([\#510](https://github.com/BristolMyersSquibb/blockr.core/issues/510)).

- The blockr options `attach_default_packages`, `log_time` and `log_mem`
  read a string, as an environment variable gives, as
  [`base::as.logical()`](https://rdrr.io/r/base/logical.html) reads it.
  Until now, [`base::isTRUE()`](https://rdrr.io/r/base/Logic.html) read
  the string as `FALSE`, so that `BLOCKR_LOG_MEM=TRUE`, for one, did
  nothing. A value that
  [`base::as.logical()`](https://rdrr.io/r/base/logical.html) reads as
  neither `TRUE` nor `FALSE` fails, naming the blockr option
  ([\#510](https://github.com/BristolMyersSquibb/blockr.core/issues/510)).

- Core’s client asks R for `rand_id` with the blockr options that its
  scheduler reads, as soon as R has answered its hello, and core’s
  commands mint ids in the shape that `rand_id` names, as
  [`rand_names()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/rand_names.md)
  draws them in R
  ([\#510](https://github.com/BristolMyersSquibb/blockr.core/issues/510)).

- The command registry hands every command its context, beside the board
  and its args, as the third argument of its `preflight()`, `prepare()`
  and `run()`. The context holds the locks of R’s reply to `hello` in
  `lock`, a function `mintId()` that mints an ID in the shape that
  `rand_id` names, the function `blockrOption()`, which reads a blockr
  option as `CoreApi.blockrOption()` does, and the function `refusal()`,
  which takes a sentence for each failure and makes a `CommandError`
  that names the command. So a plugin class’s commands can refuse what
  its plugins lock, and mint IDs as core’s commands do. A command throws
  what `refusal()` makes to refuse from its `preflight()`, `prepare()`
  or `run()`, and the command registry rejects with it as it is, as with
  its own refusals. Core’s own commands read the board lock and mint IDs
  through the context too. Undo never takes back what a command with
  `undo: false` changes, whether the command runs alone or in a batch.
  That suits a command that changes only what the user looks at, such as
  which of the dock’s views shows. The command registry gives each delta
  of such a command `undo: false`, and the store applies and announces
  such a delta as any other, but keeps no inverse of it, as it keeps no
  board option values. A step of which the store keeps no inverse leaves
  the undo and redo steps as they are. The option `{ undo: false }` of
  `store.apply()` gives every delta of the step `undo: false`
  ([\#600](https://github.com/BristolMyersSquibb/blockr.core/issues/600),
  [\#627](https://github.com/BristolMyersSquibb/blockr.core/issues/627),
  [\#662](https://github.com/BristolMyersSquibb/blockr.core/issues/662)).

- The client’s store keeps one undo history for the steps of every
  origin, in the order the board took them, so that a frontend’s Undo
  takes back the assistant’s edits as it takes back the user’s own. Its
  `undo()` takes back the history’s last step, whoever took it, or,
  given an origin, that origin’s last step, past the steps of others
  after it. Its `redo()` applies again the step that the last undo took
  back, and neither it nor `canRedo()` takes an origin. A new step
  empties the redo steps, whoever takes it. An undo or a redo is a
  change of the origin that asks for it, `"user"` where none is given.
  The undo list keeps the last 1,000 steps: once it holds that many, the
  store drops the oldest step whenever the board takes a new one. Its
  `lastUndoStep()` gives the number of the last step in the undo list,
  which the store gave the step when the board took it. When `undo()`
  takes back the last step, the number goes back to what it was before
  that step. When `redo()` applies the step again, the step gets its
  number back. So a plugin that records the number when the board opens
  and when a save lands finds unsaved work if the number differs later.
  A step that does not take an undo step, such as one that switches
  views, leaves the number as it is
  ([\#608](https://github.com/BristolMyersSquibb/blockr.core/issues/608),
  [\#989](https://github.com/BristolMyersSquibb/blockr.core/issues/989)).

- The store’s `apply()` returns whether the step took an undo step, and
  `commands.run()` resolves with that value, for a command alone and for
  a batch. So a plugin, such as the assistant’s edit tool, need not work
  it out from the deltas that it hears. It could not always do so, since
  a delta can set a board option’s value and give a block’s state the
  value it holds already: the store keeps no inverse of such a delta,
  but announces all of it
  ([\#725](https://github.com/BristolMyersSquibb/blockr.core/issues/725)).

- The command registry takes a batch of commands, each as
  `{ id, args }`, in `commands.run(batch, origin)` and
  `commands.plan(batch)`, as the assistant’s edit tool runs one. It
  plans each command on the board that the deltas of the commands before
  it leave, so that a batch can add a block and then link it. The
  store’s new `dryRun()` gives that board: it expands and checks deltas
  as `apply()` does, but commits nothing. Where the board changes while
  a command of the batch waits in its `prepare()`, the registry plans
  the batch again from its first command, on the board as it is then,
  and no command prepares twice. The registry applies the deltas of
  every command as one step of the origin, or applies none where one
  command refuses. It then rejects with a `CommandError` whose `index`
  gives the command’s place in the batch, counted from 0. The step of a
  batch is an undo step where a command without `undo: false` changes
  something besides board options, and its undo takes back only what
  those commands changed. Where the registry refuses a batch that a
  plugin runs through `CoreApi`, core raises `board_edit_failed`, as for
  a command. The client records a batch in one span, `command batch`,
  which names the ids of its commands in order in `blockr.command.ids`,
  beside the step’s origin, since the store applies their deltas as one
  step
  ([\#619](https://github.com/BristolMyersSquibb/blockr.core/issues/619),
  [\#662](https://github.com/BristolMyersSquibb/blockr.core/issues/662)).

- Core’s commands `blockr.core-add_link` and `blockr.core-change_link`
  check a link in their preflight before the store does. The preflight
  fails for a link that would join a block to itself, close a cycle or
  feed an input that another link feeds. It throws the `refusal()` of
  the command’s context, with a sentence for each failure, such as
  `The link would close a cycle through the blocks "a", "b" and "d".` So
  `commands.preflight()` answers `false` for such a link, and
  `commands.run()` rejects with the sentences before the command does
  any work. A menu that offers only the links whose preflight passes
  then offers none that the store refuses. A link that
  `blockr.core-change_link` keeps on its block may still take an input
  that another link feeds, since the command swaps the inputs of the two
  links. Where the args name no input and the block has no free input,
  both preflights say why, such as
  `Every input of the block "c" takes a link already.` The preflight of
  `blockr.core-change_link` also fails where the args name a block that
  the board lacks, as that of `blockr.core-add_link` does
  ([\#695](https://github.com/BristolMyersSquibb/blockr.core/issues/695),
  [\#741](https://github.com/BristolMyersSquibb/blockr.core/issues/741)).

- Core’s basic frontend, its table renderer and the file browser block
  fail on a value that they cannot read, rather than show a default in
  its place: an `n_rows` that is no whole number of at least 1, volumes
  that are no object of paths, and an answer of `list_dir` that lists no
  `dirs` and `files`
  ([\#510](https://github.com/BristolMyersSquibb/blockr.core/issues/510)).

- An app sets three locks, each on its own, where it set one until now
  (see
  [`?"locked-board"`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md)).
  The load lock, the blockr option `lock_load`, fixes the app to its
  opening board. The client’s store then opens no JSON board’s text, and
  core asks the app’s storage plugin for no board to open in place of
  the one that R sent. The board lock, the blockr option `locked`, as
  before, fixes what a board holds but its blocks’ state, its board
  options and what sits inside its plugins’ state. A block’s lock, its
  `locked`, fixes the block’s state under the board lock: `TRUE` locks
  the block, `FALSE` leaves it open, and `NA` follows the board lock.
  Every block holds `locked` beside `name`. A block constructor takes
  it, as `NA` unless a script gives another, and
  [`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  refuses a state arg named `locked`, while a JSON board holds `NA` as
  `null`. R sends both locks with its reply to `hello`, in `lock`, as
  `{ "board": true, "load": true }`, where it sent the blocks that a
  locked board leaves open, and an evaluation carries the block’s
  `locked`. The store’s `locked()` says which blocks a lock fixes, and
  under the board lock the store refuses every delta but one that
  changes the state of a block that the board lock leaves open, a board
  option’s value or what sits inside a plugin’s state. Core’s command
  `blockr.core-change_block` sets a block’s lock through its `locked`.
  Under the board lock, R refuses an evaluation that binds a block’s
  data inputs to other blocks or gives a locked block another state,
  with an error that names the lock. With the load lock on too, R holds
  every block to the opening board, which it reads as the app starts,
  and evaluates a locked block with the block expression that it built
  then. A locked block whose block expression fails to build then stops
  the app, naming the block, unless the failure is a
  [`blockr_invalid()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
  or a
  [`blockr_waiting()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md),
  which R replies with to every evaluation of the block. Without the
  load lock, R holds a block to its first evaluation since the board
  opened. R runs every request as on any board, with the board option
  values that the request carries. The generic `is_board_locked()` goes,
  and a package reads the blockr option `locked` in its place
  ([\#434](https://github.com/BristolMyersSquibb/blockr.core/issues/434)).

- The client refuses to open a board that holds a value that its schema
  refuses once migrated: a block’s state, a plugin’s state or a board
  option’s value. It names every such value. So an app script whose
  board gives `new_n_rows_option(0)` runs, since a board option’s
  constructor checks nothing, but its page shows the errors in place of
  the board. The client’s store also refuses an edit that leaves a
  block’s state failing the schema of its class, as it refuses one for a
  plugin’s state or a board option’s value, so that a board saved from
  the app opens again. The client drops the value of a board option that
  no package of the app registers, and names the board option by its ID
  ([\#509](https://github.com/BristolMyersSquibb/blockr.core/issues/509)).
  It names the package that lists the board option as well, which a JSON
  board records beside the board option’s value, so that the user learns
  what to install
  ([\#665](https://github.com/BristolMyersSquibb/blockr.core/issues/665)).

- Core’s client calls a board option’s `onChange` as each board opens,
  with the board’s value, and again as a delta sets the value, whether
  or not anything on the page requires the board option. Where the board
  lacks that value, as a board opens or once a delta removed it, core
  adds the board option to the board with its default first. While a
  block’s UI module, a renderer or a board option’s UI is mounted, core
  adds each board option that it names again with its default where a
  delta removes the value. A board option’s UI reads its own value
  alone, so core adds no other board option for it, and its module no
  longer names board options. Where the board lacks its value, core adds
  it with its default before the UI draws. Until now, the UI showed the
  default without the board holding it. Where a board option that a
  block’s UI module, a renderer or a board option’s UI names does not go
  onto the board, as where its default fails, core shows why in the
  element in place of what would draw there, and reports it, naming the
  board option and what requires it. A renderer that has drawn keeps its
  output and gets the error through its host’s `error()`, and core asks
  R for no output until the board holds a value. Plugins read a board
  option’s value from the board through `core.options.value()`
  ([\#508](https://github.com/BristolMyersSquibb/blockr.core/issues/508)).

- The input `Select` of core’s React SDK takes its choices as
  `undefined` until they are known, as `Checklist` does. The scatter and
  dataset blocks pass `undefined` until their requests answer, and a
  select of `controls()` has no choices until the module gives them.
  Once its choices are known, a `Select` shows a value that they lack as
  missing, as `wt (not available)`, and marks itself invalid, and a
  `Checklist` marks such a string the same way while the user can still
  clear it. Neither submits anything, so the state stays as the user
  left it. The scatter block fails where its data lacks one of its
  columns, rather than draw `x` against the row index where only `y` is
  missing
  ([\#542](https://github.com/BristolMyersSquibb/blockr.core/issues/542)).

- In Shiny’s test mode, as the package shinytest2 starts an app, the app
  that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  returns gives end-to-end tests what they check, which
  `blockr_test_exports()` gave until now. R exports each block’s latest
  result through `exportTestValues()` as `result`: a list by block ID
  for a board, and the block’s result for a block that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  serves alone. The page puts `blockrTest` on `window`, whose `board()`
  gives a copy of the board that the client holds, and whose
  `statuses()` gives each block’s status by block ID, for
  `AppDriver$get_js()` to read. It also gives each part of what a
  frontend offers other plugins, so that a frontend’s browser tests
  check them all. Its `focus()` gives the ID of the block that has
  focus, or `null`, its `onScreen()` gives the blocks and the plugins on
  screen, and its `notifications()` gives the notifications that hold.
  Its `show()` has the frontend show a block or a plugin, as a plugin
  asks it to
  ([\#443](https://github.com/BristolMyersSquibb/blockr.core/issues/443),
  [\#680](https://github.com/BristolMyersSquibb/blockr.core/issues/680)).

- The cards of core’s basic frontend show their block’s status as the
  card of a block that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  serves alone does, in place of the summary below the output and the
  list of conditions. A footer, one centered line at the end of the
  output’s box, shows a ready block’s summary. Below the box sits a pill
  for each severity of the conditions of R’s reply, and the pill of the
  messages also counts why an invalid or a waiting block does not run.
  The pill of the errors reads `error`, and those of the warnings and
  the messages count them. Each pill opens and closes its banners below
  it, each condition in full, in the color of its severity and in the
  order R raised them, and the reason last among the messages. The pill
  of the errors is open from the start, so that a failed block shows its
  error at once. A card grays out its output alone while its block is
  not ready, so that the pills keep the colors of their severities.
  Neither kind of card leaves room for the output until the block is
  first ready, so that a block that fails at once shows its pills and
  its banners alone, as a waiting block does, rather than at the foot of
  an empty box
  ([\#547](https://github.com/BristolMyersSquibb/blockr.core/issues/547)).

- The blockr option `logger` names the logger by a string, which core’s
  client reads as well, where it took a function, or the name of one,
  until now. With `"console"`, R writes an error to standard error and
  every other line to standard output, as `cat_logger()` did. With
  `"condition"`, R signals an error or a warning as a warning and every
  other line as a message, as `cnd_logger()` did. With `"otel"`, R
  writes each line through
  [`otel::log()`](https://otel.r-lib.org/reference/log.html) as an
  OpenTelemetry record. The record’s severity is the line’s level, and
  its attributes are the package, as `blockr.package.name`, and the
  `attributes` that
  [`write_log()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  takes. R drops an element of `attributes` that is named
  `blockr.package.name` or `session.id`, so that a record names no
  package but `pkg`, and no session but the one whose message R handles.
  Any other value is an error, and `cat_logger()` and `cnd_logger()` are
  no longer exported. Where `logger` is not set, R writes through
  OpenTelemetry where it has set up an exporter of logs, as the
  environment variable `OTEL_LOGS_EXPORTER` does, and to the console
  otherwise. Where it is `"otel"` and no exporter is set up, writing a
  line fails, and so does
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  ([\#550](https://github.com/BristolMyersSquibb/blockr.core/issues/550),
  [\#551](https://github.com/BristolMyersSquibb/blockr.core/issues/551),
  [\#952](https://github.com/BristolMyersSquibb/blockr.core/issues/952)).

- Only the blockr option `log_level` drops a line: OpenTelemetry’s own
  level, `OTEL_LOG_LEVEL`, drops none of core’s records. Core works out
  the logger, the level and the blockr options `log_time` and `log_mem`
  each when it first needs them, and keeps them for the process, so that
  writing a line reads no option. As it starts an app,
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  drops what core keeps and works out the logger afresh. After a change
  to one of these blockr options, as in a test, the new
  [`reset_logging()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  has core work them out again
  ([\#550](https://github.com/BristolMyersSquibb/blockr.core/issues/550)).

- R logs every condition that it sends in a reply, of an evaluation, an
  output or a request, at the level of its severity: a message at info,
  a warning at warn and an error at error. Each line names the block and
  its revision, as in
  `Block a at revision 3: NAs introduced by coercion`. Its record holds
  them as `blockr.block.id` and `blockr.block.revision` as well. A line
  about a request that names no block names the request instead
  ([\#550](https://github.com/BristolMyersSquibb/blockr.core/issues/550)).

- A block class’s registry id comes from the class alone. The
  [`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  function takes the class’s own `id` in place of `name`, and records
  the package whose code calls it, while a class that an app script
  defines records none. The registry id is `{pkg}-{id}`, from that
  package and the class’s id, or the id alone for a class that records
  no package, and the class’s id leads the class vector of its blocks
  for S3 dispatch alone. A class’s id may hold no `-`, since a registry
  id splits at its first `-`. The
  [`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  function loses `uid` and `package`, and takes the constructor itself
  rather than its name. As it registers a package’s block classes, R
  looks up each constructor in the package’s namespace, and refuses two
  whose classes give one registry id. The
  [`registry_id_from_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  function reads the id from the block’s class, whether or not the block
  registry holds the class. The
  [`blockr_ser()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_ser.md)
  function reads a block’s registry id, the version of its state and the
  schema of its state from its class, and registers no class. Before it
  writes a board,
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  registers the class of each block that the app’s block registry lacks,
  under the id that the class gives. So core’s static and fixed blocks
  have the ids `blockr.core-static_block` and `blockr.core-fixed_block`,
  where they had `static_block` and `fixed_block`. A class from outside
  a package replaces another class that the script registered under its
  id, so that a script that redefines a class after it registered it
  runs the new definition, and a board with blocks of two such classes
  of one id fails
  ([\#559](https://github.com/BristolMyersSquibb/blockr.core/issues/559)).

- The schema of a block’s state, which the class’s UI module ships, is
  what describes the state, to the client and to models alike. Each of
  its properties gives a state arg’s type, and the arg’s description
  where a JSDoc comment on the module’s state type gives one, as core’s
  block classes now do. The arg specs are gone, with `new_arg_spec()`,
  `new_arg_specs()`, `is_arg_specs()` and `as_arg_specs()`, the getters
  `arg_spec_description()`, `arg_spec_example()` and `arg_spec_type()`,
  the type constructors `arg_string()`, `arg_number()`, `arg_integer()`,
  `arg_boolean()`, `arg_enum()`, `arg_array()` and `arg_object()`, and
  the deprecated `new_block_arg()`, `new_block_args()`,
  `block_arg_description()`, `block_arg_example()` and
  `block_arg_type()`. So are a class’s worked examples:
  [`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  and
  [`register_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  take neither `arguments` nor `examples`, the block registration roclet
  reads neither `@blockArg` nor `@blockExamples`, and `blocks.yml` holds
  neither. The block registry’s entries and R’s reply to `hello` carry
  no `arguments`, the client’s `RegistryEntry` has none, and
  `stateSchema()` and the type `ArgSpec` are gone. A class’s `details`
  go too, since nothing shows them:
  [`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  takes none, the roclet reads no `@blockDetails` and no longer takes
  them from the constructor’s `@details` or `@section`, and no entry
  carries them. The function
  [`suggested_categories()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  returns the names of the categories alone, without a description of
  each
  ([\#660](https://github.com/BristolMyersSquibb/blockr.core/issues/660)).

- Which block classes an app offers is the app’s choice. The methods of
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  for a board and for a path take them in `blocks`, which defaults to
  [`available_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md),
  every block class of every available package: one that is installed,
  or that
  [`pkgload::load_all()`](https://pkgload.r-lib.org/reference/load_all.html)
  loaded, and that lists block classes in the `._BLOCKR_MODULES_` that
  it exports. A block that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  serves alone offers none, and its app’s block registry holds the
  block’s class alone. The
  [`available_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  function gives these classes as a data frame, with the class’s package
  in `package` and its id in `id`, in place of the block registry’s
  entries. A script narrows them with plain R, as
  `subset(available_blocks(), package != "blockr.ggplot")`, or gives the
  path of a YAML file that lists packages and, for each, the ids of the
  classes to offer. As
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  is called, R loads the packages of these classes and builds the app’s
  own block registry from them, and a class that no available package
  lists stops the app. A package that lists a block class that R cannot
  read, such as one without the `id` that older roclets leave out, stops
  [`available_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  and every app that offers its classes, with each fault of each entry.
  A package’s class that the block registry of the process holds, as
  [`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  registers it, is a row of
  [`available_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  too, and an app offers it where its rows hold it, from the process
  registry, so that a package that lists no block classes registers its
  classes as it loads. The app’s block registry also holds the classes
  that the app script defines and registers itself, and the classes of
  the board’s blocks that it lacks. The app’s sessions read it alone, so
  a later
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  or
  [`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  in the same process changes no app built before. The blockr option
  `core_blocks` is gone, since `blocks` narrows core’s classes too. The
  block registration roclet writes the id of each class into
  `blocks.yml`, which it reads off the class’s constructor. The
  `register_package_blocks()` function is gone, and core’s `.onLoad()`
  registers no block class, so a block package drops its call of
  `register_package_blocks()` from its `.onLoad()`. Core reads the files
  of another package, such as its `blocks.yml`, its modules and its JSON
  Schemas, with
  [`pkg_file()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/set_names.md),
  which now goes through the package’s own `system.file()` and takes a
  package’s name as well as an environment, so that it finds them for a
  package that
  [`pkgload::load_all()`](https://pkgload.r-lib.org/reference/load_all.html)
  loaded too
  ([\#498](https://github.com/BristolMyersSquibb/blockr.core/issues/498),
  [\#560](https://github.com/BristolMyersSquibb/blockr.core/issues/560)).

- The `notifications` of `CoreApi` hold every notification of the open
  board, in the order they came, until each is withdrawn: one for each
  condition of each block’s status, one for each condition of R’s reply
  to a request, those that core raises where it fails at something that
  the user asked for or that the board needs, and those that the modules
  of packages raise. A frontend reads them through `get()`, which
  returns the same array until one comes or goes, and follows them
  through `subscribe()`, so that one raised before the frontend draws
  still reaches it. A `Notification` has an id, a severity and a
  message, says in `source` who raised it, and names in `about` the
  board object that it concerns, a block, a link, a stack, a board
  option or a plugin, or none for the board, so that a frontend places
  it by either. Its source is R, with the condition’s class and what
  core asked of R, core, with the code of what failed, or a package’s
  module, with the package’s own code for it. Each source that involves
  a module names it in `module`, a `SourceModule`: R’s source names the
  module that made the request, core’s the module whose code failed, and
  a module’s source the module that raised it. A `SourceModule` holds
  the module’s board object, its package, and the renderer’s id where
  the module is a renderer, so that a frontend tells a renderer from the
  block’s UI module or from the board option’s own module
  ([\#605](https://github.com/BristolMyersSquibb/blockr.core/issues/605)).
  A plugin raises one with `notify(plugin, notification)`, a module that
  core mounts with its host’s `notify()`, and a board option’s
  `onChange()` with the `notify` that it gets beside the value, each of
  which returns what withdraws it and refuses one whose members are of
  the wrong kind. What a module raises holds until its mount ends at the
  latest, and what an `onChange()` raises until its next call returns.
  One raised about a block, a link or a stack that the board no longer
  holds holds nothing, and core logs one about a board object that the
  board has never held, and one from a plugin that the app does not run.
  Core withdraws every notification that concerns a block, a link or a
  stack as it leaves the board, and every one as the next board opens.
  The `Note` type is gone
  ([\#539](https://github.com/BristolMyersSquibb/blockr.core/issues/539)).

- Core raises a notification where a module cannot draw, a block’s UI, a
  renderer, a board option’s UI or a plugin’s UI, where a board option
  does not go onto the board, an `onChange` throws or a plugin’s `start`
  throws, where the board that the storage plugin names or a later board
  fails to open, and where the store dropped something as the board
  opened. Each has a code of its own, as `module_failed`, and core still
  logs each failure. Core draws nothing in the element of a module that
  cannot draw, which it leaves empty, so that the frontend alone says
  where a failure shows. Where a board option that a block’s UI module,
  a renderer or a plugin’s UI requires does not go onto the board, core
  raises that the module cannot draw, which concerns the block or the
  plugin, beside the notification about the board option. Core raises
  one for each condition of R’s reply to an ask of a block’s output, ok
  or error, in place of those before. Where the ask fails without an
  error from R, the output’s host gives core’s failure through `error()`
  in place of R’s condition: a `CoreFailure`,
  `{ kind: "core", code, message }`, of the code `output_unanswered`.
  Core then raises a notification of that code, until the block’s next
  output arrives. Where the transport could not send a block’s
  evaluation, the block’s status reads `failed` and holds why in
  `unsent`, not as a condition, and core raises a notification of the
  code `evaluation_unsent` from it. Core raises one for each condition
  of R’s reply to a request, ok or error, until R next replies to a
  request of the same name for the same block, board option or plugin
  ([\#539](https://github.com/BristolMyersSquibb/blockr.core/issues/539),
  [\#601](https://github.com/BristolMyersSquibb/blockr.core/issues/601),
  [\#606](https://github.com/BristolMyersSquibb/blockr.core/issues/606),
  [\#659](https://github.com/BristolMyersSquibb/blockr.core/issues/659)).

- A call through which core raises notifications for its caller takes a
  `notifier`, a function to which core hands those notifications in
  place of raising them. A request, through `core.request()` or a host’s
  `request()`, takes it beside `progress`, and core hands it the
  notifications of each reply, ok or error, with none for a reply
  without conditions. An edit through `core.commands.run()` or the
  store’s `apply()`, `undo()` and `redo()`, an opening through the
  store’s `open()`, and a host’s `submit()` take it in an object as
  their last argument, and core hands it the notification of a refusal
  before the call rejects or throws. Core then raises none of those
  notifications and leaves those that earlier calls raised as they are,
  while the call still rejects or throws with the reason. So the
  assistant can hand the errors and warnings of the model’s own R code
  and its refused edits to the model alone, rather than to the user as
  well. The function `bind()` passes the host’s `submit()` the notifier
  that its options give, and `useValue()` and core’s controls pass one,
  since they show the reason below the input. The request option
  `conditions` is gone, and `notifier` takes its place
  ([\#644](https://github.com/BristolMyersSquibb/blockr.core/issues/644),
  [\#709](https://github.com/BristolMyersSquibb/blockr.core/issues/709)).

- Where a later reply to `hello` names a package at another version than
  the page loaded, core asks for the page to be reloaded through a
  notification of the code `page_reload_needed`, which each board that
  opens raises again while the versions differ, in place of the banner
  that its page drew. A block’s card shows those about the block below
  its UI and its output, in its pills and its banners, whoever raised
  them, as it shows the conditions of R’s reply. The card of a block
  that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  serves alone shows every notification of the board. A renderer made
  with `outputRenderer()` no longer shows why the latest ask failed,
  which its component still gets as `error`. In place of a component
  that throws, it draws nothing and raises a notification of the code
  `render_failed` through its host, until the component draws another
  output. Core’s upload and file browser blocks no longer show a request
  that failed, and the upload block raises `upload_unanswered` where R
  kept a file but answered no path for it
  ([\#539](https://github.com/BristolMyersSquibb/blockr.core/issues/539)).

- Core’s basic frontend shows each notification that concerns neither a
  block nor a plugin that it shows in a section as a toast, whatever its
  severity and whoever raised it, in place of its list above the board.
  Each plugin’s section shows the notifications about the plugin, of
  every severity, as pills on its title beside the plugin’s name,
  whether the section is open or collapsed, as a card’s pills count
  those about its block. Each pill opens the messages of its
  notifications below the title, and starts closed, since the plugin
  shows them in its UI. The toasts sit in the window’s bottom right
  corner. Each names what it concerns, such as a board option or a
  plugin, and the package that its source names. A message’s toast fades
  after five seconds, but not while the pointer rests on it or the
  keyboard’s focus is in it. A warning’s or an error’s toast stays until
  the user closes it. A toast goes as soon as core withdraws its
  notification, and one that faded or that the user closed does not come
  back while its notification holds. While a dialog of the frontend is
  open, the toasts show inside it, so that the user can still close
  them. The toast of `page_reload_needed` offers to reload the page
  ([\#549](https://github.com/BristolMyersSquibb/blockr.core/issues/549),
  [\#710](https://github.com/BristolMyersSquibb/blockr.core/issues/710)).

- A storage plugin tells the user why one of its buttons failed, through
  a notification of its own, since it alone knows its backend and when
  the failure is over. Its `controls()` gets the id of its class beside
  `core` for that. Core’s file storage plugin raises a file that Open
  cannot read as an error of the code `board_open_failed`, and logs the
  failure at error
  ([\#959](https://github.com/BristolMyersSquibb/blockr.core/issues/959)).
  It raises a Save that fails as an error of the code
  `board_save_failed`, and logs the failure at error. When the user
  saves again, it withdraws that notification first. So a Save that
  works leaves none, and a Save that fails again raises it anew
  ([\#951](https://github.com/BristolMyersSquibb/blockr.core/issues/951)).
  A frontend logs a button whose `run()` rejects
  ([\#549](https://github.com/BristolMyersSquibb/blockr.core/issues/549)).

- The client’s code logs through a `Log`: a plugin through the `log()`
  of `CoreApi`, as `core.log("blockr.dock")`, and every other module
  through its host’s `log`, which names the module’s package already. A
  `Log` has `error()`, `warn()`, `info()`, `debug()` and `trace()`, each
  taking a message and attributes, and `error()` takes an `Error` too,
  which goes with its stack. The client drops a line below the blockr
  option `log_level`, as R does. It writes the others to the browser’s
  console, behind the package’s name, where the blockr option `logger`
  is `"console"` or `"condition"`. With `"otel"`, it sends each line as
  a record, in batches, to the OpenTelemetry collector whose URL the
  blockr option `otel_client_endpoint` gives, at its path `v1/logs`,
  which every user’s browser must reach. Where `logger` is not set, the
  client sends to that collector where `otel_client_endpoint` names one,
  and writes to the console otherwise. Each record names the session by
  `session.id`, Shiny’s token of the session, which R now sends as it
  starts the session. The client drops a line’s own
  `blockr.package.name` and `session.id`, so that a record names only
  the package and the session that the client knows. The page imports
  core’s OpenTelemetry module, `blockr-core-otel.js`, only where it
  sends records, and that module imports the parts of OpenTelemetry’s
  SDK that it uses from a minified file of their own. The
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  function stops where `logger` is `"otel"` and `otel_client_endpoint`
  names no collector. Core logs every failure that it catches at error,
  with its stack, and logs at debug each notification that it drops
  because the board no longer holds what the notification concerns. The
  stubs of the hosts hold what a module logs in `logged`, and so does
  `stubCore()`, which passes each line on to the logger that the page
  would write it with
  ([\#551](https://github.com/BristolMyersSquibb/blockr.core/issues/551),
  [\#952](https://github.com/BristolMyersSquibb/blockr.core/issues/952)).

- Core records spans through OpenTelemetry on both sides, joined into
  one trace by the `traceparent` that each request carries. Where
  OpenTelemetry exports traces, as the environment variable
  `OTEL_TRACES_EXPORTER` sets it up, R records a span of each
  `evaluate`, `request` and `output` that it handles, from reading the
  message until it has sent the reply, with a span inside it for each
  phase of an evaluation: `expr`, `inputs`, `block_eval` and
  `result_summary`. Where the blockr option `otel_client_endpoint` names
  a collector, the client records a span of each command, from `run()`
  until the store has applied its deltas, of each evaluation, request
  and output that it sends, until R replies, and of the page’s start and
  each opening of a board, with a span for each step, and sends them to
  the collector’s path `v1/traces`. A request carries the context of the
  client’s span of it in `traceparent`, so that R’s span of it is a
  child of the client’s, and the span of an evaluation links to the span
  of the command that changed the block’s recipe. The spans name the
  session by `session.id`, and so do R’s log records that R writes while
  it handles a message of the session. The session in which a span of
  the client started wins over a `session.id` that the span is given.
  The client names its service in its spans and its log records by the
  blockr option `otel_client_service_name`, as their `service.name`, and
  as `"blockr"` where that option is not set, while R’s records name the
  service that `OTEL_SERVICE_NAME` gives. The page’s import map names
  `@opentelemetry/api`, which core ships as a file of its own, so that
  the modules of packages record spans into the same traces, and the
  types of `@blockr/core` name it as their peer
  ([\#552](https://github.com/BristolMyersSquibb/blockr.core/issues/552),
  [\#952](https://github.com/BristolMyersSquibb/blockr.core/issues/952)).

- Where the store or the command registry refuses an edit that a plugin
  makes through `CoreApi`, a command, a delta, an undo or a redo, core
  raises a notification of the code `board_edit_failed`, which concerns
  the board, whatever the edit’s origin, and the call still rejects or
  throws. So the user learns why an edit was refused, whichever plugin
  made it. Core’s basic frontend and its Edit board plugin raise none of
  their own. Where the store refuses what a block’s or a board option’s
  UI module submits through its host’s `submit()`, core raises
  `board_edit_failed` about the block or the board option, and
  `submit()` still rejects. Where the store refuses a board that
  `open()` is given, core raises `board_open_failed`, which concerns the
  board, and `open()` still rejects with the reason. A caller that shows
  the reason itself takes the notification through the call’s `notifier`
  instead. Core logs each of these refusals at debug, since the call
  hands the reason to its caller. Core raises a refusal anew each time
  it comes again, so that a frontend that has shown it shows it again
  ([\#616](https://github.com/BristolMyersSquibb/blockr.core/issues/616),
  [\#709](https://github.com/BristolMyersSquibb/blockr.core/issues/709)).

- The command registry logs at error what a command’s own `preflight()`,
  `prepare()` or `run()` throws, whoever runs the command and whatever
  its origin. The line holds a `CommandError` that names the command,
  with what the command threw, and its stack, as the cause. The registry
  still rejects with that error, and its `preflight()` still answers
  `false`. It logs no refusal, whether it refuses a command itself, the
  command refuses with the `refusal()` of its context, or the store
  refuses the command’s deltas. Where a plugin runs a command of the
  user’s through `CoreApi`, core raises `board_edit_failed` for a
  command that failed so, as it does for a refusal, and logs no line of
  its own
  ([\#627](https://github.com/BristolMyersSquibb/blockr.core/issues/627)).

- Whatever stops a command, alone or in a batch, the command registry
  rejects with a `CommandError`. The error names the command by its ID
  in `command`, and its `by` says what stopped the command: `"registry"`
  where the registry refused to run it, as where no command has that ID
  or its args fail their schema, `"preflight"` where its `preflight()`
  answered `false`, `"command"` where it threw the `refusal()` of its
  context, `"code"` where its own code threw anything else, and
  `"store"` where the store refused its deltas. For `"code"`, the
  error’s cause is what the code threw, and for `"store"`, the store’s
  `StoreError`. Where the store refuses a batch as a whole, once the
  deltas of each command have passed, as where a plugin class’s
  `afterStep` fails, the error names no command, and its first line says
  that the store refused the batch as a whole
  ([\#668](https://github.com/BristolMyersSquibb/blockr.core/issues/668)).

- The store logs at error what the `update` or the `afterStep` of a
  plugin class throws, with its stack, whoever applies the delta: the
  command registry, an undo or a redo, or a plugin itself. The line
  names the class in the attribute `blockr.plugin.class_id`. The store
  logs what a migration throws in the same way, as it opens, checks or
  reads a board. That line names the plugin class, the block class or
  the board option of the migration, in the attribute
  `blockr.plugin.class_id`, `blockr.block.registry_id` or
  `blockr.option.id`. The failure with which the store refuses the
  delta, the step or the board still holds the message alone
  ([\#668](https://github.com/BristolMyersSquibb/blockr.core/issues/668),
  [\#881](https://github.com/BristolMyersSquibb/blockr.core/issues/881)).

- A block class’s request takes a file that the client sends only where
  [`new_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)
  names the argument for it, in `file`. That argument may have any name,
  and the function
  [`run_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)
  passes it a file through its own argument `file`. The block registry
  marks a request that takes a file with `file`, and the client sends no
  file with any other request. A block class’s fixture records the file
  that a request was sent beside its `args`
  ([\#663](https://github.com/BristolMyersSquibb/blockr.core/issues/663)).

- Core’s React SDK offers one select, `ComboBox`, which core’s own UIs,
  frontends, the UIs of plugins and those of blocks all draw with:
  [React Aria’s `ComboBox`](https://react-aria.adobe.com/ComboBox), in
  core’s theme, after the `ComboBox` of React Aria’s Tailwind starter
  kit. It takes the props of React Aria’s `ComboBox`, the `label`,
  `description`, `errorMessage` and `placeholder` that the starter kit
  adds, and the `renderEmptyState` of React Aria’s `ListBox`. It picks
  one item, or several where its `selectionMode` is `"multiple"`, out of
  a list that the user filters by typing into its field, and draws the
  items that `ComboBoxItem` and `ComboBoxSection` give, with React
  Aria’s `Text` for an item’s description. The field of several shows
  each pick as a chip, which its button removes, as Backspace in the
  empty field removes the last one. A button at the field’s right,
  before the one that opens the list, clears the pick, or every pick,
  but where the select `isRequired`. Where the select is disabled or
  read-only, its field changes no pick. Its chips then show no button
  and remove nothing on a key, Backspace removes nothing, no button
  clears, and a press in the field opens no list. The chips of a
  disabled select take no focus either, as its text field takes none. A
  bound select of one leaves its state arg unset so, through the new
  `unset()` of the binding of `bind()` and of `Bound` in the SDK, as a
  new block leaves an arg without a default. For that, a block host’s
  `submit()` leaves a state arg that its change gives as `undefined`
  unset, through the `unset` of `blockr.core-change_block`. React Aria
  draws the list as wide as the field, in a portal at the end of the
  page’s body. Given `value` and `onChange`, it picks for its caller, so
  that a plugin’s UI can run a command with the pick. Given `bound`, it
  binds a block’s state arg or a board option’s value, as before: one
  string, or an array of strings, which it submits once, as its list
  closes, in place of `Checklist`, which is gone. The page loads the
  parts of React Aria that core draws with in core’s vendor file, and
  the types of `@blockr/core` name React Aria as a dependency. The
  `comboBox()` of `controls()` takes `items`, `selectionMode`, `ordered`
  and `renderEmptyState`, in place of `select()` and `checklist()`,
  which are gone, as are `Choice` and `asChoices()`. Core’s picker, the
  forms of its Edit board plugin, its board options and its blocks draw
  with the select, in place of the native selects and the searchable
  dropdowns that they drew until now
  ([\#684](https://github.com/BristolMyersSquibb/blockr.core/issues/684),
  [\#770](https://github.com/BristolMyersSquibb/blockr.core/issues/770)).

- The `selection` of `CoreApi` holds the board objects that the user
  selected, such as `[{ block: "a" }, { link: "ab" }]`. Whatever selects
  sets it, as the DAG will as the user selects nodes, links and stacks,
  while core’s basic frontend selects nothing. Its `get()` gives the
  board objects selected, its `set()` selects those given in place of
  them, and its `subscribe()` calls back whenever they change. Core
  holds the selection outside the board, as it holds focus, so that
  nothing saves or undoes it, and nothing is selected as a board opens.
  The call `set()` refuses a block, a link or a stack that the board
  does not hold, a board option whose value the board does not hold, and
  a plugin that the app does not run. A board object given twice is
  selected once, and one that leaves the board leaves the selection
  ([\#740](https://github.com/BristolMyersSquibb/blockr.core/issues/740)).

- Core’s React SDK offers a text field, `TextField`, and a number field,
  `NumberField`, which core’s own UIs, frontends, the UIs of plugins and
  those of blocks all draw with: [React Aria’s
  `TextField`](https://react-aria.adobe.com/TextField) and
  [`NumberField`](https://react-aria.adobe.com/NumberField), in core’s
  theme, after those of React Aria’s Tailwind starter kit, in place of
  `TextInput` and `NumberInput`, which are gone. Each takes the props of
  its part of React Aria, and the `label`, `description`, `errorMessage`
  and `placeholder` that the starter kit adds. The `TextField` holds a
  text area where its `lines` is above 1, since React Aria has no prop
  for text on several lines. Given `bound`, the `TextField` hands what
  the user types to the binding, which submits it once the user pauses,
  and at once on Enter or as the user leaves the field, as `TextInput`
  did. A bound `NumberField` submits a number as the user presses Enter,
  leaves the field or steps the number by its buttons or the arrow keys,
  but not as the user pauses, unlike `NumberInput`, since a number
  passes through wrong ones as the user types, as 15 on the way to 150.
  So it drops a number that the user has not ended as its module
  unmounts. It submits only a number in its range and on its step, which
  the head block and the board option `n_rows` set to 1. It keeps a
  number outside them as the user typed it, through React Aria’s
  `commitBehavior` `"validate"`, and marks the number with the message
  of the browser’s own number input, in place of messages of core’s own.
  While it is `outdated`, it takes no `maxValue`, as `NumberInput` took
  no `max`. The `text()` and `number()` of `controls()` take React
  Aria’s names, such as `minValue` in place of `min`, and the handle
  that `number()` returns has `setMaxValue()` in place of `setMax()`.
  Core’s other text fields, in the forms of the Edit board plugin, in
  renaming a block or the board, and in the search of a table, draw with
  the `TextField` of the SDK too. The SDK also offers React Aria’s
  `Button`, with the starter kit’s `variant`, its `Modal`, `Dialog`,
  `DialogTrigger` and `Heading`, its `MenuTrigger`, `Menu`, `MenuItem`
  and `MenuSection`, with its `Keyboard` for an item’s shortcut, and its
  `Popover`, in core’s theme, after the starter kit. Its `Button` takes
  a ref as well, which holds the button’s element. React Aria draws
  every overlay of the SDK in a portal at the end of the page’s body.
  Core’s basic frontend draws its dialogs and its menus with them, in
  place of native dialogs that `showModal()` opened and lists of its
  own. An item of a storage control’s menu shows the control’s tooltip
  below its label and its shortcut at its right. A select in such a
  dialog opens its list above the dialog, so the select no longer draws
  its list in a layer of its own where a native dialog or popover holds
  it. The select draws its rows through React Aria’s `Virtualizer`,
  which puts on the page only the rows in view. Loading
  `@blockr/core/stubs` makes `happy-dom` measure and check numbers as
  these components need it to. The getters of `clientWidth` and
  `clientHeight` in `happy-dom` move to the prototype of `Element`, so
  that React Aria’s `Virtualizer` draws every row in a test. Setting the
  `min`, `max` or `step` of an input to `""` removes the attribute,
  which `happy-dom` would otherwise read as 0
  ([\#708](https://github.com/BristolMyersSquibb/blockr.core/issues/708),
  [\#801](https://github.com/BristolMyersSquibb/blockr.core/issues/801),
  [\#810](https://github.com/BristolMyersSquibb/blockr.core/issues/810)).

- Core registers board actions: what a user triggers from a menu, a
  button or a gesture, on the board, on one of its board objects or on a
  selection of them. A board action changes the board only through
  commands, and runs each batch as one undo step of the user. Core
  registers its own, and those that a plugin class lists in
  `boardActions`, as it registers the class with its commands, before
  every board opens. It refuses the whole class where one of its board
  actions has the ID of another, an empty `on`, `run` beside `quick` or
  `advanced`, or none of the three, and then opens no board. The call
  `core.boardActions.on(target)` gives the board actions that apply to a
  target: each whose `on` names the kind of the target, and whose
  `offers` passes for it or which has none. Core’s come first, then each
  package’s, in the order of the app’s plugins and as each class lists
  them. The call `core.boardActions.trigger(id, target, opts)` runs the
  batch that a board action’s `run` returns, with the commands that the
  caller’s `extend` adds at its end, as one step. It resolves once the
  batch has run, and rejects with the refusal, which goes to the
  caller’s `notifier` where it gives one. It runs nothing where `on()`
  leaves the board action out for the target. Where a board action’s
  `run` throws, rejects or returns no batch, core raises
  `board_action_failed` about the plugin whose class lists the board
  action, unless the caller’s `notifier` takes it, and `trigger()`
  rejects. Core’s own board actions are Copy block ID, which puts the
  block’s ID on the clipboard and raises `copy_failed` where the browser
  refuses, and Remove block, Remove link, Remove stack and Remove on a
  selection. Under the board lock, every one of them but Copy block ID
  fails its `offers`
  ([\#742](https://github.com/BristolMyersSquibb/blockr.core/issues/742)).

- The board option `show_conditions` is gone, with
  `new_show_conditions_option()` and the blockr option
  `show_conditions`, which gave its default. Which notifications reach
  the user is no longer a choice: core’s basic frontend shows every
  notification about a block on its card, and every notification about a
  plugin on the plugin’s section, whatever its severity. The pill of the
  errors starts open, as before, and the others start closed. A board
  that holds a value for `show_conditions` opens without it, and the
  warning `board_objects_dropped` names it
  ([\#773](https://github.com/BristolMyersSquibb/blockr.core/issues/773)).

- The call `core.boardActions.menu(target, opts)` opens the menu of a
  target at `opts.anchor`, with a row for each board action that `on()`
  gives the target, whichever package opens the menu. Core draws the
  menu with the `Menu` of the SDK: the rows of each category together,
  with a divider between two categories, in the order add, edit,
  clipboard, the categories of packages and remove, each row with its
  icon and its `detail` at its end, and the rows that remove in the
  theme’s danger color under the pointer, on the theme’s new danger
  background, `--bc-color-bg-danger`, which a frontend sets to restyle
  it. Picking a row closes the menu and runs the board action’s `run`,
  as `trigger()` does, or opens its quick action as the menu’s next
  level. A board action’s `quick` gives its quick action, a level of
  rows of the types `QuickLevel` and `QuickRow`, in which an item runs a
  batch or opens a further level at the same spot, a multi ticks its
  choices and applies them as the menu closes, and a text row refuses a
  value in place and submits it on Enter. Escape goes back a level, a
  level’s filter narrows its rows as the user types, with Enter picking
  the first row left, and a level that waits for a promise shows that it
  loads, or the message that the promise rejects with. Core runs the
  batch of a row with the caller’s `extend`, as one step. The call
  `trigger()` takes the element that the user triggered from, `el`, and
  opens the quick action of a board action with `quick` at `anchor`, or
  at the box of `el`. The keyboard’s focus returns to `el` as either
  menu closes. The caller of `menu()` may give `closed()`, which core
  calls once when the menu closes, whatever closed it, and at once if
  `menu()` opens no menu. So the “…” buttons of the cards of core’s
  basic frontend, and of the rows and the selection bar of the Edit
  board plugin, say in `aria-expanded` whether their menu is open. The
  `notifier` of `menu()` and of `trigger()` gets the board action with
  the notifications of a refused batch. Core’s board action Rename
  renames a block or a stack through a text row that holds the name, and
  core’s board actions that remove carry a bin as their icon. Core runs
  each menu by the same rules under the `CoreApi` for tests and draws
  none there, and the `menu()` of `stubCore()` opens the menu of a
  target, or gives the menu that is open, whose rows a test picks by
  their labels
  ([\#743](https://github.com/BristolMyersSquibb/blockr.core/issues/743),
  [\#960](https://github.com/BristolMyersSquibb/blockr.core/issues/960)).

- Core’s React SDK offers the rest of the form inputs of React Aria’s
  Tailwind starter kit, each in core’s theme, after its file in the
  starter kit, with the props of its part of React Aria and those that
  the starter kit adds. These are the checkbox group `CheckboxGroup`,
  the radios `RadioGroup` and `Radio`, the switch `Switch`, the toggle
  buttons `ToggleButton` and `ToggleButtonGroup`, the slider `Slider`,
  the select `Select`, which has no field to type into, with
  `SelectItem` and `SelectSection`, the search field `SearchField`, the
  tags `TagGroup` and `Tag`, the field of tokens `TokenField` with
  `Token`, the list box `ListBox` with `ListBoxItem`, the form `Form`,
  the button inside a field `FieldButton`, the drop zone `DropZone` and
  the command palette `CommandPalette`. The SDK also offers React Aria’s
  `FileTrigger`, `Autocomplete` and `useFilter()`, which draw nothing of
  their own, for a caller to compose with the others, as an
  `Autocomplete` with a `SearchField` narrows a `ListBox` or a `Menu`.
  The `Checkbox` of the SDK is React Aria’s too, and takes its label as
  its children, in place of `label`. Given `bound`, the checkbox, the
  switch and the toggle button edit a boolean, the radio group a string
  and the checkbox group an array of strings, each of which they submit
  at once. A toggle button group edits a string, or an array of strings
  where its `selectionMode` is `"multiple"`, which it submits at once
  too. A group of one leaves its state arg unset as the user unpicks its
  pick, unless it sets `disallowEmptySelection`. The `Select` submits as
  the `ComboBox` does: one pick at once, and several once, as its list
  closes. The groups of several and the `Select` build what they submit
  from the value that the host holds then, and keep the order of their
  items where `ordered`. The `Slider` edits a number, or an array of
  numbers where it has several thumbs, which it submits as the user lets
  go of a thumb, and never a number that it pulled into its range or
  onto its step. The `SearchField` submits as the `TextField` does, and
  at once as the user clears it, by its button or by Escape. An input
  shows a value that it lacks, a pick that none of its items holds or a
  number outside the slider’s range or off its step, as it is, marks
  itself invalid, and says below itself which values are not available,
  as “Not available: wt”, but not while it is `outdated`. So the
  `ComboBox` no longer writes “(not available)” into the text of such a
  value. A group and the `Select` draw no item for such a value, so the
  line of a group or a `Select` of several holds a button, Remove, which
  drops the values that its items lack, while the user drops it from one
  of one by picking an item. The slider shows such a number beside its
  label, with its thumb at the nearest end, and submits the number of a
  thumb that the user did not move as the value holds it. The
  `checkbox()` of `controls()` draws with the `Checkbox` of the SDK. The
  head block picks its direction, and the board option `dark_mode` its
  theme, with a `ToggleButtonGroup`. The merge block picks its join, the
  file browser its volume, and the picker and the Edit board’s links
  their input and their position with a `Select`. The search of the Edit
  board’s tables is a `SearchField`, whose button clears it, as Escape
  does, and the upload block takes a file that the user drops on it, in
  a `DropZone` around a `FileTrigger` with a `Button`. The forms of the
  picker and of the Edit board’s links and stacks are React Aria’s
  `Form`, and the button that clears the pick of a `ComboBox` is a
  `FieldButton`. Compressed, core’s vendor file grows from 177.5 KB to
  219.4 KB
  ([\#755](https://github.com/BristolMyersSquibb/blockr.core/issues/755),
  [\#781](https://github.com/BristolMyersSquibb/blockr.core/issues/781)).

- Core’s React SDK offers `NotificationList`, in which a UI shows the
  notifications that `useNotified()` gives it, in the message style of
  the design system of blockr.ui. The list holds an item for each
  notification, in the order given. Each item holds the notification’s
  severity in `data-severity` and its message as text. An error draws
  the theme’s danger text on a danger fill, with a subtle danger edge,
  and a warning draws the same in the warning colors. A message draws on
  the theme’s neutral fill, with its neutral border. Each item takes a
  font size of 13 pixels and a corner radius of 6 pixels. The caller
  names the list in `aria-label`, as “Errors”, and places it. Where no
  notification is given, the list draws nothing. The danger fill is the
  theme’s danger background, `--bc-color-bg-danger`. Core’s theme gains
  the variables of the warning fill and of the edges, named after the
  design tokens of blockr.ui: `--bc-color-bg-warning`,
  `--bc-color-border-danger-subtle` and
  `--bc-color-border-warning-subtle`. Their defaults mix the theme’s
  warning or danger border: at 10% for the warning fill, as the danger
  background does, and at 35% for the danger edge and 45% for the
  warning edge, as blockr.ui mixes its subtle borders
  ([\#788](https://github.com/BristolMyersSquibb/blockr.core/issues/788)).

- R sends the message of each condition in a reply, and the reason of an
  invalid or a waiting block, as plain text, without the ANSI escapes
  that cli adds where its colors are on. While R evaluates blocks, makes
  outputs and answers requests, cli writes without colors, and puts
  plain marks in their place, such as quotes around a file name. It also
  strips any escape that a message still holds. So no UI needs to remove
  escapes before it shows a message
  ([\#788](https://github.com/BristolMyersSquibb/blockr.core/issues/788)).

- Core’s React SDK offers React Aria’s table, trees and grid list, in
  core’s theme, after those of React Aria’s Tailwind starter kit:
  [`Table`](https://react-aria.adobe.com/Table), with `TableHeader`,
  `Column`, `TableBody`, `Row` and `Cell`,
  [`Tree`](https://react-aria.adobe.com/Tree) and `TreeItem`, the
  starter kit’s
  [`NavigationTree`](https://react-aria.adobe.com/NavigationTree), with
  `NavigationTreeItem`, `NavigationTreeItemContent`,
  `NavigationTreeItemLink`, `NavigationTreeSection` and
  `NavigationTreeHeader`, and
  [`GridList`](https://react-aria.adobe.com/GridList), with
  `GridListItem`, `GridListSection` and `GridListHeader`. Each takes the
  props of its part of React Aria, and none of them binds a value. None
  of them draws a frame of its own, so that none adds a frame inside the
  card or the panel that holds it. A column takes `align` as well, whose
  `"end"` lines the column’s heading up at its right edge, above a
  column of numbers. A row of a table, a grid list or a tree starts with
  a checkbox where the user selects rows, and with a button that drags
  it where its rows drag. The SDK also offers React Aria’s
  `useDragAndDrop` and its `DropIndicator`, which shows where a dragged
  row would land. The hook draws that indicator unless its caller’s
  `renderDropIndicator` draws another, since React Aria’s own has no
  style. Core’s table renderer draws a table output with the `Table` of
  the SDK, and looks, sorts and pages as before. The file browser block
  draws as file dialogs do, in one frame: a bar with a button that goes
  up a directory and the path down to the directory, above a `Table` of
  the SDK. The table lists the directory’s entries, the directories
  first, each with its icon, the size of a file and the time it changed
  last, and it highlights the block’s file. The user moves through the
  entries by the arrow keys and opens one by Enter, while the row `..`
  is gone. The request `list_dir` answers each entry with its name and
  the time it changed last, in UTC, and each file with its size in
  bytes, where it answered with names alone. Compressed with `gzip`,
  core’s vendor file grows from 214 KB to 252 KB, of which drag and drop
  takes 10 KB
  ([\#757](https://github.com/BristolMyersSquibb/blockr.core/issues/757)).

- Core has R make a block’s output only while the output is on screen,
  as far as core can tell, and mounts the renderer that draws the output
  only then. Evaluation is unchanged: R still evaluates every block that
  something demands, and only the output, which R makes from the block’s
  result, waits until it is on screen. The output is on screen while its
  element measures more than 0 by 0, as before, and while the `onScreen`
  of `CoreApi` holds what the element sits in, or is `null`, as where
  the frontend has said nothing. An output in the UI of a plugin, which
  a frontend places with `mountPlugin()`, sits in that plugin. An output
  on the page outside the UI of every other plugin sits on its block’s
  card or panel, so `onScreen` has to hold the block. Core cannot tell
  where an output outside the page shows, as one in a popover at the end
  of the page’s body, and asks for it as before. An output that core has
  drawn stays drawn as it leaves the screen, and core asks for a newer
  one once the output is back. A request of the output still has core
  ask for the output of the block’s revision, wherever its element
  measures more than 0 by 0, whatever `onScreen` holds. Under core’s
  basic frontend, core thus asks only for the outputs of the cards in
  the browser’s viewport, and under the dock only for those of the
  panels that the user sees. A card of core’s basic frontend keeps the
  room of its output while the output waits, so that nothing on the page
  moves as it draws. Loading `@blockr/core/stubs` makes the
  `IntersectionObserver` of `happy-dom` report every element that it
  observes as in view, so that core’s basic frontend counts every card
  on screen in a test
  ([\#802](https://github.com/BristolMyersSquibb/blockr.core/issues/802)).

- Core’s React SDK offers the rest of the overlays and the layout of
  React Aria’s Tailwind starter kit, in core’s theme, after the starter
  kit’s files. The overlays are the tooltip, `Tooltip` and
  `TooltipTrigger`, with React Aria’s `Focusable`, which makes an
  element that a UI draws itself the trigger, the dialog that asks,
  `AlertDialog`, the sheet, `Sheet`, the menu’s `SubmenuTrigger`, and
  the toasts, `ToastQueue`, `ToastRegion`, `Toast` and `ToastContent`.
  The layout is the disclosure, `Disclosure`, `DisclosureGroup`,
  `DisclosureHeader` and `DisclosurePanel`, the tabs, `Tabs`, `TabList`,
  `Tab` and `TabPanel`, the toolbar, `Toolbar` and `Separator`, the
  breadcrumbs, `Breadcrumbs` and `Breadcrumb`, the `Link`, the `Meter`
  and the `ProgressBar`. Each takes the props of its part of React Aria,
  and those that the starter kit adds, such as a meter’s `label`. The
  `Button` takes the look `"destructive"` too, in the danger color, and
  `aria-keyshortcuts`, which React Aria’s `Button` passes on to no
  element
  ([\#756](https://github.com/BristolMyersSquibb/blockr.core/issues/756)).

- Every overlay of core’s React SDK, the list of the select included,
  stacks at the `z-index` of a new variable of core’s theme,
  `--bc-z-index-overlay`, which is 1100 and which a frontend may set,
  and the toasts of the SDK one above. So a modal opens above the dock’s
  bar, its options sidebar and its toasts, and so does the list of a
  select in it. The modal took a `z-index` of 50 until now, and a
  popover the 100000 that React Aria writes on it
  ([\#756](https://github.com/BristolMyersSquibb/blockr.core/issues/756)).

- Core’s basic frontend draws with the new components of the SDK. Its
  toolbar is a `Toolbar`, with a `Separator` between the storage
  controls, undo and redo, and the board options. A storage menu inside
  another opens beside its row, where the menu showed it as a group of
  its items. The tooltips of a storage control, of the warning that the
  storage controls failed, and of the button of the select that clears
  are tooltips of the SDK, which the keyboard reaches too, in place of
  `title` attributes. A disabled storage button shows its tooltip as
  text after it, since React Aria shows no tooltip for a disabled
  control. A chip of the select of several whose text it cuts off shows
  the text whole in a tooltip. The groups of the stacks, the sections of
  the plugins and those of the Edit board plugin are disclosures, and
  the file browser block’s directory is breadcrumbs
  ([\#756](https://github.com/BristolMyersSquibb/blockr.core/issues/756),
  [\#976](https://github.com/BristolMyersSquibb/blockr.core/issues/976)).

- The toasts of core’s basic frontend are those of the SDK. A modal
  leaves them within reach, so they no longer move into a dialog that is
  open, and F6 moves the focus to them. While the pointer rests on the
  toasts or the focus is in them, every message’s toast waits, where
  only the toast under the pointer or the focus waited until now
  ([\#756](https://github.com/BristolMyersSquibb/blockr.core/issues/756)).

- Core’s React SDK offers React Aria’s dates and times in core’s theme,
  after those of React Aria’s Tailwind starter kit: the date field
  `DateField`, the time field `TimeField`, the date picker `DatePicker`,
  the date range picker `DateRangePicker`, the calendar `Calendar` and
  the range calendar `RangeCalendar`. Their parts of React Aria load
  with the others, in core’s vendor file, which holds every part of
  React Aria that the SDK offers. Each takes the props of its part of
  React Aria, the fields and the pickers take the `label`, `description`
  and `errorMessage` that the starter kit adds, and an input takes
  `bound` too. A bound input holds a date as `"2026-11-19"`, which R
  reads with [`base::as.Date()`](https://rdrr.io/r/base/as.Date.html),
  and a date with a time, where its `granularity` takes one, as
  `"2026-11-19 14:30:00"`, which R reads with
  [`base::as.POSIXct()`](https://rdrr.io/r/base/as.POSIXlt.html). It
  holds a time as `"14:30:00"`, and a range as
  `{ "start": …, "end": … }` of two such dates, which R reads as a named
  list. These are R’s own forms, so a block writes them into its code as
  they are, as `as.Date("2026-11-19")`. The string holds the time as the
  user picked it, and no time zone, so the block’s code names the zone,
  such as that of its data. A field submits what the user typed as the
  user leaves it or presses Enter. It submits a step of a segment by a
  key, such as the arrow up, at once, as the number field submits a step
  of its number, and a picker or a calendar submits a pick at once. Each
  submits only a value in its range. Where the state holds a value that
  does not read so, as `"2026-11-19T14:30:00"`, which
  [`base::as.POSIXct()`](https://rdrr.io/r/base/as.POSIXlt.html) reads
  as midnight, a bound input marks itself invalid and says below itself
  that the value is not available
  ([\#758](https://github.com/BristolMyersSquibb/blockr.core/issues/758)).

- Core’s React SDK offers React Aria’s colors, in core’s theme, after
  React Aria’s Tailwind starter kit: a field and a picker, `ColorField`
  and `ColorPicker`, the swatches, `ColorSwatch` and `ColorSwatchPicker`
  with `ColorSwatchPickerItem`, and the parts of a picker, `ColorArea`,
  `ColorSlider`, `ColorWheel` and `ColorThumb`. Each takes the props of
  its part of React Aria and those that the starter kit adds, such as
  `label`. The picker takes `isDisabled` too, which disables its button.
  Given `bound`, each input binds a color as a string of hex:
  `"#RRGGBB"`, as React Aria’s `color.toString("hex")` writes it, or
  `"#RRGGBBAA"` where the color is not opaque. A bound field submits as
  the user leaves it or presses Enter, and keeps the alpha of the color
  that it showed. A bound area, slider or wheel submits as the user lets
  go, and a bound swatch picker as the user picks a swatch. A bound
  picker submits as the user ends a change in one of its parts. Core’s
  vendor file holds the parts of React Aria that they draw with. The
  stack form of the Edit board plugin draws a stack’s color with a
  `ColorPicker` beside the `Checkbox` of the SDK, in place of the
  browser’s checkbox and color input. The picker’s popover holds the
  palette’s colors as swatches below the starter kit’s parts. The
  stacks’ table draws each stack’s color as a `ColorSwatch`, which a
  screen reader names by its color. Compressed with `gzip`, core’s
  vendor file grows from 295 KB to 318 KB
  ([\#759](https://github.com/BristolMyersSquibb/blockr.core/issues/759)).

- A board action’s `advanced` is its advanced action, which holds every
  option of the board action in a place with enough room. It is a module
  of the new type `AdvancedModule`, whose `render()` gets the element,
  `CoreApi`, the target, a signal and `done()`. Its `done()` runs a
  batch as one step of the user, with the caller’s `extend`, and ends
  the advanced action, or with no batch only ends it. Where the store
  refuses the batch, `done()` rejects with the refusal and the advanced
  action stays open, and the `notifier` of `done()` takes the
  notifications. Core opens a board action’s advanced action from its
  row in a menu, where the board action has no quick action or its
  `quick` gives no level for the target, and from `trigger()` on such a
  board action. It opens one from the open icon too: a button named
  “Show all options” at the top right of every level of the quick
  action, or an icon at the end of an item that gives `advanced`. Ctrl
  or Cmd with Enter does the same from the keyboard, as each icon’s
  tooltip says. The icon hands the advanced action the level’s `picked`
  or the item’s `advanced`, and the text in the level’s filter. Core
  shows the advanced action in the `advanced` that the caller of
  `menu()` or `trigger()` gives, or else in the frontend’s place, or
  else in core’s dialog, a modal dialog at least 420 pixels wide. The
  frontend’s place is the new `advanced` member of a frontend’s module.
  It gets the board action’s label as a title, the target, a `mount()`
  and a `close()`, and mounts the advanced action once. It returns the
  function that core calls once the advanced action ends. The place then
  closes. Core renders the advanced action once the work in which the
  place called `mount()` is done. It unmounts the advanced action once
  the work is done in which the place called `close()` or the cleanup
  that `mount()` returned. So a place may call them from a React effect.
  The call `core.boardActions.mountAdvanced(el, id, target, picked)`
  renders an advanced action in a plugin’s own room, where `done()` runs
  the batch and core renders the advanced action again. Core waits in
  the same way before it renders or unmounts what `mountAdvanced()`
  mounts. Where a board object that the target names leaves the board,
  core ends the advanced action, as a `done()` without a batch does. The
  `advanced()` of `stubCore()` gives the advanced action that core’s
  dialog shows, and `StubMenu` gains `openAdvanced()`, which clicks an
  open icon
  ([\#744](https://github.com/BristolMyersSquibb/blockr.core/issues/744),
  [\#961](https://github.com/BristolMyersSquibb/blockr.core/issues/961),
  [\#964](https://github.com/BristolMyersSquibb/blockr.core/issues/964)).

- Core registers its four board actions that add a block: Add block on
  the board, Append block and Prepend block on a block, and Insert block
  on a link. Prepend block applies only to a block with an input that no
  link feeds, and under the board lock none of the four applies. The
  quick action of each holds a filter and a row for each block class,
  under the heading of its category, with the class’s icon and its
  package. Those of Append block and Insert block list only the classes
  that have an input. Picking a row adds a block of the class in one
  step, with an ID that `core.mintId()` mints, the class’s name and a
  link. Append block links the block into the new block’s first input,
  and Prepend block links the new block into the block’s first input
  that no link feeds. Insert block puts the new block on the link. A new
  link carries the result of the block that the link comes from into the
  new block’s first input, and the link then comes from the new block,
  keeping its ID, its input and its place among the links. A link into a
  variadic block goes in without a name. The advanced action of each is
  the block picker, which gains a fourth mode, on a link. Opened from
  the open icon of a quick action, the picker starts its search from the
  text in the filter and takes the keyboard’s focus there. It mints the
  ID that the user leaves empty, runs nothing before the user submits
  it, and hands its batch to `done()`. Where the store refuses the
  batch, the picker says why below its button, wherever it shows. The
  Edit board plugin mounts the advanced action of Add block in its
  section of blocks through `mountAdvanced()`, in place of drawing the
  picker itself. The menu of a card of core’s basic frontend is core’s
  menu of the block, which the card opens through
  `core.boardActions.menu()`, in place of its own list of Rename, Add
  block before, Add block after and Remove. So it offers every board
  action on a block, those of packages too, and says Append block and
  Prepend block, as the menus of the dock and of the DAG do. Core shows
  the picker that the card’s menu opens in core’s dialog, and under the
  board lock the card’s menu offers Copy block ID
  ([\#745](https://github.com/BristolMyersSquibb/blockr.core/issues/745)).

- Loading `@blockr/core/stubs` makes every document of `happy-dom` an
  instance of the window’s `Document`, as in a browser. React Aria finds
  the focus within an element only where the root of the element is such
  an instance. So in a test, a popover or a dialog of the SDK that a
  pointer press opens no longer takes the focus from one of its elements
  that took the focus first, such as a search field with `autoFocus`
  ([\#818](https://github.com/BristolMyersSquibb/blockr.core/issues/818)).

- Core registers five more board actions, which create and edit a link
  or a stack, and put blocks into a stack. Create link applies to a
  block that a new link can join to another, and to the board where it
  holds such a block. On a block, its quick action lists the blocks that
  the block can send to and those that it can take from, by their names
  and IDs, and then asks for the input, where the block that the link
  goes into has several free ones. It lists only the links for which the
  preflight of `blockr.core-add_link` passes, and no menu offers it
  where none would be left. On the board, its row opens its advanced
  action at once. Edit link applies to a link, and its quick action
  offers Change source…, Move to input…, whose inputs that another link
  feeds swap the inputs of the two links, and, into a variadic block,
  Rename input…. Create stack applies to a block, to a selection that
  holds a block and to the board. Its quick action is a field that holds
  a name that no other stack has, which the user may change. Submitting
  it adds a stack of the blocks under that name, in a color that no
  other stack has. Edit stack applies to a stack, and its quick action
  gives the stack a color of the palette that no other stack has, or
  ticks the stack’s blocks. Add to stack,
  `blockr.core-add_to_stack_action`, applies to a block and to a
  selection that holds a block, where the board holds a stack that lacks
  one of the blocks. Its quick action lists those stacks, and the blocks
  join the one that the user picks, leaving the stack that held them.
  Under the board lock, all five fail their `offers`. Add to stack has
  no advanced action. The advanced actions of the other four are the
  forms of a link and of a stack, which the Edit board plugin drew until
  now, and which it now mounts through
  `core.boardActions.mountAdvanced()`. Each form runs nothing before the
  user submits it, and then hands its batch to `done()`, which runs it
  as one step of the user. So applying a form that edits, through its
  Apply button, takes one step, where the plugin’s forms took one for
  each command until now, as for renaming a stack and changing its
  blocks. A form that adds mints the new link’s or stack’s ID with
  `core.mintId()`. Where the store refuses the batch, the form says why
  below its button and keeps what the user gave. A row of the plugin’s
  tables turns into the form that edits its link or its stack, with a
  Close button, which closes it, as Escape does, while Escape in a
  select whose list is open closes the list alone. The form stays open
  in the row once the user has applied it, and shows the link or the
  stack as the board holds it then
  ([\#746](https://github.com/BristolMyersSquibb/blockr.core/issues/746),
  [\#826](https://github.com/BristolMyersSquibb/blockr.core/issues/826),
  [\#828](https://github.com/BristolMyersSquibb/blockr.core/issues/828)).

- Core’s board action Edit inputs, `blockr.core-edit_inputs_action`,
  edits the inputs of a block whose class has inputs. It has an advanced
  action alone, which lists the block’s inputs in their order, each with
  its source, as the dock’s actions sidebar does. On a block that is not
  variadic, each input of its class has a select of its source and a
  button that removes the source. On a variadic block, each link into
  the block is an input, with a select of its source, a field of its
  name and a button that removes it. The user drags an input into
  another order by its grip, with the pointer or from the keyboard, and
  a select below the inputs adds one. The advanced action runs nothing
  before the user applies the edits through its Apply button. It then
  runs them as one step of the user, which one undo takes back:
  `remove_link`, `change_link` and `add_link`, each at most once for
  each input. Where the user dragged the inputs of a variadic block into
  another order, a `change_link` for each input then puts it last, in
  that order. Where the store refuses the batch, the advanced action
  says why below its button and keeps what the user gave
  ([\#747](https://github.com/BristolMyersSquibb/blockr.core/issues/747),
  [\#828](https://github.com/BristolMyersSquibb/blockr.core/issues/828)).

- The rows of the Edit board plugin’s tables open the menus of their
  blocks, links and stacks, in place of their own buttons, which renamed
  and removed a block, and changed and removed a link or a stack. Each
  row ends in a “…” button, which opens the menu of its object through
  `core.boardActions.menu()`. So a row offers every board action that
  applies to its object, another package’s among them, as every other
  menu of the object does. A row shows the button only where
  `core.boardActions.on()` gives its object a board action, so under the
  board lock a row shows none unless another package’s board action
  applies. An advanced action that a row’s menu opens, such as the form
  of Edit link, shows in the row, which turns into the form in a cell
  across the row. The form now closes once the user applies it, as its
  `done()` ends the advanced action, and the keyboard’s focus goes back
  to the row’s button. Each row starts with a checkbox, which adds its
  object to `core.selection` or takes it out, and which shows whether
  the selection holds the object, whatever set it. The checkbox in a
  table’s header ticks every row of the page. While the selection holds
  a board object, a bar above the sections says how many it holds, with
  a “…” button that opens the menu of the selection and a button that
  clears the selection. An advanced action that the menu of the
  selection opens, such as the form of Create stack, shows below the
  bar. Where the store refuses a board action that one of these menus
  ran, the plugin says why in a banner below the table or the bar, until
  the user opens one of the menus there again. The reason starts with a
  sentence that names the edit: in the plugin’s own words for core’s
  board actions, as `Could not remove the stack "Input".`, and by its
  label for another package’s, as
  `Add to document failed for the block "Filter".` The tables draw with
  the `Table` of core’s React SDK
  ([\#783](https://github.com/BristolMyersSquibb/blockr.core/issues/783),
  [\#828](https://github.com/BristolMyersSquibb/blockr.core/issues/828)).

- An item of a quick action takes `checked`. It is true for the current
  pick and for a toggle that is on, and false for another pick and for a
  toggle that is off. So a quick action shows which direction a layout
  runs in, or whether snapping is on. Core’s menu draws a tick at the
  start of the item while `checked` is true, in a slot that the item
  keeps while `checked` is false, as it draws the choices of a multi.
  Assistive technology hears an item that gives `checked` as a checkbox
  of the menu, checked or not. Picking the item runs its `pick()`, as
  for any item. The `level()` of a `StubMenu` gives the item’s
  `checked`, so that a test reads which item is checked
  ([\#837](https://github.com/BristolMyersSquibb/blockr.core/issues/837)).

- The store’s `read()` gives the board that opening a JSON board’s text
  would give, and what opening it would drop, as the DAG’s Paste reads a
  copied board. It opens the text as `check()` does and holds nothing,
  so the board on the page stays as it is. The board it gives is
  migrated by the versions that the text records, and lacks what opening
  would drop. It rejects with the `StoreError` that would refuse the
  board. Unlike `check()`, it reads a text under the load lock as well,
  since the load lock fixes only which board the app shows. Through
  `CoreApi`, core first imports the migrations of the block classes
  whose older states the text holds, as it does before it opens a board.
  It now does so before `check()` as well, which until now checked such
  a board without migrating it
  ([\#835](https://github.com/BristolMyersSquibb/blockr.core/issues/835)).
  Where `read()` leaves anything out, core tells the user what through
  the warning `board_objects_dropped`, which it raises as a board opens
  as well. One sentence of the warning names the blocks that went, with
  the packages that the app lacks for them, as in
  `The blocks "Filter" and "Plot" were left out, since this app lacks the packages blockr.dplyr 0.1.4 and blockr.ggplot 0.2.0.`
  One sentence says which states of plugins went, and why, and one or
  two which values of board options went: those whose package the app
  lacks, with that package, and those that no package of the app
  defines. A last sentence names the other packages that the app lacks.
  Core raises the warning anew for each read. The warning of an opening
  board now takes the same form, with each sentence starting
  `The board opened without`. Both name each block by its name, which
  the `about` of a block’s record in `Dropped` now holds. The store now
  names a package that R did not load only where a block, a plugin’s
  state or a board option’s value on the board comes from it, so that a
  copied board that lists other packages, as the DAG’s Copy writes one,
  warns of nothing it does not hold. A caller that shows the warning
  itself passes a `notifier` in the options of `read()`, which then
  takes it in place of core
  ([\#878](https://github.com/BristolMyersSquibb/blockr.core/issues/878)).

- A plugin class may give `afterStep(board, before, plugin)` in its
  `state`. It returns the patches to the plugin’s state that follow from
  a step as a whole. The store calls it once the last delta of a step is
  in, after every step that changes the board, including an undo or a
  redo. It gets the board that the step leaves and the board that the
  step started from. The store applies what every class returns as one
  more delta of the step. It expands that delta through the `update` of
  each class and checks it as any other delta, so that the patches are
  undone, saved and announced with the step. So the DAG can place a
  block that a batch adds and then links by that link, which `update`
  has not seen yet as it is given the block’s delta. Every class gets
  the board that the step’s own deltas leave, so that what one class
  returns does not depend on the order of the app’s plugins. Where the
  step’s own deltas take no undo step, as those of a command with
  `undo: false`, the patches of `afterStep` take none either. The
  store’s `dryRun()` calls no `afterStep`, since the command registry
  plans each command of a batch on the board between the deltas of the
  step
  ([\#834](https://github.com/BristolMyersSquibb/blockr.core/issues/834)).

- An app draws the menus of board actions with a module of its choice,
  which the blockr option `board_action_menu` names by its ID, among the
  modules that the available packages offer. Core’s own menu is such a
  module, `blockr.core-board_action_menu`, which the option names unless
  the app names another, as
  `options(blockr.board_action_menu = "mykit-board_action_menu")` does.
  Core asks R for the option in the request for the blockr options of
  its scheduler, and loads the module as each board opens, once per
  page, while the page that R serves has the browser fetch it as the
  page loads. Where the option names no module by its ID, or a module
  that no package offers, that fails to load, that declares another
  major of core’s JS API or that has no `render()`, core opens no board
  and shows why in its place. The module’s default export is a
  `MenuModule`, whose `render({ menu, el, anchor })` draws an open menu
  at the anchor and returns what core calls as the menu closes. The open
  menu is an `OpenMenu`, whose `get()` gives the level that the menu
  shows, a `ShownLevel`, and whose `subscribe()` follows it. Its
  `pick()`, `openAdvanced()`, `tick()`, `type()`, `escape()` and
  `close()` pass on what the user does, which core runs by the rules of
  a quick action. Its members rely on no `this`, and `get()` returns the
  same object until the menu changes, so that a module in React reads
  the menu with `useSyncExternalStore()`. As a menu closes, core gives
  the keyboard’s focus back to the element that the user triggered the
  menu from, as core’s menu did itself until now. Where the module
  throws as it draws a menu, core closes the menu and raises
  `module_failed`. The types `MenuModule`, `OpenMenu`, `ShownLevel` and
  `ShownRow` come from `@blockr/core`. The stubs, `@blockr/core/stubs`,
  give in `menuModuleTests()` the tests that a package runs against its
  own module. Each opens a menu through the module, finds the parts of
  the menu by their ARIA roles and names, does what a user does, and
  checks what core ran, and core runs them against its own menu. Core’s
  runtime no longer holds core’s menu, whose module takes 5.0 KB
  compressed
  ([\#829](https://github.com/BristolMyersSquibb/blockr.core/issues/829)).

- Roles name the edits that callers rely on, each of which one board
  action plays in each app, so that an app may swap one of core’s board
  actions for one drawn with another UI kit, and every caller that
  triggers or mounts the role meets the app’s pick. A role, of the type
  `Role`, has an `id` that names no package, as `append_block_role`, its
  targets in `on`, its `default` board action, one of the board actions
  of the role’s class, and `advanced` where callers mount the advanced
  action of the board action that plays it. What that board action does
  is the role’s contract, which core trusts and does not check. Core
  defines a role for each of its board actions but Copy block ID, which
  names it in the new member `role` of `BoardAction`, and a plugin class
  lists roles of its own in the new member `roles`, beside
  `boardActions`. In each app, one board action plays each role: the one
  that the blockr option `board_actions` picks for it, as
  `options(blockr.board_actions = list(append_block_role = "mykit-append_block_action"))`
  does, or else the role’s default. Core checks that board action: it
  names the role, its `on` names the role’s targets alone, and it has an
  advanced action where the role has `advanced`. Core refuses the whole
  class where one of its roles breaks a rule, as where another package
  gives a role of its ID, naming both packages, or where the role’s
  default fails that check, and then opens no board. Once every module
  is registered, core checks the app’s picks, and where a pick of
  `board_actions` fails the check, or names a board action or a role
  that no package registers, core opens no board and shows why in its
  place. A menu offers only the board action that plays a role, in the
  place of the role’s default. The calls `core.boardActions.trigger()`
  and `mountAdvanced()` take a role’s ID in place of a board action’s,
  and act on the board action that plays the role, while they run
  nothing for the ID of a board action that names a role that it does
  not play. The Edit board plugin mounts its forms that add a block, a
  link and a stack by the IDs of `add_block_role`, `add_link_role` and
  `add_stack_role`. So it shows the form of the board action that the
  app picks for each of those roles. Opened on a block, the form of
  Create link names that block in a line, as `A link from "Scatter".`,
  in place of the select of the end at that block, and offers a select
  of the other end alone. Opened on a block or a selection, the form of
  Create stack names their blocks in a line in place of the select of
  blocks, since the new stack takes exactly those blocks
  ([\#825](https://github.com/BristolMyersSquibb/blockr.core/issues/825),
  [\#830](https://github.com/BristolMyersSquibb/blockr.core/issues/830)).

- Core opens no board where the module of a plugin class or of a board
  option fails, and the page shows why in place of the board. A module
  fails where it fails to load, declares another major of core’s JS API
  or has no default export. It fails as well where the store refuses the
  plugin class or the board option that it defines, where a board action
  or a role of the class breaks a rule, and where the command registry
  refuses a command of the class. The page names each module that
  failed, with its package, on a line of its own. Saving a board that
  opened without such a module would lose what the board holds for the
  module’s plugin or board option, such as the DAG’s positions. The
  `CoreApi` for tests, `stubCore()`, rejects in the same way, so that a
  package’s test fails at once where one of its modules breaks a rule
  ([\#847](https://github.com/BristolMyersSquibb/blockr.core/issues/847)).

- A target may name an input of a block, as
  `{ block: "b", input: "y" }`, which is no board object, since the
  store holds no inputs. The input `""` names the next place of a
  variadic block, where the quick actions below put a link last among
  the block’s links, without a name. Core hands an input’s target only
  to a board action whose `on` names `"input"`, which a role’s `on` may
  name too. Prepend block applies to an input that no link feeds, and
  adds a block that feeds that input. Create link applies to such an
  input too, and its quick action lists the blocks that can feed the
  input without closing a cycle. So `prepend_block_role` and
  `add_link_role` take inputs among their targets, and a board action
  that an app picks to play one of them names inputs in its `on` too.
  Opened on an input, the block picker and the form of Create link name
  the input in a line, as
  `The new block feeds the input "y" of "Merge".` and
  `A link into the input "y" of "Merge".`, in place of the field of the
  input. Where a new link goes into a variadic block, as on its next
  place, the block picker before the block and the form of Create link
  ask for the link’s position among the block’s links beside the name of
  its input, since the block takes its links by their order and by their
  names, as [`base::rbind()`](https://rdrr.io/r/base/cbind.html) takes
  its arguments
  ([\#827](https://github.com/BristolMyersSquibb/blockr.core/issues/827)).

- A plugin class gives `update`, `afterStep` and `migrate` inside its
  `state`, beside the schema and the default of the plugin’s state, as
  in `state: { schema, default, update }`. The store calls them only for
  a plugin whose state the board holds. Until now a class gave them
  beside `state`, so a class without state could give them too, and the
  store never called them. The store refuses a class that gives one of
  them outside its `state`, and core then opens no board
  ([\#670](https://github.com/BristolMyersSquibb/blockr.core/issues/670)).

- Every block class in an app’s block registry comes from a
  registration: its package’s listing, or the block registry of the
  process, where
  [`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  puts it. As
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  builds the app, R registers the class of each block on the board that
  the registry lacks from that registration, with the name and the other
  metadata that it gives, where it made up a name and an empty
  description before. The app offers these classes like those of its
  `blocks`, so that a user can add a block of any class that the board
  shows. A board with a block of a class that nothing registers stops
  the app, naming the block and the class, so a script registers a class
  that it defines itself before it serves a board with a block of the
  class. Core lists its static and fixed blocks with their metadata, so
  that an app offers them unless its `blocks` leaves them out
  ([\#666](https://github.com/BristolMyersSquibb/blockr.core/issues/666)).

- The IDs of block classes, plugin classes, renderers, the modules that
  packages offer each other, commands and board actions hold their
  package and their ID within the package apart, as `{ package, id }`,
  where they joined the two as `{pkg}-{id}`. So nothing takes an ID
  apart, two packages may give classes, commands or board actions of one
  ID, and a block class’s ID may hold a `-`. A board option’s ID and a
  role’s ID name no package, as before. A JSON board names a block’s
  class as `{ "package": "blockr.core", "id": "head_block" }`, with a
  package of `null` for a class that an app script defines, and holds
  the state of its plugins by package and then by the ID of each one’s
  class. R’s reply to `hello` lists the block registry and the app’s
  plugins as arrays of entries, each with its `package` and its `id`,
  the plugins in the order of the rows that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  takes, and the modules that packages offer each other by package and
  then by ID. A renderer, an evaluation’s recipe, and the requests of
  block classes, plugins and renderers name their IDs the same way. In
  R,
  [`list_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  gives rows of `package` and `id`, as
  [`available_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  does,
  [`registry_id_from_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  and
  [`plugin_class_id()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  give `list(package = , id = )`,
  [`unregister_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  takes such rows or one registry ID,
  [`create_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  takes the class’s package in `package`, and
  [`board_plugins()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  gives a board’s plugins by package and then by the ID of each one’s
  class. For packages, R exports
  [`pkg_id()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/pkg_id.md),
  which makes such an ID,
  [`is_pkg_id()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/pkg_id.md),
  which checks one as the client’s `core.id()` does, and
  [`pkg_id_label()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/pkg_id.md),
  which names one as core’s messages do, as `head_block of blockr.core`.
  A renderer holds its `package` and its `name`, without an ID of its
  own. In the client, core makes one object for each pair of a package
  and an ID, so that `===`, a `Set` and a `Map` compare IDs as they
  compare strings, and `core.blockRegistry()` and
  `core.plugins.appPlugins()` are maps by ID. Every function of core’s
  takes an ID as such an object, and a package gets the object for a
  pair from `core.id()`, as `core.id("blockr.dock", "dock_plugin")`, or
  a block’s UI from its host’s `id()`. Only JSON holds an ID as a plain
  record, as a JSON board does, and so does a plugin’s state, which a
  package turns into objects with `core.id()` as it reads it. The type
  `Id` is a `Json` as well, since the object serializes as the record,
  so that code puts one where JSON goes, as in a command’s args. A
  plugin names its own steps by the ID of its class, which an origin may
  be beside a string, so that `store.undo()` and a reader of the store’s
  changes find the plugin by `===`. For a package’s tests,
  `@blockr/core/stubs` exports `id()`, which gives the objects that its
  stubs give. For code that gets no `core`, such as a plugin’s code that
  reads its state, `@blockr/core/ids` exports `idText()`, which names an
  ID as core’s messages do, and `isIdRecord()`, which checks a plain
  record as `core.id()` does. The page’s import map serves it, as it
  serves the controls. A plugin class’s module defines its commands and
  its board actions by their IDs alone, and core registers them under
  the package of the class. A batch names each command by its ID, as
  `{ id: core.id("blockr.core", "add_block"), args }`,
  `core.boardActions.trigger()` takes a board action’s ID or a role’s
  ID, a string, and a role’s `default` names a board action of its own
  class by its ID alone. The blockr options `board_actions` and
  `board_action_menu` name a board action and a module as
  `list(package = , id = )`. A patch names a plugin by two segments of
  its path, as `/plugins/blockr.dag/dag_plugin/positions/a`
  ([\#883](https://github.com/BristolMyersSquibb/blockr.core/issues/883)).

- Core draws its UIs with the components of blockr.ui, which it imports,
  pinned at `BristolMyersSquibb/blockr.ui@js-state`, and drops its own
  copy of the kit. Core’s React SDK, `@blockr/core/react`, holds the
  hooks and the helpers alone, and `useValue()` returns blockr.ui’s
  `Bound`. A module imports the inputs, the overlays and the other
  components from `@blockr/ui`, where `Stack` is `FormLayout`. The entry
  `@blockr/core/controls` no longer exports `styles`, the classes of
  core’s inputs and buttons, since those are blockr.ui’s now. Tests act
  on the components through the helpers of `@blockr/ui/stubs`, which
  `@blockr/core/stubs` loads. Core’s build preset, `@blockr/core/build`,
  extends the preset of blockr.ui, so a module’s imports of `@blockr/ui`
  and of React Aria’s three packages stay imports too, while
  `staticImports()` and the vendor check come from `@blockr/ui/build`.
  Core’s stylesheet builds with blockr.ui’s preset under the prefix
  `bc`, so that its classes read blockr.ui’s theme variables, and core’s
  Tailwind theme goes, but for the colors of statuses and categories.
  React, React DOM and React Aria leave core’s vendor file for the files
  of blockr.ui
  ([\#866](https://github.com/BristolMyersSquibb/blockr.core/issues/866)).

- R puts the entries of blockr.ui into the page’s import map beside
  core’s, and blockr.ui’s stylesheet on every page ahead of core’s. The
  board option `dark_mode` sets the attribute `data-bk-mode` on the
  page’s root, in place of `data-bc-theme`, and the page’s
  `color-scheme` tag takes `light dark`
  ([\#866](https://github.com/BristolMyersSquibb/blockr.core/issues/866)).

- The new generic
  [`frontend_theme()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  returns a frontend’s theme, as
  [`blockr.ui::new_blockr_theme()`](https://bristolmyerssquibb.github.io/blockr.ui/reference/new_blockr_theme.html)
  makes it, with the values of the theme variables that the frontend
  wants its own. Its method for `frontend_plugin` returns a theme with
  no values, so a frontend that keeps every default of blockr.ui, as
  core’s basic frontend does, needs no method of its own
  ([\#866](https://github.com/BristolMyersSquibb/blockr.core/issues/866)).

- Core takes its icons from Lucide, through `@blockr/ui/icons`, and
  draws them with blockr.ui’s `Icon`, in place of the icons that it drew
  itself. Its board actions write theirs as SVG markup with
  `iconMarkup()`. The board actions that add show what they add: a box
  for a block, a link for Create link, and layers for Create stack and
  for Add to stack. Before, each of them showed the same plus, so a
  block’s menu showed no difference between Append block, Create link
  and Create stack
  ([\#871](https://github.com/BristolMyersSquibb/blockr.core/issues/871)).

- Each method of
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  takes the app’s theme in `theme`, as
  [`blockr.ui::new_blockr_theme()`](https://bristolmyerssquibb.github.io/blockr.ui/reference/new_blockr_theme.html)
  makes it. A block that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  serves alone draws in the app’s theme too. The argument defaults to
  the blockr option `theme`, and to a theme with no values where nothing
  sets the option. Only an R option sets the blockr option, since an
  environment variable gives a string. Each method refuses a `theme`
  that is not a theme, naming what it got.

- The methods of
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  for a board and for a path call
  [`frontend_theme()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  on the app’s frontend, and stop the app, naming the frontend, where
  the method returns anything but a theme. R writes the rules of the
  frontend’s theme and then those of the app’s theme into the page’s
  head, after blockr.ui’s stylesheet. So the page draws in both themes
  from the first paint, its loading note included, and the app’s values
  win over the frontend’s. For each font of the two themes, R serves the
  font’s file and writes its face with `font-display: swap`. R also
  names the file in the page’s head, so that the browser fetches it as
  the page loads. A font that R cannot write or serve stops the app,
  such as one whose file does not exist
  ([\#868](https://github.com/BristolMyersSquibb/blockr.core/issues/868)).

- Core’s React SDK, `@blockr/core/react`, holds what draws nothing: the
  hooks over the hosts, `reactModule()` and `outputRenderer()`. The
  component `NotificationList` moves to the new entry
  `@blockr/core/components`, which holds what core draws, and which the
  page’s import map names beside core’s other entries
  ([\#869](https://github.com/BristolMyersSquibb/blockr.core/issues/869)).

- Core’s runtime and the modules of its board options import neither
  React, blockr.ui’s components nor React Aria up front. Core loads its
  dialog, the forms of its board actions and the UIs of `n_rows` and
  `dark_mode` from one file as it first draws one of them, and the card
  of a single block that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  serves from another as it draws the card. So a page loads blockr.ui’s
  components and React Aria only once something draws with them
  ([\#869](https://github.com/BristolMyersSquibb/blockr.core/issues/869)).

- Core’s components, `@blockr/core/components`, offer the block icon of
  a block class, `BlockIcon`, and the status dot of a block,
  `StatusDot`, so that every plugin that draws a block draws them alike.
  Each plugin places them itself, as core’s basic frontend puts the dot
  on the block icon’s lower right corner in its cards, in place of the
  status badge that they showed. The block icon is a square in the color
  of the class’s category, tinted behind the class’s icon, at 32, 24, 20
  or 16 pixels, and names the class in a tooltip where the plugin asks
  for one. The dot shows the block’s status, filled or as a ring, in the
  theme variable that core maps the status onto, with a tooltip that
  says what the status means. It reads `failed` while an error about the
  block’s output concerns the block, unless the block is `stale`.

- Each category that
  [`suggested_categories()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  lists has a color of core’s, the same in both modes, and any other
  category takes the color of `uncategorized`. An app sets colors of its
  own through the blockr option `category_colors`, a character vector of
  colors named by their categories, which only an R option sets. R
  writes the colors into the page’s head as CSS variables, as
  `--bc-color-category-input`, and core’s stylesheet no longer holds
  colors of statuses or categories
  ([\#870](https://github.com/BristolMyersSquibb/blockr.core/issues/870)).

- A board option whose definition has `scope: "user"` keeps its value
  with the user. The board holds its value while the page runs, and
  every reader reads it there, as for any board option, but no file
  saves it, and a board that holds one opens without it, naming it. The
  client keeps the user’s pick in the browser’s local storage instead,
  so that it holds for every board that they open in that browser.
  Whatever sets the value, the board option’s UI, a command or the
  assistant, sets the user’s pick, while a default that core puts on the
  board sets none. As each board opens, core puts the user’s pick on it
  in place of the default. Core’s `dark_mode` keeps its value with the
  user, so
  [`new_dark_mode_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  takes no value, and an app sets the default through the blockr option
  `dark_mode`. R writes into the page’s head a line that sets
  `data-bk-mode` before the page first paints, from the user’s pick,
  else the blockr option `dark_mode`, else the mode that the user’s
  system prefers, so that core’s loading note draws in the page’s mode
  too
  ([\#867](https://github.com/BristolMyersSquibb/blockr.core/issues/867)).

- A board option is named by the package that lists it and its ID within
  that package, as `{ package, id }`, as block classes, plugin classes,
  renderers, modules, commands and board actions are
  ([\#883](https://github.com/BristolMyersSquibb/blockr.core/issues/883)).
  So two packages may each list a board option of one ID, where R
  stopped every app served from a library that held two such packages. A
  board and a JSON board hold the values of board options by package and
  then by ID, as `{ "blockr.core": { "n_rows": 50 } }`, and a JSON board
  no longer records a package beside each value. R’s reply to `hello`
  lists the board options the same way, and names the board options that
  a block class, its requests, its output families and a plugin read by
  their IDs, as `{ "package": "blockr.core", "id": "n_rows" }`. A
  request and an output carry the values of the board options that they
  read by package and then by ID, and an output family gets them so in
  `options`, as `options$blockr.core$n_rows`. A board option’s request
  names the board option by its ID. In the client, a board option’s ID
  is an `Id`. A delta names a board option by its ID where it sets a
  value, as `set: [{ id, value }]`, and where it removes one, as
  `unset: [id]`. The args of `set_option`, `core.options.value()`,
  `core.mountOption()`, a host’s `option()`, a notification’s
  `{ option }` and what the store drops name a board option by its ID as
  well, while `core.options.registered()` is a map by ID. An output host
  gives `id()`, as a block’s host does, so that a renderer names the
  board options that it reads. The test helper `stubCore()` takes a
  board option’s module in `offered`, by package and then by ID. In R,
  [`new_board_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  takes the package that lists the board option in its new argument
  `package`, which defaults to the package that the constructor calling
  it lives in, so a package’s constructors need no change. The function
  [`board_option_id()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  gives `list(package = , id = )`,
  [`board_option_ids()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  a list of them and
  [`board_option_values()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  the values by package and then by ID, and a set of board options has
  no names. A board option’s class is `board_option` alone, and the
  generics `board_option_version()` and `board_option_requests()` are
  gone. A package gives a board option’s version and its requests in the
  board option’s entry of its `._BLOCKR_MODULES_`, as `version` and
  `requests` beside its `module`
  ([\#914](https://github.com/BristolMyersSquibb/blockr.core/issues/914)).

- Core registers two more board actions on a block and on a selection:
  Move to stack, `blockr.core-move_to_stack_action`, and Remove from
  stack, `blockr.core-remove_from_stack_action`. Both apply where a
  stack holds one of the blocks, while Add to stack now applies only
  where no stack holds one of them. So the menu of a block in no stack
  offers Add to stack, and the menu of a block in a stack offers Move to
  stack and Remove from stack. A selection that holds a block in a stack
  counts as one in a stack, whatever else it holds. Move to stack lists
  the board’s stacks as Add to stack does, leaving out a stack that
  holds every one of the blocks already. The stack that the user picks
  keeps the blocks that it holds already in their places, and takes the
  others at its end, out of the stacks that held them. Move to stack
  shows the layers of a stack, as Add to stack does. Remove from stack
  asks nothing, and takes the blocks out of their stacks in one step.
  Each plays a role of its own, `move_to_stack_role` and
  `remove_from_stack_role`, and both fail their `offers` under the board
  lock
  ([\#921](https://github.com/BristolMyersSquibb/blockr.core/issues/921)).

- Core sends a request of any of the app’s plugins through
  `core.request()`, whether or not a board is open, since R answers it
  either way. So the `load()` of the app’s storage plugin can ask R as
  the page starts, before core opens the board. The storage plugin of
  blockr.storage asks R there which backend to use. A request sent
  before the board opens still resolves once the board has opened. While
  no board is open, core refuses a request that reads blocks, since no
  board holds them
  ([\#923](https://github.com/BristolMyersSquibb/blockr.core/issues/923)).

- Core ships to packages the helpers that the dock and the assistant
  copied, so that each package uses core’s in place of a copy of its own
  ([\#722](https://github.com/BristolMyersSquibb/blockr.core/issues/722)).
  The new entry `@blockr/core/util` holds core’s general helpers:
  `own()`, `isObject()`, `jsonEqual()`, `errorMessage()`, `asError()`,
  `listing()`, `asNumber()` and `asLogical()`. The page’s import map
  serves it, so that every module imports the one copy, core’s runtime
  too. Given a `Json`, `isObject()` narrows it to an object of `Json`.
  Core’s React SDK exports `useHistory()`, which follows whether the
  store’s history holds a step to undo and one to redo, and
  `runCommand()`, which runs a command or a batch as an edit of the user
  and resolves whether it ran. Core’s components export `NameField`, the
  field that renames in place, with which core’s basic frontend renames
  the board. It refuses an empty name on Enter, saying why below itself,
  and ends no edit on an Enter or an Escape that ends the composition of
  an input method. Neither Enter nor Escape goes on to a menu or a
  dialog that holds the field. Its `onDone()` says whether the keyboard
  ended the edit, so that the caller gives the focus back to the control
  that opened the field. Core’s toolbar does so for Rename, where the
  focus fell to the page’s body until now.

- The function `reactModule()` makes the `ui` of a plugin class as well,
  since it hands its component every argument of `render()` but the
  element: `host` and `signal` for the UIs of block classes and board
  options and for renderers, and `core`, `plugin` and `signal` for a
  plugin’s `ui`. So a plugin’s `ui` is `reactModule(Panel)`, as core’s
  Edit board plugin’s is, where it wrote the React root by hand
  ([\#722](https://github.com/BristolMyersSquibb/blockr.core/issues/722)).

- Core’s general helpers, `@blockr/core/util`, hold `download()` and
  `pickFile()` as well, with which the Save and the Open of core’s
  storage plugin move a board’s file between the page and the user’s
  disk. The function `download()` has the browser download a text as a
  JSON file of the name given, or a blob as it is, such as a zip file.
  The function `pickFile()` asks the user for a JSON file, and resolves
  with its text, or with null where the user picks none. So another
  storage plugin, such as blockr.storage’s, uses core’s helpers in place
  of copies of its own
  ([\#957](https://github.com/BristolMyersSquibb/blockr.core/issues/957),
  [\#982](https://github.com/BristolMyersSquibb/blockr.core/issues/982)).

- R’s reply to `hello` says which of the app’s plugins R runs as the
  frontend and which as the storage plugin, as `"frontend": true` and
  `"storage": true` in the plugin’s entry. R tells them by whether the
  plugin’s class extends `frontend_plugin` or `storage_plugin` in R.
  Core opens no board where the class of one of the app’s plugins has
  `frontend` or `storage` and R does not run its plugin as such, or the
  other way around, and the page names the module that defines the class
  with its package. Until now, a package whose two sides disagreed got
  no error: the page drew with whichever of two frontends came first in
  the app’s rows, showed the controls of whichever of two storage
  plugins came first, or showed no storage controls. The test helper
  `stubCore()` refuses such a class too, so a test that writes R’s reply
  by hand says `frontend: true` in the entry of a frontend that it puts
  in place of core’s basic frontend, and `storage: true` in that of a
  storage plugin
  ([\#950](https://github.com/BristolMyersSquibb/blockr.core/issues/950)).

- Every frontend draws the storage controls, binds its shortcuts and
  shows its toasts in one way, through what core ships to packages,
  where only core’s basic frontend held that code until now. Core’s
  React SDK exports `useStorageControls()`, which gives the storage
  controls of the app’s storage plugin, and draws its component again
  whenever `subscribe()` calls back or the board changes. Beside it come
  `storageControls()`, which reads the controls afresh,
  `buttonsFromControls()` and `runButton()`. The React SDK also exports
  `bindShortcuts()`, which binds undo, redo and each button that a
  frontend gives it to their shortcuts, `UNDO_SHORTCUTS`,
  `REDO_SHORTCUTS` and the button’s `shortcut`. Core’s components export
  `createToasts()`, which makes a toast of each notification that a
  frontend’s rule picks, in blockr.ui’s queue of toasts, and closes the
  toast as core withdraws its notification or the rule stops picking it.
  With it come `concerned()`, which names what a toast’s notification
  concerns, and `isReload()`, which says whether the toast offers to
  reload the page. Core’s general helpers export `matchesShortcut()`,
  `ariaShortcuts()`, `shortcutLabel()` and `onMac()`, which read a
  shortcut as core writes one, such as `Mod+S`. If a storage plugin’s
  `controls()` or `subscribe()` throws, `useStorageControls()` gives why
  as `failure`: an error that names the plugin and keeps what the
  plugin’s code threw as its cause. The page’s log gets the error once,
  and core’s basic frontend shows it in place of the controls. Until
  now, the controls stayed on the page if `subscribe()` threw, and no
  longer followed the plugin
  ([\#717](https://github.com/BristolMyersSquibb/blockr.core/issues/717)).

- The table renderer and the tables of the Edit board plugin draw one
  pager under a table. The pager sits in a navigation landmark, and says
  which rows the page holds of how many, as “Rows 11–20 of 1,234”. That
  text is a polite live region, so a screen reader reads it out once the
  user has moved to another page. If the table has more than one page,
  or if its size is unknown and the page is full, the pager draws the
  buttons to the page before and the page after. Between them, the pager
  shows the page’s number, as “Page 2 of 124”. If the size of the table
  is known and one page holds every row, the pager says how many rows
  there are, as “7 rows”. Until now, the pager of the Edit board
  plugin’s tables did not show for a single page, wrote its counts
  without separators and did not name the page. The renderer’s pager did
  not sit in a landmark or in a live region
  ([\#718](https://github.com/BristolMyersSquibb/blockr.core/issues/718)).

## blockr.core 0.1.4

- Restoring a board no longer requires each object to come back with
  exactly the classes saved for it, only as the same kind of object: the
  last saved class with a `blockr_deser()` method of its own, such as
  `block` for any block. A package can therefore rename or drop classes
  of its blocks without breaking saved boards, where until now a block
  that lost a class it was saved with failed to load
  ([\#379](https://github.com/BristolMyersSquibb/blockr.core/issues/379)).

- Board options carry a label, the name a UI can show an option by
  outside its own `ui`, such as in a list of options. It is set by the
  `label` argument of
  [`new_board_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md),
  which defaults to the ID in sentence case (“Data dir” for `data_dir`),
  stored like the category and read by `board_option_label()`. Core’s
  own option constructors take a `label` argument too and name their
  input by it, so each name is written once. A saved board keeps the
  labels of its options
  ([\#374](https://github.com/BristolMyersSquibb/blockr.core/issues/374)).

- The extra arguments of
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  for a board now reach `blockr_app_ui()` as well as
  `blockr_app_server()`, so a board subclass can take an app-level
  argument, such as a navbar, in both methods. Breaking for front-ends:
  a `blockr_app_ui()` method that forwards its `...` into the returned
  UI now gets the arguments an app passes for the server as well, and
  has to tell them from its own
  ([\#380](https://github.com/BristolMyersSquibb/blockr.core/issues/380)).

- The `...args` argument of a variadic block’s server is now a
  `reactives::reactive_exprs()` collection rather than an internal
  class. Reading an input with `...args[[1]]` or `...args$x` still
  returns its data, and
  [`base::names()`](https://rdrr.io/r/base/names.html) and
  [`base::length()`](https://rdrr.io/r/base/length.html) read as before,
  while `...args[1]` returns the input’s reactive and
  `reactives::as_values(...args)` the data of every input. Breaking for
  a block server that calls `as.list(...args)`, which now returns the
  inputs’ reactives rather than their data, or that writes a value into
  `...args`, which is now an error
  ([\#361](https://github.com/BristolMyersSquibb/blockr.core/issues/361)).

- The `trim_rv()` export is gone. It removed a key from a
  `reactiveValues()` object by reaching into shiny’s internals, while a
  collection from the `reactives` package, such as
  `reactives::reactive_vals()`, drops one with `x[key] <- NULL`
  ([\#361](https://github.com/BristolMyersSquibb/blockr.core/issues/361)).

- Evaluation demand is now one multi-owner set rather than two channels.
  The front-end’s per-block `required` channel is gone: the blocks it
  needs evaluated are held `eager` under an owner label, like any other
  consumer’s. Core no longer distinguishes a front-end’s demand from a
  code export’s, and because no owner overwrites another’s set, it
  cannot silently become multi-writer the way `required` did. A board is
  eager by default and turns lazy only when a front-end says so: its
  callback returns `eager(owner, blocks)`, and core seeds `blocks` as
  that owner’s eager set as it runs the callbacks, before the first
  flush decides what to construct – which no board update can do, since
  a payload applies at the end of the flush it is written in. Where no
  callback returns one the board stays eager, so a consumer holding one
  block eager cannot park every other block. The `visibility` bundle
  handed to callbacks keeps its per-block `visible` and `frozen`
  channels, and reporting paint on `visible` is unchanged. Breaking for
  any front-end that drives `visibility$required`
  ([\#321](https://github.com/BristolMyersSquibb/blockr.core/issues/321)).

- A block out of the eval set now reports what its last check found, and
  the `dormant` status goes. It used to read `dormant` whether its last
  run still held, failed, found it could not run, had been overtaken by
  an edit or had never happened, so a consumer could not tell which
  parked blocks needed a run. A check runs a needed block or finds that
  it cannot run, and records what it read – the block’s expression,
  state and eval trigger, which blocks feed its data inputs and what
  each of those held – together with the status it reached and the
  result it left. A parked block reads that status (`ready`, `failed`,
  `waiting` or `unset`) while nothing the check read has changed,
  `stale` once something has, and the new `unevaluated` without a check,
  which also covers a block that is not built yet. Code that matches on
  `dormant` has to read these instead. The upstream half of the old
  `stale` check skipped any upstream that was itself parked, so a block
  lost its `stale` flag as soon as the upstream that changed was parked
  again, and a link removed from under it, or re-routed to another
  parked block, went unnoticed
  ([\#362](https://github.com/BristolMyersSquibb/blockr.core/issues/362)).

- A parked block’s result is now the one its last check left, where it
  used to be `NULL`, so it goes with the status the block reports
  ([\#363](https://github.com/BristolMyersSquibb/blockr.core/issues/363)).

- The reason a block cannot run is now recorded by the check that finds
  it, rather than when the block renders, so a block checked off screen
  by an `evaluate` request carries it, and one fixed off screen drops it
  once it runs
  ([\#362](https://github.com/BristolMyersSquibb/blockr.core/issues/362)).

- Links can now be placed rather than only appended. The
  `modify_board_links()` arguments `before` and `after`, mirrored by
  `links$before` / `links$after` in a board update payload, name where a
  link passed as `add` should sit, as either the ID of the link to sit
  next to or its position among the links into the same block. Board
  links are one flat vector interleaving every target, so a board-wide
  index would name nothing a block can observe. Passing `TRUE` instead
  places every added link against the whole set, so `before = TRUE`
  prepends and `after = TRUE` appends, which is also the one spelling of
  “first” that holds on a board with no links yet. Anchors resolve
  against the links as they are before `rm` is applied, so a link can be
  placed relative to one the same call removes. This matters for a
  variadic target, whose `...` argument order is the order of the links
  pointing at it: splicing a block into an existing wire drops one link
  and adds two, and appending the replacement moved the target’s inputs
  out from under it, silently reordering its rows. Holding the position
  previously meant reusing the removed link’s ID, so the inserted wire
  could not be given an ID of its own
  ([\#358](https://github.com/BristolMyersSquibb/blockr.core/issues/358)).

- Removing and editing links in one update no longer aborts on a link
  the same update removes. The overlap between `add` and `rm`, which is
  how `apply_board_update()` folds a `links$mod` delta in, was assigned
  in place before the removals were applied, and that assignment
  validates the whole link set – so an edit claiming an input that a
  to-be-removed link still held failed validation even though the end
  state was sound. Removals are now applied first
  ([\#358](https://github.com/BristolMyersSquibb/blockr.core/issues/358)).

- Board files are now written and read by `typedjson` rather than
  [`jsonlite::toJSON()`](https://rdrr.io/pkg/jsonlite/man/fromJSON.html)/`fromJSON()`,
  so typed data stored in block state survives the round trip. JSON has
  one number type, no typed `NA` and no place for attributes, so a
  double came back an integer, an all-`NA` vector lost its type, and
  names, `Date` and factor classes were dropped. Core’s own objects were
  unaffected because `blockr_deser()` rebuilds them through a
  constructor that re-imposes the types the document could not carry,
  but anything an extension stored in `state` has no such route back and
  arrived changed. Both directions of the format change were measured: a
  document written by the old pair reads back identically under the new
  one, and a document written by the new one still reads under the old,
  so saved boards keep loading either way
  ([\#351](https://github.com/BristolMyersSquibb/blockr.core/issues/351)).

- A link input equal to `"Inf"`, `"NA"` or `"NaN"` now restores as the
  string it was. The old reader decoded those tokens back to the numeric
  or logical values they usually encode, so a contractually-character
  field came back non-character and aborted the restore. Strings are now
  escaped where they could be mistaken for a token, which removes the
  ambiguity rather than papering over it field by field
  ([\#136](https://github.com/BristolMyersSquibb/blockr.core/issues/136)).

- The `format.block()` method now takes a `state` argument, so a caller
  holding a block’s live state can render that instead of the values it
  was constructed with. The state section came from the constructor
  frame, which is fixed at construction, so a block taken off a running
  board rendered its load-time values however long ago a `blocks$mod`
  delta or an edit in the block’s own UI had moved them on. This mirrors
  [`blockr_ser.block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_ser.md),
  which already takes live state and falls back to the constructor scope
  when it is absent. The section label states which of the two is shown,
  and the default remains the constructor values
  ([\#352](https://github.com/BristolMyersSquibb/blockr.core/issues/352)).

- A block in a collapsed stack no longer evaluates once at load. Which
  stacks render open is core’s own decision, but it was left to
  `bslib`’s default of opening the first panel, so the board server knew
  nothing about what was on screen until the accordion had reported –
  and a board nothing has made lazy is eager, so whatever got built in
  that window ran. The `stack_ui()` method now states the open set
  explicitly and `gate_stacks()` declares it as the board server is set
  up, leaving the client’s report to refine that rather than establish
  it. A board with no stacks binds no accordion input and stays eager,
  as before
  ([\#343](https://github.com/BristolMyersSquibb/blockr.core/issues/343)).

- A parked block with no data inputs is now as quiescent as any other.
  The needed set reaches a block through its data reads, of which a
  source block has none, so anything reading its result – the block
  card’s summary, for one – evaluated it while parked. Reading it now
  evaluates nothing, as for any parked block
  ([\#343](https://github.com/BristolMyersSquibb/blockr.core/issues/343)).

- Core’s own board UI now drives visibility, through a board callback
  like any other front-end rather than from inside the board server.
  Stacks render as an accordion which opens one stack and collapses the
  rest, so on a stacked board part of what is on screen was hidden from
  the first render while every block evaluated and rendered regardless –
  nothing read the input `bslib` had already wired for reporting which
  stacks are open. The new `gate_stacks()` callback holds the blocks of
  every open stack plus every unstacked block eager and parks the rest,
  so collapsing a stack stops its blocks evaluating and expanding one
  starts them again. Parked rather than dropped: a collapsed stack’s
  blocks stay built, so re-expanding shows them without a rebuild. It is
  `board_server()`’s default `callbacks` value, so a board driven by
  another front-end – which passes its own callbacks, and whose UI never
  binds the input – is left alone; a consumer that wants both keeps it
  in the list, `callbacks = list(gate_stacks(), my_callback)`. Setting
  the `gate_visibility` option to `FALSE` keeps the board eager, as it
  does for every other front-end. The accordion container ID moves from
  `<board>_stacks` to the board-namespaced `<board>-stacks`, which is
  what makes it readable from the board module
  ([\#338](https://github.com/BristolMyersSquibb/blockr.core/issues/338)).

- Board updates gain a third request component, `construct`, a character
  vector of block IDs to build without evaluating. Construction
  previously followed evaluation as a side effect, so a consumer that
  needed a block merely present – the code export reads each block’s
  expression and none of their results – had to make it run as well,
  holding the whole board in the eval set for as long as it needed the
  expressions. Unlike `evaluate` and `eager` it retains no state: a
  built block stays built, so there is no owner to name and nothing to
  release, and requesting a block that is already built does nothing.
  The request joins neither the eval set nor any owner’s eager set, so
  it cannot turn a lazily evaluating board into an eagerly evaluating
  one
  ([\#333](https://github.com/BristolMyersSquibb/blockr.core/issues/333)).

- Showing the generated code no longer writes the front-end’s own demand
  channel. A block the front-end had parked was overwritten and never
  restored, so a single “Show code” turned a lazily evaluating board
  into an eagerly evaluating one for the rest of the session, with
  nothing left to release it. The export asks for construction alone
  through the `construct` board update component, since the script is
  assembled from block expressions and needs its blocks built rather
  than run: a board that defers its off-screen blocks now stays deferred
  while the code is shown. Export is held back by what a block reports
  about itself – user inputs that were never set, or an error from its
  last run – rather than by eval status, and the modal offers a one-off
  evaluation so that a block which has never run can report either way.
  The `generate_code` plugin server takes `update` in place of
  `visibility`, which is breaking for a front-end that supplies its own
  `generate_code_server()`
  ([\#320](https://github.com/BristolMyersSquibb/blockr.core/issues/320)).

- `apply_board_update()` is now a real reducer rather than a no-op: its
  default `.board` method applies the core delta (block, link and stack
  mutations) to the supplied board and returns it, and update validation
  now checks that applying the delta yields a valid board instead of
  re-deriving the merged references. Extensions overriding
  `apply_board_update()` must compose with
  [`base::NextMethod()`](https://rdrr.io/r/base/UseMethod.html) to pick
  up the core apply before layering their own payload slots (as
  blockr.dock does for views). Breaking for front-ends that override the
  apply generic
  ([\#311](https://github.com/BristolMyersSquibb/blockr.core/issues/311)).

- Block result previews now dispatch through a *tabular display*: an S3
  object bundling the output container, render function, render trigger
  and board options for a single result class, kept in sync by living on
  one object. The active display is read from the
  `blockr.tabular_display` option (via
  [`blockr_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_option.md))
  and defaults to `minimal_display`, a compact preview of the top
  `n_rows` rows (tibble-formatted when the suggested tibble package is
  installed) that reflows to the width of its panel. Set
  `options(blockr.tabular_display = dt_display)` to restore the previous
  paginated, searchable DT table. Data, parser and transform blocks
  render through whichever display is active; downstream packages add
  their own by defining `tabular_ui()`, `tabular_output()`,
  `tabular_trigger()` and `tabular_options()` methods on a
  `tabular_display` sub-class and having users opt in via the option.
  Breaking for front-ends that relied on the DT preview by default
  ([\#129](https://github.com/BristolMyersSquibb/blockr.core/issues/129)).

- `DT` moves from Imports to Suggests. It now backs only the opt-in
  `dt_display` preview and the `manage_links` / `manage_stacks`
  reference plugins – which typical front-ends (e.g. blockr.dock)
  replace with their own UI – so a bare core install no longer pulls it
  in. Install `DT` alongside if you use either
  ([\#129](https://github.com/BristolMyersSquibb/blockr.core/issues/129)).

- The default board plugin set
  ([`board_plugins()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md))
  no longer includes the `manage_links` and `manage_stacks` editor
  plugins, which render their tables through `DT`. Including them by
  default made a bare core board fail with
  `there is no package called 'DT'` once `DT` became a Suggest, breaking
  consumer test apps built on the default board. Add them back with
  `c(board_plugins(x), manage_links(), manage_stacks())` to restore
  interactive link and stack editing; both constructors now raise a
  clear error when `DT` is missing. Breaking for front-ends that relied
  on the core editors in the default board
  ([\#297](https://github.com/BristolMyersSquibb/blockr.core/issues/297)).

- A board’s `blockr_app_ui()` and `blockr_app_server()` methods now
  receive the request’s parsed URL query parameters as a `query`
  argument, at both the GET and the websocket phase. A board subclass
  reads it to make the rendered UI and the server URL-aware from one
  source – for example opening on the view named by `?view=` – so the
  initial render and the server agree without a custom loader. The
  default `board` methods ignore it. Breaking for front-ends: a
  `blockr_app_ui()` / `blockr_app_server()` method that forwards its
  `...` into the returned UI must add a `query` formal, or the threaded
  argument lands in `...` and renders as stray content
  ([\#291](https://github.com/BristolMyersSquibb/blockr.core/issues/291)).

- Cleanup of a removed block, stack or view now uses shiny’s public
  `session$destroy(id)` (requires shiny \>= 1.14.0) rather than reaching
  into undocumented shiny internals to tear down a module’s inputs,
  outputs and observers. The exported `destroy_module()` and the
  `observe()` trace hook that captured per-module observers are removed;
  call `session$destroy(id)` directly instead. Breaking
  ([\#202](https://github.com/BristolMyersSquibb/blockr.core/issues/202)).

- The board callback now gates block construction, evaluation and
  rendering through per-block `reactiveVal` channels it receives as
  `visibility` – `required` (which blocks are needed) and `visible`
  (which are on screen) – in place of the single `visible`
  write-channel. Breaking for front-ends.

- The `visible` channel is now logical, mirroring `required`: a
  front-end writes `TRUE` once a block is painted, `FALSE` once it is
  built but off screen, and leaves `NA` until it is first built (it
  previously carried the rendered view id, or `NA_character_` off
  screen). The extra state lets a front-end distinguish “never built”
  from “built, off screen” on this one channel, so it no longer has to
  reset the slot to unbuilt when a card leaves the screen – which would
  erase the “was built” fact the render gate needs. `is_visible()` is
  accordingly [`base::isTRUE()`](https://rdrr.io/r/base/Logic.html)
  rather than `!is.na()`. Breaking for front-ends that wrote a view id
  ([\#306](https://github.com/BristolMyersSquibb/blockr.core/issues/306)).

- The `visibility` bundle carries a third channel, `frozen`, letting a
  front-end freeze a block’s inputs server-side: setting
  `visibility$frozen[[id]](TRUE)` – for example for a locked board that
  shows outputs but hides controls – holds the block’s expression, state
  readiness and serialized state at their last editable values and drops
  the input trigger, so a forged `Shiny.setInputValue` (which still
  fires the block’s own observer) reaches neither the expression, the
  block’s status, a re-evaluation, nor a saved board. Externally
  controllable inputs are held too – a high-priority observer reverts
  any write while frozen – so a frozen block is fully read-only.
  Upstream-data-driven re-evaluation still runs, and unfreezing resumes
  normal input handling
  ([\#231](https://github.com/BristolMyersSquibb/blockr.core/issues/231)).

- `background_construction_delay` now accepts `Inf`, skipping the
  background construction pass so a block is built only once it becomes
  required. Code export (“Show code”) then asks for every block on the
  board to be built, so the exported script covers the whole board; an
  off-screen block that is not fully configured holds the export back
  instead of emitting broken code
  ([\#269](https://github.com/BristolMyersSquibb/blockr.core/issues/269)).

- Code export gates on the set of blocks that actually carry an
  expression, not on eval status alone, so a board with unbuilt blocks
  can no longer emit a script that assigns to a variable named `NA`.
  “Show code” always opens the modal, which reports “Preparing code…”
  while the board materializes and a not-ready note when a block is left
  unconfigured, rather than silently producing nothing
  ([\#300](https://github.com/BristolMyersSquibb/blockr.core/issues/300)).

- [`blockr_ser()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_ser.md)
  accepts a partial block-state snapshot: a board block omitted from
  `blocks` (or mapped to `NULL`) serializes from its constructor scope
  instead of aborting with `length(blocks) == length(x)`. Saving a board
  under deferred construction, where off-screen blocks are never built
  and carry no live state, no longer fails – unbuilt blocks round-trip
  from their constructors rather than being dropped
  ([\#279](https://github.com/BristolMyersSquibb/blockr.core/issues/279)).

- With a finite `background_construction_delay`, the staggered builder
  now prioritizes the on-screen view: each tick builds the next block
  needed by the visible set before the rest of the backlog, so switching
  view re-prioritizes construction toward what is now on screen and the
  newly-visible blocks come up progressively instead of in one blocking
  build
  ([\#275](https://github.com/BristolMyersSquibb/blockr.core/issues/275)).

- The staggered builder no longer monopolizes the event loop while it
  runs. Each tick’s pacing delay now begins once the just-built block
  has flushed rather than while its reactive graph is still flushing, so
  pending user input is serviced within one tick instead of behind the
  entire backlog
  ([\#276](https://github.com/BristolMyersSquibb/blockr.core/issues/276)).

- With a finite `background_construction_delay` (the default), a
  downstream block’s data input no longer latches at `NULL` when its
  input reactive runs before the upstream is built. The input read the
  upstream server under `isolate()` and never re-resolved once that
  server registered a moment later; it now re-fires when the upstream is
  constructed, so the block picks up its data instead of starving for
  the rest of the session
  ([\#298](https://github.com/BristolMyersSquibb/blockr.core/issues/298)).

- Captured block conditions are no longer glue-interpolated when logged,
  so a block whose warning or error text contains braces – e.g. the
  `{summary_fun}` / `{data}` placeholders in `tidyr::pivot_wider()`’s
  duplicate-value warning – no longer aborts the reactive with “Failed
  to evaluate glue component”. This extends the `notify()` toast path’s
  `use_glue = FALSE` treatment to the `capture_conditions()` handlers
  and the `replay()` methods
  ([\#268](https://github.com/BristolMyersSquibb/blockr.core/issues/268)).

- Switching the active panel or view no longer re-evaluates blocks whose
  needed status is unchanged. Each block gates its data inputs and eval
  status on its own per-block `needed` slot rather than the whole needed
  set, and skips re-evaluation when its interpolated expression and
  input data are unchanged, so switching panel or view re-evaluates only
  the newly-visible block, not the entire shared upstream pipeline
  ([\#271](https://github.com/BristolMyersSquibb/blockr.core/issues/271)).

- Board deserialization can degrade gracefully instead of aborting the
  whole load when a block cannot be restored – its constructor or the
  providing package is unavailable, its payload cannot be reconstructed,
  or the round-trip class check fails. `blockr_deser()` for `blocks`
  gains an `on_error` argument (`"abort"` or `"drop"`), defaulting to
  `blockr_option("deser_on_error", "abort")` so a deployment can opt
  into dropping offending blocks (with a warning) via
  `options(blockr.deser_on_error = "drop")` or the
  `BLOCKR_DESER_ON_ERROR` environment variable. Links and stacks
  referencing a dropped block are pruned so the surrounding board still
  loads
  ([\#264](https://github.com/BristolMyersSquibb/blockr.core/issues/264)).

- A `links$mod` board update that changes a link to a different value
  (for example switching a `merge_block`’s input from `x` to `y`) now
  applies instead of being silently discarded. Folding the modified link
  into the `add` accumulator with
  [`base::c()`](https://rdrr.io/r/base/c.html) dropped the `links` class
  when the accumulator was empty, so the downstream link setup ran
  without its `to`/`input` arguments and aborted with
  `missing subscript`, rolling back the whole update; it now
  concatenates with `vec_c()`
  ([\#287](https://github.com/BristolMyersSquibb/blockr.core/issues/287)).

- A `req()` – or any silent flow-control throw with an empty message –
  evaluated while a block’s conditions are captured is no longer
  recorded as a block error, so a block that is merely not currently
  needed no longer flashes a text-less red error band (and a false error
  count) in deployed apps. Empty-message conditions are filtered by
  emptiness rather than class, so a `validate(need(x, "msg"))` message
  still surfaces
  ([\#289](https://github.com/BristolMyersSquibb/blockr.core/issues/289)).

- The structured argument-spec API is renamed to a block-neutral stem,
  so a non-block consumer – an extension documenting its externally
  controllable variables – no longer reads as describing a block.
  `new_block_arg()` / `new_block_args()` become `new_arg_spec()` /
  `new_arg_specs()` (classes `arg_spec` / `arg_specs`), and the
  `block_arg_description()` / `block_arg_example()` / `block_arg_type()`
  getters become `arg_spec_description()` / `arg_spec_example()` /
  `arg_spec_type()`. The `arg_*()` type constructors,
  [`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)’s
  `arguments` argument and the `block_meta_arguments()` accessor keep
  their names, being genuinely about a block’s arguments. The old names
  remain as deprecated wrappers that warn once and forward to the new
  ones, so existing `register_block(arguments = new_block_args(...))`
  call sites keep working; migrate them to the `arg_spec` family
  ([\#295](https://github.com/BristolMyersSquibb/blockr.core/issues/295)).

- A block constructed for a class with no registry entry is now imputed
  a class-derived default metadata record at construction (name from the
  class, default category and icon) instead of being left without one.
  It still warns, but the block is then self-describing:
  `block_metadata()` and the `block_meta_*()` accessors report those
  defaults rather than a metadata read aborting – so a cosmetic lookup
  can no longer take down a board whose registry has been curated
  ([\#299](https://github.com/BristolMyersSquibb/blockr.core/issues/299)).

- Blocks now carry an eval status `stale`. A parked block (built but not
  currently needed, so not evaluating) whose upstream has produced a new
  result since it last evaluated reports `stale`, flagging that its
  last-known result is out of date without forcing a re-evaluation. A
  front-end can render it distinctly (e.g. a muted node badge);
  previously such a block read `dormant` like an up-to-date one, so a
  break introduced upstream stayed hidden until the block was visited
  ([\#310](https://github.com/BristolMyersSquibb/blockr.core/issues/310)).

- Board updates gain two request components, `evaluate` and `eager`, for
  evaluating a parked block without making it visible. Both name blocks
  that are joined, with their upstream closure, to the eval set so they
  publish a current result and current conditions; core drops an
  `evaluate` request once the block has run, while a block held `eager`
  stays evaluated until released. Eager sets are keyed by owner
  (`list(<owner> = list(set =, add =, rm =))`, conventionally labeled
  `session$ns("...")`), so two consumers may hold the same block without
  either releasing the other’s. Previously the only lever was the
  front-end’s `required` channel, which extensions never receive and
  which latches the block into the eval set, so a consumer had no way to
  tell whether a change it had just made broke an off-screen block.
  Since they carry no state change, request components are also the one
  part of a payload a locked board still accepts, and a payload rejected
  for being locked now records an outcome in `board$last_update` instead
  of being dropped silently
  ([\#318](https://github.com/BristolMyersSquibb/blockr.core/issues/318)).

- The
  [`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
  walk no longer drops `NULL` elements from a call. Assigning the
  recursive step’s result with `[[<-` deleted the element whenever it
  was `NULL`, leaving the call shorter than its names and aborting with
  an `'names' attribute [4] must be the same length as the vector [3]`
  error (or, for a named `NULL`, `subscript out of bounds`). This hit
  any expression carrying a literal `NULL` argument, and – because a
  `function` definition’s srcref slot is `NULL` under
  `keep.source = FALSE` – any expression defining a function, but only
  once the package was installed rather than loaded with `load_all()`
  ([\#323](https://github.com/BristolMyersSquibb/blockr.core/issues/323)).

## blockr.core 0.1.3

CRAN release: 2026-07-12

- Block-server construction is now ordered by visibility – on-screen
  blocks and their upstream closure build first, the rest in the
  background (option `background_construction_delay`, default 50 ms; 0
  opts out).
- Blocks now carry an eval status (`dormant`, `waiting`, `unset`,
  `failed`, `ready`) that gates evaluation, rendering and downstream
  data, so a block never evaluates against missing inputs or shows a
  stale result.
- Code export (`generate_code()`) now waits until every block is
  settled, showing a “board not ready” note instead of a partial script.
- Block conditions (errors, warnings, messages) are exposed as tidy data
  frames via `server$conditions` and `board$conditions()`; the block
  server no longer returns its raw `cond` object.
- The `notify()` helper gains `glue` and `log` arguments for literal
  (brace-safe) text and skipping redundant logging.
- The `allow_empty_state` argument of `new_block()` now accepts a
  structured `list(input = ..., data = ...)` form to relax required
  inputs and the variadic minimum per input kind.
- Boards for incoming requests are now resolved by an app-level `loader`
  argument to
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  (default `local_loader()`); this drops the process-global staging
  slot, so `get_serve_obj()` and `restore_board()`’s `meta` argument are
  gone.
- Block- and registry-contributed board options (e.g. the table preview
  `page_size`, `n_rows`, `filter_rows`) are now saved and restored, not
  reset to defaults on reload.
- Boards can be deployed read-only via the server-enforced
  `blockr.locked` option, which refuses every mutation while set.
- Block registration metadata can now be declared with roxygen2 tags
  (`@block`, `@blockArg`, …), collected by the new
  [`block_registration_roclet()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/block_roclet.md);
  extension packages register via the exported
  `register_package_blocks()`.
- Block registry entries gain a structured argument spec
  (`new_block_args()`, `new_block_arg()`) with JSON-Schema-subset `type`
  descriptors (`arg_string()`, `arg_enum()`, …), read via
  `block_metadata()`; `registry_metadata()` is deprecated.
- The manage-links and manage-stacks plugins no longer flicker cell
  inputs, clobber staged edits, or needlessly re-render on a board
  re-emit.
- Board accessors
  ([`board_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md),
  [`board_links()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md),
  [`board_stacks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md))
  are now pure reads, removing quadratic re-validation that dominated
  large-board startup.
- New exported generic `external_ctrl_vars()` and predicate
  `has_external_ctrl()` expose a component’s externally controllable
  variables.
- New exported `trim_rv()` fully removes entries from a `reactiveValues`
  object (assigning `NULL` leaves the key behind); unlinking a variadic
  argument now drops it outright.
- The
  [`str_value()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/str_value.md)
  compact printer, with matching
  [`utils::str()`](https://rdrr.io/r/utils/str.html) methods, now covers
  all remaining domain classes and containers.
- The `blockr_deser.list()` method now forwards `...` to per-class
  deserializers, letting callers thread context to nested deserializers.

## blockr.core 0.1.2

CRAN release: 2026-04-28

- The `mod` slots in `update(...)` payloads for **blocks, links and
  stacks** now uniformly expect a **delta** shape: a named list keyed by
  entry ID, where each entry is a named list of argument values to apply
  on top of the live entry.
  - For `blocks`, keys must be in `block_external_ctrl_vars(blk)` —
    non-ctrl-able changes go through `rm` + `add`. Ctrl-arg writes hit
    the corresponding `reactiveVal` in place; `block_name` (always
    treated as ctrl-able) updates the block’s registry attribute.
  - For `links` and `stacks`, deltas are merged onto the current entry
    via the new `update_link()` / `update_stack()` S3 generics. The
    default methods reconstruct the entry through its stored
    constructor, preserving sub-class attributes. Sub-class owners
    (e.g. `dock_stack` adding `color`) only need to register a method
    when their constructor deviates from the convention
    ([\#175](https://github.com/BristolMyersSquibb/blockr.core/issues/175)).
- `block_external_ctrl_vars()` always includes `"block_name"` — every
  block can be renamed through `update(...)` regardless of its
  `external_ctrl` opt-in. The default ctrl plugin panel renders a
  `block_name` field on every block card alongside any opted-in ctrl
  vars. `block_supports_external_ctrl()` (which would now be `TRUE` for
  every block) has been removed; the gates that used to call it have
  been simplified accordingly.
- The default `block_server.block` now constructs a `block_name`
  `reactiveVal` per block and appends it to the `vars` list passed to
  the ctrl plugin. Two guarded observers keep that `reactiveVal` in sync
  with the block’s `block_name` attribute on the board (one emits an
  `update(mod = ...)` when the ctrl plugin writes the rv; the other
  pulls registry-attr changes back into the rv). The `ctrl_block_server`
  plugin signature is unchanged — block authors and custom ctrl plugins
  see uniform `vars` reactiveVals.
- A blockr option `attach_default_packages` can be set to opt into
  evaluating block expressions with objects from default packages
  directly available.
- Add `ctrl_block()` plugin for external block control, allowing blocks
  to be driven programmatically from outside the standard block UI.
- Add `clear_board()` for removing all blocks/stacks from a board.
- Add
  [`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
  and helpers (`.`, `..`) for cleaner code generation via
  [`base::bquote()`](https://rdrr.io/r/base/bquote.html)-based
  quasiquotation.
- Export `custom_plugins()` and `custom_options()` for easier board
  customization.
- Add `block_metadata()` for retrieving per-block metadata and attach
  block metadata with defaults to block objects.
- Export test utilities (`blockr_test_exports()`, `new_mock_session()`,
  `export_safely()`) for use in downstream package tests.

## blockr.core 0.1.1

CRAN release: 2025-12-06

- Add Block-level notifications via (optional) `expr` server return
  value component `cond`.
- Export `get_board_option_value()` to make available current option
  settings via `session$UserData`.
- Introduce (optional) dependency on
  [thematic](https://rstudio.github.io/thematic/) to auto-style plots.
- Export `toolbar_ui()` which takes case of the “core” toolbar UI
  component.
- Utility functions
  [`chr_ply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  and related, as well as miscellaneous utilities such as
  [`set_names()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/set_names.md),
  [`coal()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/set_names.md),
  etc. are now exported for use in dependent packages.
- Export
  [`export_code()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/export_code.md)
  to make it easier for third-party `generate_code()` plugin
  implementations.
- Use
  [`evaluate::evaluate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/news/evaluate.r-lib.org/reference/evaluate.md)
  to capture plots.
- Add
  [`new_fixed_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_fixed_block.md)
  for applying a fixed (i.e. non-parametrized) transformation to data
  input.
- Board server callbacks are invoked with an additional argument
  `session`.
- Export assertion utilities such as
  [`is_string()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/assertions.md),
  [`is_count()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/assertions.md),
  etc.
- Improved ser/des, which now includes package/constructor information
  for all board, blocks, stacks and options. The corresponding infra
- Board options now contain UI/server components to provide more options
  for customization. Also blocks can require certain options to be
  available.
- Introduces `block_render_trigger()` to control per block class when to
  re-render the block output.
- Rework of block notifications to provide a `reactiveValues()` object
  containing notification types a separate components.
- Auto-ID generation can now be customized with a default provided by
  the ids package (if available).
- Use the glue package for logging/block notifications; add a glue-based
  text block.
- New board restore mechanism based on `session$reload()`.
- Improvements to the registry: block icons and a fixed set of
  categories.

## blockr.core 0.1.0

CRAN release: 2025-05-20

- Initial CRAN submission
