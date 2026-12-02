# Package index

## Board objects

### Blocks

Data analysis pipelines are decomposed into steps, each represented by a
block.

- [`new_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  [`is_block_class()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  [`block_constructor()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  [`js_module()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  [`default_block_name()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  [`is_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  [`as_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  [`blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  [`is_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  [`as_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_class.md)
  : Block classes
- [`interpolate()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/interpolate.md)
  : Interpolation
- [`bbquote()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
  [`.()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
  [`..()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/bbquote.md)
  : Quoting utilities
- [`evaluate_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
  [`block_eval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
  [`eval_env()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
  [`result_summary()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/evaluate_block.md)
  : Block evaluation
- [`new_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)
  [`run_block_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_request.md)
  : Block class requests
- [`expect_block_fixture()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/expect_block_fixture.md)
  : Block class fixtures
- [`block_name()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/block_name.md)
  [`block_arity()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/block_name.md)
  : Block utilities
- [`register_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  [`default_icon()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  [`default_category()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  [`suggested_categories()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  [`list_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  [`registry_id_from_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  [`unregister_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  [`register_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  [`available_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  [`create_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/register_block.md)
  : Block registry
- [`block_registration_roclet()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/block_roclet.md)
  : Block registration roclet

### Outputs

What R shows of a block’s result, which a renderer draws in the client.

- [`new_block_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_output.md)
  [`new_reply_body()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_block_output.md)
  : Outputs
- [`new_output_family()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_output_family.md)
  : Output families
- [`output_schema()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)
  [`output_requests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)
  [`read_json_schema()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)
  [`run_output_class_request()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/output_schema.md)
  : Output classes in R
- [`new_table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md)
  [`table_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_table_output.md)
  : Table outputs
- [`new_text_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_text_output.md)
  [`text_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_text_output.md)
  : Text outputs
- [`new_plot_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plot_output.md)
  [`plot_output()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plot_output.md)
  [`capture_plot()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plot_output.md)
  : Plot outputs

### Links

Utilities for creating an working with links

- [`new_link()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_link.md)
  [`is_link()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_link.md)
  [`as_link()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_link.md)
  [`links()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_link.md)
  [`is_links()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_link.md)
  [`as_links()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_link.md)
  [`validate_links()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_link.md)
  : Board links

### Stacks

Utilities for creating an working with stacks

- [`new_stack()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  [`default_stack_name()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  [`is_stack()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  [`stack_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  [`stack_name()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  [`stack_color()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  [`validate_stack()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  [`as_stack()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  [`stacks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  [`is_stacks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  [`as_stacks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_stack.md)
  : Stacks

### Board

Utilities for creating an working with boards

- [`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)
  [`validate_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)
  [`is_board()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board.md)
  : Board
- [`board_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  [`board_block_ids()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  [`board_links()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  [`board_link_ids()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  [`board_stacks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  [`board_stack_ids()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  [`board_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  [`board_option_ids()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  [`board_plugins()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  [`available_stack_blocks()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  [`board_id()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  [`board_name()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_blocks.md)
  : Board utils
- [`new_board_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  [`is_board_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  [`as_board_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  [`board_option_id()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  [`board_option_value()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  [`new_n_rows_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  [`new_dark_mode_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  [`new_board_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  [`is_board_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  [`as_board_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  [`validate_board_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  [`board_option_values()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  [`combine_board_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_board_options.md)
  : Board options
- [`board_option_version()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/board_option_version.md)
  : Board option versions
- [`locked-board`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/locked-board.md)
  : Locked boards

### Plugins and modules

What a package declares in R of its client

- [`new_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  [`new_basic_frontend_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  [`new_file_storage_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  [`new_edit_board_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  [`is_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  [`plugin_class_id()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  [`plugin_state()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  [`plugin_version()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  [`plugin_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  [`frontend_args()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  [`frontend_theme()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  [`complete_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  [`available_plugins()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_plugin.md)
  : Plugins
- [`new_renderer()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_renderer.md)
  : Renderers
- [`pkg_id()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/pkg_id.md)
  [`is_pkg_id()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/pkg_id.md)
  [`pkg_id_label()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/pkg_id.md)
  : Ids of what packages define
- [`read_blocks_yml()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/read_blocks_yml.md)
  : What a package lists for core
- [`install_js_types()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/install_js_types.md)
  : Install the types that a package's client is written against
- [`board_option_requests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/request-types.md)
  [`plugin_requests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/request-types.md)
  : Request types
- [`report_progress()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/report_progress.md)
  : Progress of a request

## Block classes

Core’s built-in blocks, each a block class with its constructor.

- [`dataset_block`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_dataset_block.md)
  [`new_dataset_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_dataset_block.md)
  : Dataset block
- [`static_block`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_static_block.md)
  [`new_static_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_static_block.md)
  : Static block
- [`filebrowser_block`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_filebrowser_block.md)
  [`new_filebrowser_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_filebrowser_block.md)
  [`filebrowser_volumes()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_filebrowser_block.md)
  : File browser block
- [`upload_block`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_upload_block.md)
  [`new_upload_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_upload_block.md)
  : Upload block
- [`csv_block`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_csv_block.md)
  [`new_csv_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_csv_block.md)
  : CSV block
- [`head_block`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_head_block.md)
  [`new_head_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_head_block.md)
  : Head block
- [`merge_block`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_merge_block.md)
  [`new_merge_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_merge_block.md)
  : Merge block
- [`rbind_block`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_rbind_block.md)
  [`new_rbind_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_rbind_block.md)
  : Row-bind block
- [`subset_block`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_subset_block.md)
  [`new_subset_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_subset_block.md)
  : Subset block
- [`fixed_block`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_fixed_block.md)
  [`new_fixed_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_fixed_block.md)
  : Fixed block
- [`scatter_block`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_scatter_block.md)
  [`new_scatter_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_scatter_block.md)
  : Scatter block
- [`glue_block`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_glue_block.md)
  [`new_glue_block()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/new_glue_block.md)
  : Glue block

## Utilities

### Serialization

Serialization and deserialization utilities.

- [`blockr_ser()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_ser.md)
  : Serialization

### Logging

Tools for logging.

- [`write_log()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`log_fatal()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`log_error()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`log_warn()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`log_info()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`log_debug()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`log_trace()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`as_log_level()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`fatal_log_level`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`error_log_level`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`warn_log_level`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`info_log_level`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`debug_log_level`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`trace_log_level`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`get_log_level()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  [`reset_logging()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/write_log.md)
  : Logging

### Miscellaneous

Various tools and utilities.

- [`topo_sort()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/topo_sort.md)
  [`is_acyclic()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/topo_sort.md)
  : Graph utils
- [`rand_names()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/rand_names.md)
  [`adjective_animal()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/rand_names.md)
  [`to_sentence_case()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/rand_names.md)
  [`id_to_sentence_case()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/rand_names.md)
  : Random IDs
- [`blockr_option()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_option.md)
  [`blockr_flag()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_option.md)
  [`set_blockr_options()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_option.md)
  : Blockr Options
- [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  : Serve a board or a block
- [`export_code()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/export_code.md)
  : Utilities for code export
- [`str_value()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/str_value.md)
  : Compact rendering
- [`chr_ply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  [`lgl_ply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  [`int_ply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  [`dbl_ply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  [`chr_mply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  [`lgl_mply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  [`int_mply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  [`dbl_mply()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  [`chr_xtr()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  [`lgl_xtr()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  [`int_xtr()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  [`dbl_xtr()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  [`lst_xtr()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  [`map()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/chr_ply.md)
  : Functional programming utilities
- [`pkg_name()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/set_names.md)
  [`pkg_version()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/set_names.md)
  [`pkg_file()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/set_names.md)
  [`pkg_avail()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/set_names.md)
  [`set_names()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/set_names.md)
  [`paste_enum()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/set_names.md)
  [`coal()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/set_names.md)
  [`reval()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/set_names.md)
  [`reval_if()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/set_names.md)
  [`unlst()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/set_names.md)
  : Miscellaneous utilities
- [`is_scalar()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/assertions.md)
  [`is_string()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/assertions.md)
  [`is_bool()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/assertions.md)
  [`is_intish()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/assertions.md)
  [`is_count()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/assertions.md)
  [`is_number()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/assertions.md)
  [`not_null()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/assertions.md)
  [`has_length()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/assertions.md)
  : Assertions
- [`get_session()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/get_session.md)
  : Shiny utilities
- [`blockr_abort()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
  [`blockr_invalid()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
  [`blockr_waiting()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
  [`blockr_warn()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
  [`blockr_inform()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/blockr_abort.md)
  : Blockr conditions
