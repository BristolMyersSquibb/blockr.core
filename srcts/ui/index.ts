// What core's basic frontend, its Edit board plugin and the advanced actions
// of core's board actions, such as the block picker, draw with: the classes
// of their surfaces, lists, hints and alerts, what the text fields of their forms
// take where they hold an identifier, and the search and the pages of their
// tables.
// The table renderer draws its pages with the same pager, under each table
// output.
// It also holds how the advanced actions run an edit, and the banner of the
// Edit board plugin and of the advanced actions that says why one was refused,
// which marks an error as a card's banners do.
// They draw with blockr.ui's components: their text fields with TextField,
// the search of a table with SearchField, and the pager's buttons with Button.
// The bundles of the basic frontend and of the Edit board plugin each hold a
// copy of it, as each holds one of srcts/internal and srcts/card, and so does the
// board file, which core's runtime loads as it first renders one of core's
// forms (../build/build.ts).
// The table renderer's bundle holds a copy of the pager.
// They follow the board itself through useBoard() of core's React SDK, and
// draw their selects with blockr.ui's ComboBox, those that find their items by
// more than their names through useSearch(), and a pick of a few values with
// its Select.
// The frontend follows the store's undo history through useHistory(), and runs
// its own edits through runCommand(), both of core's React SDK, and renames in
// place with NameField of `@blockr/core/components`, as a package's frontend
// does.

export { blockItem, blockRow, blockTexts } from "./blocks.tsx";
export type { BlockItem } from "./blocks.tsx";
export { notifiedReasons, useEdits } from "./edits.ts";
export type { Done, Edits, Refused } from "./edits.ts";
export { useSearch } from "./search.ts";
export type { Search } from "./search.ts";
export { pageOf, Pager, TableSearch, useTableView } from "./table.tsx";
export type { Page, TableView } from "./table.tsx";
export { ActionsButton, classes, drawForm, identifier, Refusal } from "./ui.tsx";
