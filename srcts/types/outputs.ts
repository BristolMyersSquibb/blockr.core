// The contracts of core's output classes, which every renderer of a class is
// written against. An output is what an output class's coercion makes in R
// from a block's result. R writes it as JSON by the JSON Schema that the build
// generates from these types into inst/outputs, and puts in it the renderer
// that draws it. A subclass's type extends its class's, as its class vector
// does in R.

import type { Json } from "./json.ts";

// What every output holds, whatever its class.
export interface BlockOutput {
  // The renderer that draws the output, which R adds to every output it sends,
  // as the method of the output's class gives it in R: its package, or null for
  // one whose module an app script serves, and its id within the package, its
  // name, which a request of its own names, and where R serves its module and
  // the stylesheet beside it, so that the client loads the renderer the first
  // time that an output names it.
  renderer: { package: string | null; id: string; module: string; css?: string };
}

// The renderer of an output, as R sends it in the output.
export type OutputRenderer = BlockOutput["renderer"];

// A table output: a table's columns, the rows of one page, the total row
// count, and which page it shows of how many rows. Its family reads the board
// option n_rows, the rows of a page, by which R pages the table, so that no
// renderer of table outputs reads it.
export interface TableOutput extends BlockOutput {
  // In R's order, so that names such as "2019" and duplicates keep their
  // places.
  columns: TableColumn[];
  // One page of rows, each in the order of columns. A cell holds the value as
  // JSON has it, a factor's label, the text R formats another class of value
  // with, and for a list-column the summary of the cell, such as "<lm>" or
  // "<data.frame> [3 × 2]".
  rows: Json[][];
  // The total row count, or null where it is unknown, as for a lazy table,
  // whose count would run its whole query. The renderer then shows no page
  // count, and a page with fewer rows than a page holds is the last.
  total: number | null;
  // The page that rows holds, from 1, and how many rows a page holds, by
  // which a renderer draws its pager.
  page: number;
  page_size: number;
}

export interface TableColumn {
  name: string;
  // The column's first class in R, such as "numeric", "factor" or "list".
  class: string;
}

// The parameters that a renderer of table outputs keeps and the coercion reads.
export interface TableParams {
  // The page to show, 1 unless the renderer pages.
  page?: number;
  // The rows of a page, n_rows unless the renderer sets one.
  page_size?: number;
  sort?: {
    column: string;
    desc?: boolean;
  };
}

// A text output: a result as print() shows it, at R's own width, which the
// renderer scrolls.
export interface TextOutput extends BlockOutput {
  text: string;
}

// A plot output, whose PNG travels as the output's binary body.
export interface PlotOutput extends BlockOutput {
  // The size it was drawn at, from the output's info, in CSS pixels.
  width: number;
  height: number;
}

// The sample outputs of an output class, which every renderer of the class is
// tested on. R writes them, as core's are in inst/outputs/fixtures.
export interface OutputFixtures<T extends BlockOutput = BlockOutput> {
  description: string;
  outputs: OutputFixture<T>[];
}

export interface OutputFixture<T extends BlockOutput = BlockOutput> {
  description: string;
  // The board option values and the parameters the output was asked with,
  // the values by the package of each board option and then by its id.
  options: Record<string, Record<string, Json>>;
  params: Record<string, Json>;
  output: T;
  // The output's binary body, if it has one: its type, as a reply announces
  // it, and the file beside the fixture that holds its bytes.
  body?: { type: string; name?: string };
  body_file?: string;
}
