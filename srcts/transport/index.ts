// The transport that carries the wire protocol's messages between the client
// and R on the page: the Shiny transport.
// The guide Evaluating a block explains how it carries the messages and their
// bodies
// (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html).

export { shinyTransport } from "./shiny.ts";
export type { ShinyApi, ShinyTransportOptions } from "./shiny.ts";
