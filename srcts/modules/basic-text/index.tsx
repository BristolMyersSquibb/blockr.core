/**
 * Core's plain renderer of text outputs, text_output of blockr.core, which draws
 * every text output unless an app names another renderer for the class in the
 * blockr option `renderers`
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#renderers).
 * @module
 */

// It shows a result as print() shows it, at R's own width, in a box that
// scrolls rather than wraps its lines, and that is no taller than the element
// it draws in, where a frontend gives that element a height. It takes its
// colours from that element.

import { outputRenderer } from "../../react/index.ts";
import type { TextOutput } from "../../types/outputs.ts";

/**
 * The major of core's JS API that the module was built against, which core
 * checks as it loads the module.
 */
export const api = 1;

/** A box that scrolls takes the focus, so that the keyboard scrolls it too. */
/** The renderer, which core mounts for each text output that it draws. */
export default outputRenderer<TextOutput>(({ output }) => (
  <pre
    tabIndex={0}
    className="bc:m-0 bc:min-h-0 bc:overflow-auto bc:rounded-sm bc:bg-muted bc:p-2 bc:font-mono bc:text-xs bc:leading-snug bc:whitespace-pre"
  >
    {output.text}
  </pre>
));
