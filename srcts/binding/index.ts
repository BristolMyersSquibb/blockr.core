/**
 * The binding of a control to one value, which core ships to packages as
 * `@blockr/core/binding`, and the requests that follow what they read.
 *
 * A binding ties a control to a block's state arg, a board option's value or
 * a value that a function reads from a block's state, needing neither the DOM
 * nor React.
 * @module
 */

export { bind, follow, PAUSE, strings } from "./binding.ts";
export type { BindOptions, Binding, Change, Followed, FollowOptions, Read, Show } from "./binding.ts";
