/**
 * The binding of a control to one value, which core ships to packages as
 * `@blockr/core/binding`, and the requests that follow what they read.
 *
 * A binding ties a control to a block's state arg, a board option's value or
 * a value that a function reads from a block's state, needing neither the DOM
 * nor React.
 *
 * The guide to the React SDK, the binding and the controls follows a binding
 * from what the user types to the submit
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html).
 * @module
 */

export { bind, follow, PAUSE, strings } from "./binding.ts";
export type { BindOptions, Binding, Change, Followed, FollowOptions, Read, Show } from "./binding.ts";
