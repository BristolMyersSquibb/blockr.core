/**
 * Inputs for packages that write their modules without React, which core
 * ships to packages as `@blockr/core/controls`.
 *
 * Each is bound to one value, a state arg of a block, a value that a function
 * reads from a block's state, or the value of a board option, and controls()
 * draws them with blockr.ui's inputs, on the one copy of React on the page.
 *
 * The guide to the React SDK, the binding and the controls explains how the
 * controls bind and draw their inputs
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html).
 * @module
 */

export { controls } from "./controls.tsx";
export type { BlockControls, ComboBox, ComboBoxOptions, Controls, Item, NumberField, NumberFieldOptions, TextFieldOptions } from "./controls.tsx";
export { PAUSE, strings } from "../binding/index.ts";
export type { Binding, Change, Followed, FollowOptions, Read, Show } from "../binding/index.ts";
