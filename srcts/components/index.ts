/**
 * The components that core offers modules written in React, which core ships
 * to packages as `@blockr/core/components`.
 *
 * They are what core draws, such as the list in which a UI shows
 * notifications, as useNotified() of core's React SDK gives them, the block
 * icon of a block class, the status dot of a block and the field that renames
 * in place.
 * The entry also holds the toasts of a frontend, createToasts(), whose queue
 * is blockr.ui's, and what a toast names, concerned() and isReload().
 * Core's React SDK, `@blockr/core/react`, holds what draws nothing, so that a
 * page whose UIs use its hooks alone loads nothing that core draws
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-bundle).
 *
 * The guide to the React SDK, the binding and the controls says what each
 * component draws and what it reads
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html).
 * @module
 */

export { NotificationList } from "./notifications.tsx";
export type { NotificationListProps } from "./notifications.tsx";
export { BlockIcon } from "./block-icon.tsx";
export type { BlockIconProps } from "./block-icon.tsx";
export { StatusDot } from "./status-dot.tsx";
export type { StatusDotProps } from "./status-dot.tsx";
export { NameField } from "./name-field.tsx";
export type { NameFieldProps } from "./name-field.tsx";
export { concerned, createToasts, isReload, SHOWN_FOR } from "./toasts.ts";
export type { Toasts } from "./toasts.ts";
