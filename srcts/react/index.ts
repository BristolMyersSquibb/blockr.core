/**
 * The React SDK, which core ships to packages as `@blockr/core/react`: what
 * core offers modules written in React, which core's own UIs draw with.
 *
 * It holds what draws nothing: the hooks through which a component follows
 * its host or CoreApi, among them useValue(), which binds a value for an input
 * of blockr.ui, and useHistory(), which follows the store's undo history,
 * runCommand(), through which a UI runs an edit, and the helpers that make a
 * module or a renderer from a component.
 * It also holds what every frontend reads to draw the storage controls and to
 * bind the shortcuts of undo, redo and the storage controls' buttons, such as
 * useStorageControls() and bindShortcuts().
 * It imports React and nothing of blockr.ui, so that a page whose UIs bind
 * their values with the hooks, but draw neither with blockr.ui's components
 * nor with React Aria's, loads no React Aria
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-bundle).
 * What core draws, such as the list in which a UI shows notifications, is in
 * `@blockr/core/components`, and so are a frontend's toasts, whose queue is
 * blockr.ui's.
 * The components themselves are blockr.ui's, which a module imports as
 * `@blockr/ui` (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.3).
 *
 * The guide to the React SDK, the binding and the controls explains how the
 * hooks and the helpers work inside
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/react-sdk.html).
 * @module
 */

export { useBoard, useHistory, useNotified, useOutput, useRequest, useStatus, useValue } from "./hooks.ts";
export type { Answered, OutputSnapshot, RequestOptions } from "./hooks.ts";
export { runCommand } from "./edits.ts";
export { bindShortcuts, REDO_SHORTCUTS, UNDO_SHORTCUTS } from "./shortcuts.ts";
export { buttonsFromControls, runButton, storageControls, useStorageControls } from "./storage.ts";
export type { DrawnStorageControls, StorageButton } from "./storage.ts";
export { outputRenderer, reactModule } from "./module.tsx";
export type { ModuleProps, OutputProps } from "./module.tsx";
