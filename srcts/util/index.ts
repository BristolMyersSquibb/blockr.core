// What the client's modules share: helpers for plain data, for the text of
// messages and for errors, what raises the notifications of the board, the
// keyboard's shortcuts, the validator of a JSON Schema, the board's blocks and
// the block classes as core's board actions and their forms name, list and
// check them, and a module whose code loads as it first renders.
// The helpers of ./util.ts are those that core ships to packages as
// `@blockr/core/util`, and the build has core's code import them from there
// by that name.

export { asError, asLogical, asNumber, errorMessage, isObject, jsonEqual, listing, own } from "./util.ts";
export { frozenCopy, isPackageName, quoted, without } from "./data.ts";
export {
  givenModuleId,
  givenOptionId,
  givenPluginClassId,
  idAttributes,
  idNumber,
  idText,
  internedRecord,
  isIdRecord,
  nestedEntries,
  nestedRecord,
  nestedValue,
} from "./ids.ts";
export { interned } from "./interned.ts";
export {
  checkRaised,
  coreNotification,
  givenNotifier,
  holdsObject,
  internedObject,
  isBoardObject,
  notifyNothing,
  raiseNothing,
  refusedNothing,
  repliedNothing,
  sourceModule,
} from "./notification.ts";
export type { Concerns, Notify, Raise, Refused, Replied } from "./notification.ts";
export { ariaShortcuts, matchesShortcut, onMac, shortcutLabel } from "./shortcuts.ts";
export { blockClasses, blockName, classInputs, inputNameError, isVariadicBlock, namesInto } from "./blocks.ts";
export type { ClassItem } from "./blocks.ts";
export { loadedModule } from "./modules.ts";
export { compile } from "./validate.ts";
export type { Validate } from "./validate.ts";
