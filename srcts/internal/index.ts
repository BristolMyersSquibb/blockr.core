// What the client's modules share: helpers for plain data, for the text of
// messages and for errors, two helpers that move a JSON file between the page
// and the user's disk, one that names a board's file, what raises the
// notifications of the board, the keyboard's shortcuts, the validator of a
// JSON Schema, the board's blocks and the block classes as core's board
// actions and their forms name, list and check them, and a module whose code
// loads as it first renders.
// Of these, core ships only its general helpers to packages, as
// `@blockr/core/util`.
// They live in ../util/index.ts, from which this file takes them, and the
// build has core's code import them from there by that name.

export {
  asError,
  asLogical,
  asNumber,
  download,
  errorMessage,
  fileName,
  isObject,
  jsonEqual,
  listing,
  own,
  pickFile,
} from "../util/index.ts";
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
  addObject,
  checkRaised,
  coreNotification,
  givenNotifier,
  hasObject,
  holdsObject,
  internedObject,
  isBoardObject,
  notifyNothing,
  objectIds,
  raiseNothing,
  refusedNothing,
  repliedNothing,
  sameObject,
  sourceModule,
} from "./notification.ts";
export type { Concerns, Notify, ObjectIds, Raise, Refused, Replied } from "./notification.ts";
export { ariaShortcuts, matchesShortcut, onMac, shortcutLabel } from "./shortcuts.ts";
export { blockClasses, blockName, classInputs, inputNameError, isVariadicBlock, namesInto } from "./blocks.ts";
export type { ClassItem } from "./blocks.ts";
export { loadedModule } from "./modules.ts";
export { compile } from "./validate.ts";
export type { Validate } from "./validate.ts";
