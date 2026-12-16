// What the client's modules share: helpers for plain data, for the text of
// messages and for errors, two helpers that move a file between the page
// and the user's disk, what raises the notifications of the board, the
// keyboard's shortcuts, the rule of core's searches, the validator of a JSON
// Schema, the board's blocks and the block classes as core's board actions
// and their forms name, list and check them, and a module whose code loads as
// it first renders.
// Of these, core ships only its general helpers, its helpers for the
// keyboard's shortcuts and the rule of its searches to packages, as
// `@blockr/core/util`.
// They live in ../util, and this file takes them from its index.
// The build has core's code import them from there by that name.

export {
  ariaShortcuts,
  asError,
  asLogical,
  asNumber,
  download,
  errorMessage,
  isObject,
  jsonEqual,
  listing,
  matchesSearch,
  matchesShortcut,
  onMac,
  own,
  pickFile,
  shortcutLabel,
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
  sourceModule,
} from "./notification.ts";
export type { Concerns, Notify, ObjectIds, Raise, Refused, Replied } from "./notification.ts";
export { blockClasses, blockName, classInputs, classTexts, inputNameError, isVariadicBlock, namesInto } from "./blocks.ts";
export type { ClassItem } from "./blocks.ts";
export { loadedModule } from "./modules.ts";
export { compile } from "./validate.ts";
export type { Validate } from "./validate.ts";
