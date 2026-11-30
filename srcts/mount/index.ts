// Loading the modules of packages once per page, and mounting them in a
// frontend's layout, each with a host narrowed to what it draws: a block's UI
// module, a block's output and a board option's UI.

export { createMounts } from "./block.ts";
export type { ListedOption, Mounts, MountsOptions } from "./block.ts";
export { API, createLoader, ModuleError } from "./load.ts";
export type { Loader, LoaderOptions, Source } from "./load.ts";
export { domMeasure } from "./measure.ts";
export type { Measure } from "./measure.ts";
export type { OnScreenOf, OutputEvent } from "./output.ts";
export { createUserPicks, memoryStorage, pageLocalStorage, pickKey } from "./user-picks.ts";
export type { LocalStorage, UserPick, UserPicks } from "./user-picks.ts";
export { RequestError } from "./requests.ts";
export { announceTo, attempt, moduleExports, mountableModule, onAbort, REPLACED, showError, withoutOptions } from "./shared.ts";
