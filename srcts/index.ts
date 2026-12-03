/**
 * The types that the modules of packages are written against, which the build
 * ships inside blockr.core, in inst/types, where a package's build resolves
 * them as `@blockr/core`
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#packaging).
 *
 * They are the hosts that core gives the modules it mounts, `CoreApi`, the
 * module of a plugin, the module that draws the menus of board actions, the
 * log that each writes its lines through, and the types of the board, of its
 * updates and of core's outputs.
 * A plugin class defines itself as a `PluginClass`, and types the state of its
 * plugins itself, with `type` rather than `interface`, as
 * `type DockState = { views: ... }`, since only such a type is assignable to
 * the `Json` that core holds a plugin's state as.
 * Nothing here runs: a module reaches core's runtime through its host, so that
 * one copy of it runs on the page, and the stubs of the hosts, which tests
 * run, come from `@blockr/core/stubs`.
 * Core's client guides explain how its runtime works inside, and the overview
 * of core's client lists them
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/client.html).
 * @module
 */

export type { Json, JsonSchema } from "./types/json.ts";
export type {
  Block,
  BlockId,
  Board,
  BoardActionId,
  CommandId,
  Id,
  JsonBlock,
  JsonOption,
  JsonPlugin,
  JsonBoard,
  Link,
  LinkId,
  ModuleId,
  OptionId,
  PluginClassId,
  RegistryId,
  RendererId,
  Stack,
  StackId,
} from "./types/board.ts";
export type { RegistryEntry } from "./types/registry.ts";
export type { Log, LogLevel, LogLine } from "./types/log.ts";
export type {
  BlockOutput,
  OutputFixture,
  OutputFixtures,
  OutputRenderer,
  PlotOutput,
  TableColumn,
  TableOutput,
  TableParams,
  TextOutput,
} from "./types/outputs.ts";
export type {
  BlockContext,
  BlockHost,
  BlockModule,
  HostRequestOpts,
  OptionHost,
  OptionModule,
  OutputHost,
  OutputModule,
  OutputRequestOpts,
  Rendered,
  State,
} from "./types/hosts.ts";
export type {
  BlockRegistry,
  BoardObject,
  CoreApi,
  CoreCode,
  CoreFailure,
  CoreSource,
  EvaluatePhase,
  FrontendModule,
  MenuOpts,
  ModuleSource,
  Notification,
  NotificationSource,
  Notifier,
  OnScreen,
  OutputEvents,
  Plugin,
  PluginModule,
  Raised,
  RequestOpts,
  RRequest,
  RSource,
  Severity,
  SourceModule,
} from "./types/core-api.ts";
export type {
  BlockMod,
  Change,
  Delta,
  Dropped,
  Migration,
  Option,
  Options,
  OptionValue,
  Origin,
  Patch,
  PluginClass,
  Plugins,
  Storage,
  StorageControl,
  Store,
  StoreError,
  Values,
} from "./store/index.ts";
export type { Command, CommandContext, CommandError, Commands } from "./commands/index.ts";
export type {
  AdvancedModule,
  BoardAction,
  CommandCall,
  MenuModule,
  OpenMenu,
  QuickLevel,
  QuickRow,
  Role,
  ShownLevel,
  ShownRow,
  Target,
} from "./actions/index.ts";
export type { BlockStatus, Demand, KeptWaiting, Scheduler, Status } from "./scheduler/index.ts";
export type { Condition, Lock, OutputInfo, Phase } from "./protocol/index.ts";
export type { ModuleError, RequestError } from "./mount/index.ts";
