// TypeDoc writes the reference of core's TypeScript into
// vignettes/articles/typescript, as Markdown pages that pkgdown builds into
// articles of core's site, with the options that blockr.ui offers every
// package as `@blockr/ui/docs`.
// Run: npm run docs
import { execFileSync } from "node:child_process";
import { typedocOptions } from "@blockr/ui/docs";
import type { Reference, ReferenceOptions } from "@blockr/ui/docs";
import type { Application } from "typedoc";

// The entries of core, by the name under which a package imports each, as
// `inst/types/package.json` lists them, each with the file that TypeDoc reads
// it from and the pages of its reference.
// Each page documents related declarations, as a page of core's R reference
// documents related functions.
// The pages of `@blockr/core` fall under topics, so that each list of the
// index stays short.
// The topic Modules holds what a module exports and what core gives it.
// Each other entry has one page, which takes its description from the entry's
// comment.
// The pages of core's own modules follow the entries, in the index's section
// Core's modules.
// TypeDoc documents a declaration that two entries export with the first of
// them that it reads, and the other refers to it.
// So `@blockr/core/binding` comes before `@blockr/core/controls`, which
// exports some of its declarations too.
// TypeDoc warns about an export that no page holds, and about a name here that
// the entry does not export.
// Core's build writes the map of these pages into inst/types as well, with
// writePageMap() of `@blockr/ui/docs`, so that the references of other
// packages link the declarations of core that they name.
// The map gives each name the first page that lists it.
// Two pairs of declarations that the entries export share a name:
// `@blockr/core` and `@blockr/core/binding` each export a Change, and
// `@blockr/core/react` and `@blockr/core/stubs` each export an Answered.
// The references of other packages link the second of each pair to the page
// of the first.
export const reference: Reference = {
  "@blockr/core": {
    source: "srcts/index.ts",
    pages: {
      "The board": [
        {
          title: "JSON",
          description: "The JSON values that the client and R exchange, and the JSON Schemas that describe some of them.",
          members: ["Json", "JsonSchema"],
        },
        {
          title: "Board",
          description: "The board that the client holds, as plain data, and the ids by which it names its objects.",
          members: {
            Objects: ["Board", "Block", "Link", "Stack", "Lock"],
            Ids: [
              "BoardObject",
              "BlockId",
              "LinkId",
              "StackId",
              "OptionId",
              "Id",
              "PluginClassId",
              "RegistryId",
              "RendererId",
              "ModuleId",
              "CommandId",
              "BoardActionId",
            ],
          },
        },
        {
          title: "Store",
          description:
            "The store, which holds the board, and the deltas in which every change to the board passes through it.",
          members: ["Store", "Change", "Origin", "Delta", "BlockMod", "Values", "OptionValue", "Patch", "StoreError"],
        },
        {
          title: "Saving and opening",
          description:
            "A board as the client saves and opens it: the JSON board, what opening it migrates and drops, " +
            "and the storage plugin that keeps it.",
          members: {
            "JSON boards": ["JsonBoard", "JsonBlock", "JsonOption", "JsonPlugin"],
            Opening: ["Migration", "Dropped"],
            "Storage plugins": ["Storage", "StorageControl"],
          },
        },
        {
          title: "Commands",
          description: "The command registry, through which every edit of the board runs, whoever makes it.",
          members: ["Commands", "Command", "CommandContext", "CommandError"],
        },
        {
          title: "Board actions",
          description:
            "What a user triggers from a menu, a button or a gesture, which changes the board through commands, " +
            "and the menus that offer it.",
          members: {
            Actions: ["BoardAction", "Target", "CommandCall", "Role"],
            "Quick actions": ["QuickLevel", "QuickRow"],
            Menus: ["MenuOpts", "MenuModule", "OpenMenu", "ShownLevel", "ShownRow"],
            "Advanced actions": ["AdvancedModule"],
          },
        },
        {
          title: "Evaluation",
          description:
            "The scheduler, which has R evaluate what is demanded, and the status that it keeps of each block.",
          members: ["Scheduler", "Demand", "BlockStatus", "Status", "KeptWaiting", "Condition", "Phase"],
        },
      ],
      Modules: [
        {
          title: "Blocks",
          description:
            "What the UI module of a block class exports, the host that core gives it, " +
            "and the block registry, which describes each block class.",
          members: {
            "UI modules": ["BlockModule", "Rendered", "BlockHost", "State", "BlockContext"],
            "Block registry": ["BlockRegistry", "RegistryEntry"],
          },
        },
        {
          title: "Outputs",
          description:
            "The outputs of core's output classes, what a renderer of them exports and gets, " +
            "and the fixtures that renderers are tested on.",
          members: {
            "Output classes": [
              "BlockOutput",
              "OutputRenderer",
              "TableOutput",
              "TableColumn",
              "TableParams",
              "TextOutput",
              "PlotOutput",
            ],
            Renderers: ["OutputModule", "OutputHost", "OutputInfo", "OutputEvents"],
            Fixtures: ["OutputFixtures", "OutputFixture"],
          },
        },
        {
          title: "Board options",
          description:
            "Board options, which packages register in the client, " +
            "and what the UI module of a board option exports and gets.",
          members: ["Option", "Options", "OptionModule", "OptionHost"],
        },
        {
          title: "Plugins",
          description:
            "Plugin classes, which packages register in the client, " +
            "and what the modules of their plugins and frontends export.",
          members: ["PluginClass", "Plugins", "Plugin", "PluginModule", "FrontendModule"],
        },
        {
          title: "Core API",
          description: "What core gives a frontend and a plugin, through which they work on the board.",
          members: ["CoreApi", "OnScreen", "ModuleError"],
        },
        {
          title: "Requests",
          description:
            "What a module asks of R beside an evaluation: the options of a request, and why a request rejects.",
          members: ["RequestOpts", "HostRequestOpts", "OutputRequestOpts", "RequestError"],
        },
      ],
      "Notifications and logs": [
        {
          title: "Notifications",
          description: "The messages, warnings and errors that the user should see, and who raised each.",
          members: {
            Notifications: ["Notification", "Raised", "Severity", "Notifier"],
            Sources: [
              "NotificationSource",
              "RSource",
              "RRequest",
              "EvaluatePhase",
              "CoreSource",
              "CoreCode",
              "CoreFailure",
              "ModuleSource",
              "SourceModule",
            ],
          },
        },
        {
          title: "Log",
          description: "The log through which the client's code writes log lines.",
          members: ["Log", "LogLine", "LogLevel"],
        },
      ],
    },
  },
  "@blockr/core/react": {
    source: "srcts/react/index.ts",
    page: {
      title: "React SDK",
      members: {
        Modules: ["reactModule", "ModuleProps", "outputRenderer", "OutputProps"],
        Hooks: [
          "useValue",
          "useRequest",
          "RequestOptions",
          "Answered",
          "useStatus",
          "useOutput",
          "OutputSnapshot",
          "useBoard",
          "useHistory",
          "useNotified",
        ],
        Edits: ["runCommand"],
        "Storage controls": [
          "useStorageControls",
          "storageControls",
          "DrawnStorageControls",
          "buttonsFromControls",
          "StorageButton",
          "runButton",
        ],
        Shortcuts: ["bindShortcuts", "UNDO_SHORTCUTS", "REDO_SHORTCUTS"],
      },
    },
  },
  "@blockr/core/components": {
    source: "srcts/components/index.ts",
    page: {
      title: "Components",
      members: [
        "NotificationList",
        "NotificationListProps",
        "createToasts",
        "Toasts",
        "concerned",
        "isReload",
        "BlockIcon",
        "BlockIconProps",
        "StatusDot",
        "StatusDotProps",
        "NameField",
        "NameFieldProps",
      ],
    },
  },
  "@blockr/core/binding": {
    source: "srcts/binding/index.ts",
    page: {
      title: "Binding",
      members: [
        "bind",
        "BindOptions",
        "Binding",
        "Read",
        "Change",
        "Show",
        "follow",
        "FollowOptions",
        "Followed",
        "PAUSE",
        "strings",
      ],
    },
  },
  "@blockr/core/controls": {
    source: "srcts/controls/index.ts",
    page: {
      title: "Controls",
      members: {
        Inputs: [
          "controls",
          "Controls",
          "BlockControls",
          "TextFieldOptions",
          "NumberFieldOptions",
          "NumberField",
          "ComboBoxOptions",
          "ComboBox",
          "Item",
        ],
        "From the binding": ["Binding", "Read", "Change", "Show", "Followed", "FollowOptions", "PAUSE", "strings"],
      },
    },
  },
  "@blockr/core/ids": {
    source: "srcts/ids/index.ts",
    page: {
      title: "Ids",
      members: ["idText", "isIdRecord"],
    },
  },
  "@blockr/core/util": {
    source: "srcts/util/index.ts",
    page: {
      title: "Util",
      members: [
        "own",
        "isObject",
        "jsonEqual",
        "errorMessage",
        "asError",
        "listing",
        "asNumber",
        "asLogical",
        "download",
        "pickFile",
        "matchesShortcut",
        "ariaShortcuts",
        "shortcutLabel",
        "onMac",
      ],
    },
  },
  "@blockr/core/stubs": {
    source: "srcts/stubs/index.ts",
    page: {
      title: "Stubs",
      members: {
        Hosts: [
          "stubBlockHost",
          "StubBlockHost",
          "StubBlockHostOptions",
          "BlockFixture",
          "stubOptionHost",
          "StubOptionHost",
          "StubOptionHostOptions",
          "Answered",
          "stubOutputHost",
          "StubOutputHost",
          "StubOutputHostOptions",
          "StubContext",
          "READY",
        ],
        Mounting: ["mount", "Mounted"],
        Core: ["stubCore", "StubCore", "StubCoreOptions", "Answer", "Measure", "HELLO", "INFO", "StubMenu", "StubAdvanced"],
        "Menu modules": ["menuModuleTests", "MenuModuleTest"],
        Ids: ["id"],
      },
    },
  },
  "@blockr/core/build": {
    source: "srcts/build/index.ts",
    page: {
      title: "Build",
      members: { "Build preset": ["preset"], Schemas: ["typeSchemas", "TypeSchemaOptions"] },
    },
  },
};

// The section of the index that lists the pages of core's modules.
// Each page names its modules by their folders in srcts/modules, which are the
// names of the files that the build writes for them, as head-block.js.
// A page of one module takes its description from the module's comment.
// TypeDoc warns about a module that no page holds.
const modules: ReferenceOptions["modules"] = {
  title: "Core's modules",
  description:
    "The modules of core's block classes, board options, renderers and plugin classes, which core mounts, " +
    "each with the major of core's JS API that it was built against and its default export.",
  pages: [
    {
      title: "Block UIs",
      description: "The UI modules of core's block classes.",
      modules: [
        "dataset-block",
        "static-block",
        "filebrowser-block",
        "upload-block",
        "csv-block",
        "head-block",
        "merge-block",
        "rbind-block",
        "subset-block",
        "fixed-block",
        "scatter-block",
        "glue-block",
      ],
    },
    {
      title: "Board option UIs",
      description: "The UI modules of core's board options.",
      modules: ["n-rows-option", "dark-mode-option"],
    },
    {
      title: "Renderers",
      description: "The renderers of core's output classes.",
      modules: ["basic-table", "basic-text", "basic-plot"],
    },
    {
      title: "Basic frontend and plugins",
      description:
        "The modules of core's plugin classes, its basic frontend among them, " +
        "and the module that draws the menus of board actions.",
      modules: ["basic", "board-action-menu", "edit-board", "file-storage"],
    },
    {
      title: "Test mode",
      modules: ["blockr-test"],
    },
  ],
};

// Links each message of the wire protocol that the pages name to the section
// of the protocol's README that specifies it.
// The link names the commit that the reference is built from, as TypeDoc's
// links to the source do.
// The plugin reads that commit from the directory of this file, in whichever
// directory TypeDoc runs, as the options read core's files from there.
// It warns about a message that the pages name, but that `messages` gives no
// section.
function protocolLinks(app: Application): void {
  const revision = execFileSync("git", ["rev-parse", "HEAD"], { cwd: import.meta.dirname, encoding: "utf8" }).trim();
  const protocol = `https://github.com/BristolMyersSquibb/blockr.core/blob/${revision}/inst/protocol/README.md`;
  const warned = new Set<string>();
  app.converter.addUnknownSymbolResolver((_ref, _reflection, _part, symbol) => {
    if (symbol?.packageName !== "blockr.core" || symbol.packagePath !== "srcts/protocol/messages.ts") return undefined;
    const section = messages[symbol.qualifiedName];
    if (section !== undefined) return `${protocol}#${section}`;
    if (!warned.has(symbol.qualifiedName)) {
      warned.add(symbol.qualifiedName);
      app.logger.warn(
        `The pages name ${symbol.qualifiedName} of srcts/protocol/messages.ts, but messages in typedoc.config.ts gives it no section of the protocol's README.`,
      );
    }
    return undefined;
  });
}

// The section of the protocol's README that specifies each message of the wire
// protocol that the pages name.
const messages: Readonly<Partial<Record<string, string>>> = {
  Request: "messages",
  Reply: "messages",
  HelloReply: "the-handshake",
  EvaluateRequest: "evaluating-a-block",
  EvaluateReply: "evaluating-a-block",
  BlockClassRequest: "requests",
  BoardOptionRequest: "requests",
  OutputClassRequest: "requests",
  PluginRequest: "requests",
  RendererRequest: "requests",
  OutputRequest: "outputs",
};

export default typedocOptions({
  reference,
  modules,
  // The types that the exports of the entries refer to, but which no entry
  // exports, and no other doc documents (protocolLinks()), so that the pages
  // name them without a link.
  // Only what core alone calls names them:
  // - The inputs of a block's recipe, and the options of a request that the
  //   transport sends, which the scheduler's inputs() and request() give and
  //   take. CoreApi's scheduler leaves those two methods out.
  // - What the show() of the basic frontend takes, which core calls.
  intentionallyNotExported: ["Inputs", "RequestOptions", "Watched"],
  typedoc: { plugin: [protocolLinks] },
});
