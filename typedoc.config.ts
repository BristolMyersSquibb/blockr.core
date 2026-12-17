// TypeDoc writes the reference of core's TypeScript into
// vignettes/articles/typescript, as Markdown pages that pkgdown builds into
// articles of core's site, with the options that blockr.ui offers every
// package as `@blockr/ui/docs`.
// Run: npm run docs
import { execFileSync } from "node:child_process";
import { typedocOptions } from "@blockr/ui/docs";
import type { Reference, ReferenceOptions } from "@blockr/ui/docs";
import { OptionDefaults } from "typedoc";
import type { Application, TypeDocOptions } from "typedoc";
import type { PluginOptions } from "typedoc-plugin-markdown";

// The entries of core, by the name under which a package imports each, as
// `inst/types/package.json` lists them, each with the file that TypeDoc reads
// it from and the pages of its reference.
// Each page documents related declarations, as a page of core's R reference
// documents related functions.
// The pages of `@blockr/core` fall under topics, so that each list of the
// index stays short.
// The topic Modules holds what a module exports and what core gives it.
// The pages of core's own modules follow the entries, in the index's section
// Core's modules.
// TypeDoc documents a declaration that two entries export with the first of
// them that it reads, and the other refers to it.
// So `@blockr/core/binding` comes before `@blockr/core/controls`, which
// exports some of its declarations too.
// TypeDoc warns about an export that no page holds, and about a name here that
// the entry does not export.
const reference: Reference = {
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
    pages: [
      {
        title: "React SDK",
        description:
          "The helpers that make a module or a renderer from a component, the hooks through which a component " +
          "follows its host or `CoreApi`, `runCommand()`, through which a UI runs an edit, " +
          "and what a frontend reads to draw the storage controls and to bind the shortcuts.",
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
    ],
  },
  "@blockr/core/components": {
    source: "srcts/components/index.ts",
    pages: [
      {
        title: "Components",
        description:
          "The list in which a UI shows notifications, the block icon of a block class, the status dot of a block " +
          "and the field that renames in place, each with its props, and the toasts of a frontend.",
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
    ],
  },
  "@blockr/core/binding": {
    source: "srcts/binding/index.ts",
    pages: [
      {
        title: "Binding",
        description: "The binding of a control to one value, and the requests that follow what they read.",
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
    ],
  },
  "@blockr/core/controls": {
    source: "srcts/controls/index.ts",
    pages: [
      {
        title: "Controls",
        description: "Inputs for packages that write their modules without React, each bound to one value.",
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
    ],
  },
  "@blockr/core/ids": {
    source: "srcts/ids/index.ts",
    pages: [
      {
        title: "Ids",
        description: "How a message names an id, and whether a value holds one as JSON holds one.",
        members: ["idText", "isIdRecord"],
      },
    ],
  },
  "@blockr/core/util": {
    source: "srcts/util/index.ts",
    pages: [
      {
        title: "Util",
        description:
          "The general helpers of core: for plain data, for errors, for the text of messages and for keyboard " +
          "shortcuts, and two that move a file between the page and the user's disk.",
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
    ],
  },
  "@blockr/core/stubs": {
    source: "srcts/stubs/index.ts",
    pages: [
      {
        title: "Stubs",
        description: "A stub of each host that core gives the modules it mounts, and a `CoreApi` for tests.",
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
    ],
  },
  "@blockr/core/build": {
    source: "srcts/build/index.ts",
    pages: [
      {
        title: "Build",
        description:
          "The build preset, which extends the preset of blockr.ui with core's own entry points, " +
          "`typeSchemas()`, which makes the JSON Schemas of a package's types, such as that of a module's state, " +
          "and `buildModules()`, which builds a package's modules.",
        members: {
          "Build preset": ["preset"],
          Schemas: ["typeSchemas", "TypeSchemaOptions"],
          Modules: ["buildModules", "BuildModulesOptions", "PackageModule", "VendorFile"],
        },
      },
    ],
  },
};

// The section of the index that lists the pages of core's modules.
// Each page names its modules by their folders in srcts/modules, which are the
// names of the files that the build writes for them, as head-block.js.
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
      description: "What the page gives end-to-end tests in Shiny's test mode.",
      modules: ["blockr-test"],
    },
  ],
};

// The types of core's that the pages name, and that another of core's docs
// documents, which the pages link rather than repeat, as they link the types
// of other code bases to those code bases' docs:
// - Each message of the wire protocol links to the section of the protocol's
//   README that specifies it, at the commit that the reference is built from,
//   as TypeDoc's links to the source are.
// - The state of the UI module of one of core's block classes, whose
//   properties are the block's state args, links to the R reference of the
//   class's constructor, which documents them as its arguments, as the state
//   in srcts/modules/static-block/state.ts links new_static_block().
function linkedDocs(app: Application): void {
  const revision = execFileSync("git", ["rev-parse", "HEAD"], { encoding: "utf8" }).trim();
  const protocol = `https://github.com/BristolMyersSquibb/blockr.core/blob/${revision}/inst/protocol/README.md`;
  app.converter.addUnknownSymbolResolver((_ref, _reflection, _part, symbol) => {
    if (symbol?.packageName !== "blockr.core") return undefined;
    if (symbol.packagePath === "srcts/protocol/messages.ts") {
      const section = messages[symbol.qualifiedName];
      return section === undefined ? undefined : `${protocol}#${section}`;
    }
    const block = /^srcts\/modules\/(\w+)-block\/state\.ts$/.exec(symbol.packagePath)?.[1];
    if (block === undefined || symbol.qualifiedName !== "State") return undefined;
    return `../../reference/new_${block}_block.html`;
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

// The annotations from which the build writes JSON Schemas, through
// ts-json-schema-generator, as `@minimum` on a state arg of a block class.
// TypeDoc accepts them as tags, and leaves them out of the pages, which say in
// words what they hold.
const schemaTags = ["@asType", "@minimum", "@pattern"] as const;

const options = typedocOptions({
  reference,
  modules,
  // The types that the exports of the entries refer to, but which no entry
  // exports, and no other doc documents (linkedDocs()), so that the pages name
  // them without a link.
  // Only what core alone calls names them:
  // - The inputs of a block's recipe, and the options of a request that the
  //   transport sends, which the scheduler's inputs() and request() give and
  //   take. CoreApi's scheduler leaves those two methods out.
  // - What the show() of the basic frontend takes, which core calls.
  intentionallyNotExported: ["Inputs", "RequestOptions", "Watched"],
});

const config: Partial<TypeDocOptions & PluginOptions> = {
  ...options,
  // The plugin typedoc-plugin-mdn-links links the types of JavaScript, of the
  // DOM and of TypeScript, such as Promise, HTMLElement and Record, to MDN and
  // to TypeScript's handbook.
  plugin: [...(options.plugin ?? []), "typedoc-plugin-mdn-links", linkedDocs],
  blockTags: [...OptionDefaults.blockTags, ...schemaTags],
  excludeTags: [...OptionDefaults.excludeTags, ...schemaTags],
  // The pages of other packages' docs that the types of those packages link,
  // where the pages name them.
  // The types of blockr.ui are left without a link until blockr.ui publishes
  // its reference.
  externalSymbolLinkMappings: {
    esbuild: {
      Plugin: "https://esbuild.github.io/plugins/",
      "*": "https://esbuild.github.io/api/",
    },
    "@types/react": { "*": "https://react.dev/learn/typescript" },
    "@types/json-schema": { JSONSchema7: "https://json-schema.org/draft-07" },
  },
};

export default config;
