// TypeDoc writes the reference of core's TypeScript into
// vignettes/articles/typescript, as Markdown pages that pkgdown builds into
// articles of core's site.
// Run: npm run docs
import { execFileSync } from "node:child_process";
import {
  Comment,
  Converter,
  DeclarationReflection,
  OptionDefaults,
  Reflection,
  ReflectionCategory,
  ReflectionKind,
} from "typedoc";
import type {
  Application,
  CommentDisplayPart,
  Context,
  ProjectReflection,
  RouterTarget,
  TypeDocOptions,
} from "typedoc";
import { MarkdownPageEvent, MarkdownTheme, ModuleRouter } from "typedoc-plugin-markdown";
import type { MarkdownApplication, MarkdownThemeContext, PluginOptions } from "typedoc-plugin-markdown";

// The entry points of the reference, by the name under which a package imports
// each, as `inst/types/package.json` lists them, and the file that TypeDoc
// reads for each.
// TypeDoc documents a declaration that two entry points export with the first
// of them that it reads, and the other refers to it.
// So `@blockr/core/binding` comes before `@blockr/core/controls`, which
// exports some of its declarations too.
const entries: Readonly<Record<string, string>> = {
  "@blockr/core": "srcts/index.ts",
  "@blockr/core/react": "srcts/react/index.ts",
  "@blockr/core/components": "srcts/components/index.ts",
  "@blockr/core/binding": "srcts/binding/index.ts",
  "@blockr/core/controls": "srcts/controls/index.ts",
  "@blockr/core/ids": "srcts/ids/index.ts",
  "@blockr/core/util": "srcts/util/index.ts",
  "@blockr/core/stubs": "srcts/stubs/index.ts",
  "@blockr/core/build": "srcts/build/index.ts",
};

// Core's modules are entry points too, each by the name of its folder in
// srcts/modules, which is the name of the file that the build writes for it,
// as head-block.js.
const modules = "srcts/modules/*/index.{ts,tsx}";

// A page of the reference documents related declarations, as a page of core's
// R reference documents related functions.
// It lists the exports of one entry point, `@blockr/core` unless it names
// another, in the order given, under the heading of each of its sections where
// it has sections.
// A page of another entry point opens with the entry point's comment, and
// takes its description from the comment's first paragraph.
interface EntryPage {
  title: string;
  description?: string;
  entry?: string;
  members: readonly string[] | Readonly<Record<string, readonly string[]>>;
}

// A page of core's modules holds each module that it names in a section of its
// own, which opens with the module's comment and lists its exports.
interface ModulesPage {
  title: string;
  description: string;
  modules: readonly string[];
}

type Page = EntryPage | ModulesPage;

// A section of the index, which lists its pages, and may say what they have in
// common.
interface Section {
  description?: string;
  pages: readonly Page[];
}

// The pages of the reference, under the sections of its index, as the
// reference of _pkgdown.yml lists the topics of the R reference.
// TypeDoc warns about an export or a module that no page holds, and about a
// name here that it does not find.
const reference: Record<string, Section> = {
  "The board": {
    pages: [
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
  },
  Modules: {
    pages: [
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
  },
  "Notifications and logs": {
    pages: [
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
  "Writing modules": {
    description:
      "The entry points besides `@blockr/core` that a module imports, " +
      "each of which the page's import map serves, so that every module reaches one copy.",
    pages: [
      {
        title: "React SDK",
        entry: "@blockr/core/react",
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
            "drawnControls",
            "DrawnControls",
            "buttonsFromControls",
            "StorageButton",
            "runButton",
          ],
          Shortcuts: ["bindShortcuts", "UNDO_SHORTCUTS", "REDO_SHORTCUTS"],
        },
      },
      {
        title: "Components",
        entry: "@blockr/core/components",
        members: [
          "NotificationList",
          "NotificationListProps",
          "createToasts",
          "Toasts",
          "SHOWN_FOR",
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
      {
        title: "Controls",
        entry: "@blockr/core/controls",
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
      {
        title: "Binding",
        entry: "@blockr/core/binding",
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
      {
        title: "Ids",
        entry: "@blockr/core/ids",
        members: ["idText", "isIdRecord"],
      },
      {
        title: "Util",
        entry: "@blockr/core/util",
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
  "Testing and building": {
    pages: [
      {
        title: "Stubs",
        entry: "@blockr/core/stubs",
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
      {
        title: "Test mode",
        description: "What the page gives end-to-end tests in Shiny's test mode.",
        modules: ["blockr-test"],
      },
      {
        title: "Build",
        entry: "@blockr/core/build",
        members: { Preset: ["preset"], Schemas: ["typeSchemas", "TypeSchemaOptions"] },
      },
    ],
  },
  "Core's modules": {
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
    ],
  },
};

// The name of the entry point that a module of TypeDoc's stands for: its name
// in `entries`, or the name of its folder for one of core's modules.
// TypeDoc names each module by the path of its file from displayBasePath, the
// repo's root, without index.ts: `srcts` for srcts/index.ts, `srcts/react`
// for srcts/react/index.ts and `srcts/modules/head-block` for
// srcts/modules/head-block/index.tsx.
function entryName(module: DeclarationReflection): string {
  const path = module.name.replace(/^srcts\/?/, "");
  if (path === "") return "@blockr/core";
  if (path.startsWith("modules/")) return path.slice("modules/".length);
  return `@blockr/core/${path}`;
}

// The entry point that each declaration of the reference comes from, which a
// comment's names are looked up in first (linkNames()), and the module of each
// export of a module, by whose name the router anchors the export.
const entryOf = new WeakMap<Reflection, string>();
const moduleOf = new WeakMap<Reflection, string>();

// TypeDoc writes a page for each module, so each page of the reference
// becomes a module that holds the page's declarations, and each section of a
// page or of the index a category.
// The declarations move only once TypeDoc has resolved the links of comments,
// which it would otherwise look up among the declarations of the comment's
// page alone.
function referencePages(app: Application): void {
  app.converter.on(
    Converter.EVENT_RESOLVE_END,
    (context: Context) => {
      const project = context.project;
      const found = new Map(
        (project.children ?? [])
          .filter((child) => child.kindOf(ReflectionKind.Module))
          .map((module) => [entryName(module), module]),
      );
      for (const [name, module] of found) {
        for (const child of module.children ?? []) entryOf.set(child, name);
      }
      const used = new Set<DeclarationReflection>();
      const placed = new Set<DeclarationReflection>();
      const entry = (name: string, page: string): DeclarationReflection | undefined => {
        const module = found.get(name);
        if (!module) {
          app.logger.warn(`The page ${page} of the reference names ${name}, which is no entry point.`);
          return undefined;
        }
        used.add(module);
        return module;
      };
      const place = (member: DeclarationReflection, page: DeclarationReflection): DeclarationReflection => {
        member.parent = page;
        page.addChild(member);
        placed.add(member);
        return member;
      };
      const sections = Object.entries(reference).map(([title, { description, pages }]) => {
        const section = new ReflectionCategory(title);
        if (description) section.description = [{ kind: "text", text: description }];
        for (const spec of pages) {
          const page = new DeclarationReflection(spec.title, ReflectionKind.Module, project);
          project.registerReflection(page, undefined, undefined);
          if ("modules" in spec) {
            page.comment = new Comment([{ kind: "text", text: spec.description }]);
            page.categories = spec.modules.flatMap((name) => {
              const module = entry(name, spec.title);
              if (!module) return [];
              const category = new ReflectionCategory(name);
              category.description = module.comment?.summary;
              category.children = (module.children ?? []).map((member) => {
                moduleOf.set(member, name);
                return place(member, page);
              });
              return [category];
            });
          } else {
            const name = spec.entry ?? "@blockr/core";
            const module = entry(name, spec.title);
            const exported = new Map((module?.children ?? []).map((child) => [child.name, child]));
            const named = (member: string): DeclarationReflection[] => {
              const declaration = exported.get(member);
              if (!declaration) {
                app.logger.warn(`The page ${spec.title} of the reference names ${member}, which ${name} does not export.`);
                return [];
              }
              return [place(declaration, page)];
            };
            const summary: CommentDisplayPart[] = spec.description ? [{ kind: "text", text: spec.description }] : [];
            if (name !== "@blockr/core") {
              const intro = module?.comment?.summary ?? [];
              if (summary.length > 0 && intro.length > 0) summary.push({ kind: "text", text: "\n\n" });
              summary.push(...intro);
            }
            page.comment = new Comment(summary);
            if (isList(spec.members)) {
              for (const member of spec.members) named(member);
            } else {
              page.categories = Object.entries(spec.members).map(([heading, members]) => {
                const category = new ReflectionCategory(heading);
                category.children = members.flatMap(named);
                return category;
              });
            }
          }
          section.children.push(page);
        }
        return section;
      });
      for (const [name, module] of found) {
        if (!used.has(module)) app.logger.warn(`No page of the reference holds the entry point ${name}.`);
        for (const child of module.children ?? []) {
          if (used.has(module) && !placed.has(child)) {
            app.logger.warn(`No page of the reference holds ${child.name} of ${name}.`);
          }
        }
      }
      // The comment of `@blockr/core` introduces the index.
      project.comment = found.get("@blockr/core")?.comment;
      project.children = [];
      project.childrenIncludingDocuments = [];
      // The index lists the pages under the headings of its sections, in
      // place of the groups by kind that TypeDoc formed of the modules.
      delete project.groups;
      project.categories = sections;
      for (const section of sections) {
        for (const page of section.children) project.addChild(page);
      }
      linkNames(project);
    },
    // After TypeDoc's own steps, the last of which resolves the links.
    -400,
  );
  app.renderer.defineRouter("reference", ReferenceRouter);
  // The index heads its column of pages "Page" rather than "Module", since
  // the pages are no modules that a package imports.
  app.internationalization.addTranslations("en", { kind_module: "Page" });
}

function isList(members: EntryPage["members"]): members is readonly string[] {
  return Array.isArray(members);
}

// A comment links each declaration that it names, as downlit links each R
// function that an article names in code:
// - A name in code, as `CoreApi`, `CoreApi.log()` or `Store`, names a
//   declaration of the reference or its member.
// - A name in prose with two capitals or more, as CoreApi, names a
//   declaration, while one with a single capital, as Board or Store, may be a
//   word of the sentence and links nothing.
// A member's name alone, as `options`, links nothing, since it may name the
// member of another object, as of R's reply.
// A name that several entry points export, as `Answered`, names the export of
// the comment's own entry point, or else of `@blockr/core`, and links nothing
// where neither exports it.
// A comment links nothing that it documents itself.
function linkNames(project: ProjectReflection): void {
  const exported = new Map<string, DeclarationReflection[]>();
  for (const reflection of Object.values(project.reflections)) {
    if (!(reflection instanceof DeclarationReflection) || !entryOf.has(reflection)) continue;
    exported.set(reflection.name, [...(exported.get(reflection.name) ?? []), reflection]);
  }
  const within = (owner: Reflection, target: Reflection): boolean => {
    for (let reflection: Reflection | undefined = owner; reflection; reflection = reflection.parent) {
      if (reflection === target) return true;
    }
    return false;
  };
  const entryOfOwner = (owner: Reflection): string | undefined => {
    for (let reflection: Reflection | undefined = owner; reflection; reflection = reflection.parent) {
      const entry = entryOf.get(reflection);
      if (entry !== undefined) return entry;
    }
    return undefined;
  };
  const declaration = (name: string, owner: Reflection): DeclarationReflection | undefined => {
    const candidates = exported.get(name) ?? [];
    if (candidates.length <= 1) return candidates[0];
    const entry = entryOfOwner(owner);
    return (
      candidates.find((candidate) => entryOf.get(candidate) === entry) ??
      candidates.find((candidate) => entryOf.get(candidate) === "@blockr/core")
    );
  };
  const named = (name: string, owner: Reflection): Reflection | undefined => {
    const [first = "", ...rest] = name.split(".");
    const target = declaration(first, owner);
    return rest.length > 0 ? target?.getChildByName(rest) : target;
  };
  const link = (parts: readonly CommentDisplayPart[], owner: Reflection): CommentDisplayPart[] =>
    parts.flatMap((part): CommentDisplayPart[] => {
      if (part.kind === "code") {
        const name = /^`([A-Za-z_$][\w$]*(?:\.[A-Za-z_$][\w$]*)*)(?:\(\))?`$/.exec(part.text)?.[1];
        const target = name === undefined ? undefined : named(name, owner);
        if (!target || within(owner, target)) return [part];
        return [{ kind: "inline-tag", tag: "@linkcode", text: part.text.slice(1, -1), target }];
      }
      if (part.kind !== "text") return [part];
      const linked: CommentDisplayPart[] = [];
      let last = 0;
      for (const match of part.text.matchAll(/https?:\/\/\S+|\b[A-Z][A-Za-z0-9]*[A-Z][A-Za-z0-9]*\b/g)) {
        const target = declaration(match[0], owner);
        if (!target || within(owner, target)) continue;
        linked.push({ kind: "text", text: part.text.slice(last, match.index) });
        linked.push({ kind: "inline-tag", tag: "@link", text: match[0], target });
        last = match.index + match[0].length;
      }
      linked.push({ kind: "text", text: part.text.slice(last) });
      return linked;
    });
  for (const owner of Object.values(project.reflections)) {
    if (!owner.comment) continue;
    owner.comment.summary = link(owner.comment.summary, owner);
    for (const tag of owner.comment.blockTags) tag.content = link(tag.content, owner);
  }
}

// The module router anchors each declaration of a page by its name, and the
// members of each declaration by theirs, numbering a name that comes again on
// the page, as render() does in BlockModule, OptionModule and OutputModule.
// So the anchor of a member would hang on what comes before it on the page,
// and the type Demand would take #demand-1, after the method demand() of
// Scheduler.
// This router keeps the anchor that the module router first gives a member,
// from its path on the page, as #blockhostsubmit for submit() of BlockHost.
// It anchors each export of one of core's modules by the module's name too,
// as #head-block-default for the default export of head-block, since every
// module exports `api` and `default`.
class ReferenceRouter extends ModuleRouter {
  protected override buildAnchors(target: RouterTarget, pageTarget: RouterTarget): void {
    if (pageTarget instanceof Reflection && !this.hasOwnDocument(pageTarget)) return;
    const module = target instanceof Reflection ? moduleOf.get(target) : undefined;
    if (module === undefined || !(target instanceof Reflection)) {
      super.buildAnchors(target, pageTarget);
      return;
    }
    // The module router slugs the anchor of a declaration, and of each of its
    // members, from the declaration's name.
    const name = target.name;
    target.name = `${module}-${name}`;
    try {
      super.buildAnchors(target, pageTarget);
    } finally {
      target.name = name;
    }
  }
}

// Each page becomes an article, which pkgdown builds only from an .Rmd or
// .qmd file whose YAML header gives the article's title.
// So each page starts with such a header, which holds the title that
// typedoc-plugin-markdown gives the page, and is written as .Rmd.
// The links between the pages keep the extension .md, since pkgdown rewrites
// a relative link to an .md file into a link to the .html file, and does so
// for no other extension.
// The pages are .Rmd rather than .qmd for two reasons:
// 1. For each .qmd file, pkgdown reads the title through a call of
//    `quarto inspect`, which takes a second or more.
// 2. On a fresh build, pkgdown fails to write a Quarto article that sits in a
//    folder below vignettes/articles, as these pages do.
function pkgdownArticles(app: Application): void {
  const renderer = (app as MarkdownApplication).renderer;
  const header = (context: MarkdownThemeContext): string =>
    `---\ntitle: ${JSON.stringify(context.partials.pageTitle())}\n---`;
  renderer.markdownHooks.on("page.begin", header);
  renderer.markdownHooks.on("index.page.begin", header);
  renderer.on(MarkdownPageEvent.BEGIN, (page: MarkdownPageEvent) => {
    page.filename = page.filename.replace(/\.md$/, ".Rmd");
  });
  renderer.defineTheme("reference", ReferenceTheme);
}

// The site's build hands each article to downlit, which links a code span
// that holds a call without arguments to the help page of a function of that
// name in base R, if there is one, as `apply()` to that of base::apply().
// The Markdown plugin writes the name of a method in the table of an object
// type's members as such a call, as `apply()` of a multi in QuickRow.
// So this theme writes the name bare, as `apply`, which downlit leaves alone.
// The plugin writes the name of a property bare too, even of one whose type is
// a function, such as `get` of OpenMenu.
class ReferenceTheme extends MarkdownTheme {
  override getRenderContext(page: MarkdownPageEvent<Reflection>): MarkdownThemeContext {
    const context = super.getRenderContext(page);
    const table = context.partials.typeDeclarationTable;
    context.partials.typeDeclarationTable = (model, options) =>
      table(model, options).replace(/^(\| (?:<a id="[^"]*"><\/a> )?`[^`]+)\(\)(\??`)/gm, "$1$2");
    return context;
  }
}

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

const config: Partial<TypeDocOptions & PluginOptions> = {
  entryPoints: [...Object.values(entries), modules],
  // The solution file.
  // TypeDoc compiles each project that it references, and takes each entry
  // point from the project that includes it: srcts/build from
  // tsconfig.node.json, and the others from tsconfig.client.json.
  tsconfig: "tsconfig.json",
  name: "@blockr/core",
  // The README is the R package's.
  readme: "none",
  // Core's TypeScript documents each export in a comment of a block, as
  // /** ... */, which an editor shows the author of another package's module,
  // and explains how its code works in comments of lines, which the reference
  // leaves out.
  commentStyle: "jsdoc",
  blockTags: [...OptionDefaults.blockTags, ...schemaTags],
  excludeTags: [...OptionDefaults.excludeTags, ...schemaTags],
  // The reference documents what core declares, and links what another code
  // base declares to that code base's docs, rather than repeat them.
  // So it lists no member that a declaration of core takes from another code
  // base, such as the members of Error on core's errors, or those of
  // blockr.ui's build preset on core's.
  excludeExternals: true,
  // The paths of the sources, and the names of TypeDoc's modules, start at the
  // repo's root, as in srcts/store/error.ts, rather than at the folder that
  // holds all the sources.
  displayBasePath: ".",
  // The plugin typedoc-plugin-mdn-links links the types of JavaScript, of the
  // DOM and of TypeScript, such as Promise, HTMLElement and Record, to MDN and
  // to TypeScript's handbook, and these the types of other packages that the
  // pages name.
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
  plugin: ["typedoc-plugin-markdown", "typedoc-plugin-mdn-links", referencePages, pkgdownArticles, linkedDocs],
  // The router that referencePages defines, and the order of the source for
  // the members of each declaration.
  router: "reference",
  sort: ["source-order"],
  // The theme that pkgdownArticles defines.
  theme: "reference",
  out: "vignettes/articles/typescript",
  // The index of the reference, articles/typescript/index.html, which the
  // navbar links.
  entryFileName: "index",
  // The navbar of pkgdown and the title of each article take the place of
  // TypeDoc's header, breadcrumbs and title.
  hidePageHeader: true,
  hideBreadcrumbs: true,
  hidePageTitle: true,
  // The title of each article is the name of its page, which pkgdown shows
  // as plain text.
  // The index takes its title from the navbar's link to it.
  pageTitleTemplates: {
    index: "TypeScript reference",
    module: "{rawName}",
  },
  // Each heading carries its anchor, which pandoc takes in place of the one
  // it would derive from the heading.
  useCustomAnchors: true,
  // The index lists the pages of each of its sections in a table, beside
  // their descriptions.
  indexFormat: "table",
  // The properties and parameters of a declaration form a table, as the
  // arguments of an R function do.
  interfacePropertiesFormat: "table",
  classPropertiesFormat: "table",
  typeAliasPropertiesFormat: "table",
  typeDeclarationFormat: "table",
  propertyMembersFormat: "table",
  parametersFormat: "table",
  enumMembersFormat: "table",
  // The types that the exports of the entry points refer to, but which no entry
  // point exports, and no other doc documents (linkedDocs()), so that the
  // pages name them without a link.
  // Only what core alone calls names them:
  // - The inputs of a block's recipe, and the options of a request that the
  //   transport sends, which the scheduler's inputs() and request() give and
  //   take. CoreApi's scheduler leaves those two methods out.
  // - What the show() of the basic frontend takes, which core calls.
  // TypeDoc warns about any other such type, and about a name here that it no
  // longer finds.
  intentionallyNotExported: ["Inputs", "RequestOptions", "Watched"],
  // TypeDoc warns about each export of the entry points without a comment, as
  // `R CMD check` warns about an R export without a help page: about each
  // declaration whose kind TypeDoc's option requiredToBeDocumented names, its
  // properties and methods among them.
  validation: {
    notExported: true,
    invalidLink: true,
    invalidPath: true,
    rewrittenLink: true,
    notDocumented: true,
    unusedMergeModuleWith: true,
  },
  treatWarningsAsErrors: true,
};

export default config;
