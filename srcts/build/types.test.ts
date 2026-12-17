// @vitest-environment node

// What the build ships in inst/types, which a package's build resolves as
// `@blockr/core`: the declarations of the types that modules are written
// against and of the stubs of the hosts, the stubs bundled for a test runner,
// the React SDK, its binding and the build preset bundled for a package's build,
// and the package.json that names them.
// That package.json names React, React Aria's components and OpenTelemetry's
// API as its peers, and the packages that core's code imports as its
// dependencies.
// Its bundles leave blockr.ui an import, which a package installs beside
// `@blockr/core` from the R package blockr.ui.
// The controls go there as the SDK does.

import { copyFile, cp, mkdir, mkdtemp, readdir, readFile, rm, symlink, writeFile } from "node:fs/promises";
import { createRequire } from "node:module";
import { tmpdir } from "node:os";
import { dirname, join, relative, resolve } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import ts from "typescript";
import { afterEach, beforeEach, expect, test } from "vitest";
import type * as StubsModule from "../stubs/index.ts";
import type { BlockFixture } from "../stubs/index.ts";
import type { BlockModule } from "../types/hosts.ts";
import { types, TYPES_PACKAGE } from "./build.ts";

type Stubs = typeof StubsModule;

const repo = resolve(dirname(fileURLToPath(import.meta.url)), "../..");

let root: string;

beforeEach(async () => {
  root = await mkdtemp(join(tmpdir(), "blockr-core-types-"));
});

afterEach(async () => {
  await rm(root, { recursive: true, force: true });
});

async function write(files: Record<string, string>): Promise<void> {
  for (const [path, content] of Object.entries(files)) {
    const file = join(root, path);
    await mkdir(dirname(file), { recursive: true });
    await writeFile(file, content);
  }
}

// Installs core's types as a package installs them, with
// `npm install --no-save --install-links`: as a copy, outside core's repo.
// TypeScript resolves a file's imports from the file's real path, so the
// types find the React they import in the package's node_modules.
// Through a link to `inst/types`, the types would find React in the
// node_modules of core's repo, which a package does not have.
// The test would then pass where a package's type check fails.
// Beside them comes `@blockr/ui`, as a copy too, which
// blockr.core::install_js_types() installs from the R package blockr.ui, since
// core imports blockr.ui.
// With them come OpenTelemetry's API and React Aria's three packages, which
// npm installs as their peers, as the types of `@blockr/core` and of
// `@blockr/ui` name them, and Lucide and @internationalized/date, which npm
// installs as the dependencies of `@blockr/ui`, whose declarations name their
// types.
// So does ts-json-schema-generator, which npm installs as a dependency of
// `@blockr/core`, whose declarations name its type of a schema.
async function installTypes(): Promise<void> {
  await cp(join(repo, "inst", "types"), join(root, "node_modules", "@blockr", "core"), { recursive: true });
  await cp(join(repo, "node_modules", "@blockr", "ui"), join(root, "node_modules", "@blockr", "ui"), { recursive: true });
  for (const name of [
    "@opentelemetry/api",
    "react-aria-components",
    "react-aria",
    "react-stately",
    "@internationalized/date",
    "lucide",
    "ts-json-schema-generator",
  ]) {
    await mkdir(dirname(join(root, "node_modules", name)), { recursive: true });
    await symlink(join(repo, "node_modules", name), join(root, "node_modules", name), "dir");
  }
}

// Core's two tsconfig files, whose options types() declares core's code
// with, and Node's types, which tsconfig.node.json names, as core's repo
// holds them.
async function copyConfig(): Promise<void> {
  for (const file of ["tsconfig.client.json", "tsconfig.node.json"]) {
    await copyFile(join(repo, file), join(root, file));
  }
  await mkdir(join(root, "node_modules", "@types"), { recursive: true });
  await symlink(join(repo, "node_modules", "@types", "node"), join(root, "node_modules", "@types", "node"), "dir");
}

async function files(dir: string): Promise<string[]> {
  const entries = await readdir(dir, { recursive: true, withFileTypes: true });
  return entries
    .filter((entry) => entry.isFile())
    .map((entry) => relative(dir, join(entry.parentPath, entry.name)))
    .sort();
}

test("writes the declarations of the types and the stubs, the stubs bundled, and the package.json that names them", async () => {
  await copyConfig();
  await write({
    "srcts/types/json.ts": "export type Json = string | number | Json[];\n",
    "srcts/index.ts": 'export type { Json } from "./types/json.ts";\n',
    "srcts/stubs/index.ts": [
      'import type { Json } from "../types/json.ts";',
      "export function echo(x: Json): Json {",
      "  return x;",
      "}",
      "",
    ].join("\n"),
    "inst/types/gone.d.ts": "",
  });

  const written = await types(root);

  expect(written).toEqual([
    "inst/types/index.d.ts",
    "inst/types/package.json",
    "inst/types/stubs/index.d.ts",
    "inst/types/stubs/index.js",
    "inst/types/types/json.d.ts",
  ]);
  expect(await files(join(root, "inst", "types"))).toEqual(written.map((file) => relative("inst/types", file)));
  expect(JSON.parse(await readFile(join(root, "inst/types/package.json"), "utf8"))).toEqual(TYPES_PACKAGE);
  expect(await readFile(join(root, "inst/types/stubs/index.d.ts"), "utf8")).toContain(
    "export declare function echo(x: Json): Json;",
  );

  const stubs = (await import(pathToFileURL(join(root, "inst/types/stubs/index.js")).href)) as {
    echo: (x: unknown) => unknown;
  };
  expect(stubs.echo([1, "a"])).toEqual([1, "a"]);
}, 60_000);

test("writes the licenses of the code from other projects that the stubs bundle into LICENSES beside them", async () => {
  await copyConfig();
  await write({
    "node_modules/shout/package.json": JSON.stringify({
      name: "shout",
      version: "2.0.0",
      type: "module",
      exports: { ".": { types: "./index.d.ts", default: "./index.js" } },
    }),
    "node_modules/shout/index.js": "export const shout = (x) => x.toUpperCase();\n",
    "node_modules/shout/index.d.ts": "export declare const shout: (x: string) => string;\n",
    "node_modules/shout/LICENSE": "The license of shout\n",
    "srcts/index.ts": "export type Json = string;\n",
    "srcts/stubs/index.ts": 'export { shout } from "shout";\n',
  });

  const written = await types(root);

  expect(written).toContain("inst/types/LICENSES");
  expect(await readFile(join(root, "inst/types/LICENSES"), "utf8")).toBe(
    "shout 2.0.0, in stubs/index.js\n\nThe license of shout\n",
  );
}, 60_000);

test("refuses types that do not check", async () => {
  await copyConfig();
  await write({ "srcts/index.ts": "export const n: number = 'one';\n" });

  await expect(types(root)).rejects.toThrow("Type 'string' is not assignable to type 'number'.");
}, 60_000);

// The packages that the bundle that core ships under the name given imports,
// each by its scope and name, as npm installs it.
async function importedPackages(name: string): Promise<string[]> {
  const text = await readFile(join(repo, "inst", "types", name, "index.js"), "utf8");
  const specifiers = ts.preProcessFile(text, true, true).importedFiles.map((file) => file.fileName);
  const bare = specifiers.filter((specifier) => !specifier.startsWith(".") && !specifier.startsWith("node:"));
  return [...new Set(bare.map((specifier) => specifier.split("/").slice(0, specifier.startsWith("@") ? 2 : 1).join("/")))];
}

// The version of a package in core's node_modules, from the package.json that
// its folder holds, which the exports of some packages do not name.
async function installedVersion(name: string): Promise<string> {
  return (JSON.parse(await readFile(join(repo, "node_modules", name, "package.json"), "utf8")) as { version: string }).version;
}

test("what a package's tests and build load imports no package but those that `@blockr/core` names as its peers or its dependencies, at the versions that core ships", async () => {
  const manifest = JSON.parse(await readFile(join(repo, "inst/types/package.json"), "utf8")) as typeof TYPES_PACKAGE;
  const installed = createRequire(import.meta.url);
  expect(manifest.peerDependencies).toEqual({
    react: (installed("react/package.json") as { version: string }).version,
    "react-dom": (installed("react-dom/package.json") as { version: string }).version,
    "react-aria-components": await installedVersion("react-aria-components"),
    "@opentelemetry/api": await installedVersion("@opentelemetry/api"),
  });
  expect(manifest.dependencies).toEqual({
    "@preact/signals-core": await installedVersion("@preact/signals-core"),
    "@cfworker/json-schema": await installedVersion("@cfworker/json-schema"),
    "ts-json-schema-generator": await installedVersion("ts-json-schema-generator"),
  });

  // The stubs draw core's UIs, the board options' among them, with React and
  // blockr.ui's components.
  expect(await importedPackages("stubs")).toEqual(expect.arrayContaining(["react", "@blockr/ui"]));
  // Beside the packages that the package.json names, the bundles import
  // blockr.ui, which a package installs beside `@blockr/core`.
  // The bundle of the build imports esbuild too, as the bundle of blockr.ui's
  // build does, so that buildModules() builds with the esbuild that the
  // package installs for its build.
  const named = { ...manifest.peerDependencies, ...manifest.dependencies, "@blockr/ui": "" };
  for (const name of ["stubs", "react", "binding", "controls", "ids", "util"]) {
    expect((await importedPackages(name)).filter((pkg) => !Object.hasOwn(named, pkg))).toEqual([]);
  }
  expect((await importedPackages("build")).filter((pkg) => !Object.hasOwn(named, pkg))).toEqual(["esbuild"]);
});

// The files whose code esbuild put into the bundle that core ships under the
// name given, by the path that it notes above the code of each.
async function bundledFiles(name: string): Promise<string[]> {
  const text = await readFile(join(repo, "inst", "types", name, "index.js"), "utf8");
  return [...text.matchAll(/^\/\/ (\S+)$/gm)].map((match) => match[1] ?? "");
}

// What core ships in inst/types leaves each package that its code imports an
// import, and bundles none.
// So its files hold core's own code alone, as the Conventions of State in JS
// ask (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1#conventions).
test("what core ships for a package's tests and build holds core's own code alone", async () => {
  for (const name of ["stubs", "react", "binding", "controls", "ids", "util", "build"]) {
    const files = await bundledFiles(name);
    // The bundle notes the path of each file above its code, such as
    // srcts/stubs/core.ts.
    expect(files.filter((file) => file.startsWith(`srcts/${name}/`))).not.toHaveLength(0);
    expect(files.filter((file) => !file.startsWith("srcts/") && !file.startsWith("inst/"))).toEqual([]);
  }
});

// A block's UI module and a plugin class, written against `@blockr/core` as a
// package writes them.
// The module types its block's state, and the class types the state of its
// plugin with `type`, so that the state is assignable to `Json`, which the
// board holds under the package and the id of the plugin's class.
// The class leaves out its id, which core sets as it registers the class.
const headModule = `import type { BlockModule, Board, Json, PluginClass, PluginClassId } from "@blockr/core";

type ViewsState = { readonly views: Readonly<Record<string, { readonly name: string }>> };

type HeadState = { n: number; direction: "head" | "tail" };

export const api = 1;

const head: BlockModule<HeadState> = {
  render({ el, host, signal }) {
    const draw = (): void => {
      el.textContent = String(host.state().n);
      el.dataset.rows = JSON.stringify(host.context().option(host.id("blockr.core", "n_rows")));
    };
    draw();
    signal.addEventListener("abort", () => {
      el.replaceChildren();
    });
    void host.request<number[]>("n_max").then((max) => {
      el.title = String(max);
    });
    return host.on("state", draw);
  },
};

export default head;

export function pluginViews(board: Board, plugin: PluginClassId): ViewsState["views"] {
  const state = board.plugins[plugin.package]?.[plugin.id] as ViewsState | undefined;
  return state?.views ?? {};
}

const initial: ViewsState = { views: {} };
const json: Json = initial;

export const viewsPlugin: Omit<PluginClass, "id"> = {
  state: {
    schema: { type: "object" },
    default: json,
    update: (delta, board, plugin) =>
      (delta.blocks?.rm ?? [])
        .filter((id) => Object.hasOwn(pluginViews(board, plugin), id))
        .map((id) => ({ op: "remove", path: "/plugins/" + plugin.package + "/" + plugin.id + "/views/" + id })),
  },
  start: ({ signal }) => {
    signal.addEventListener("abort", () => undefined);
  },
};
`;

// A block's UI module that draws with the controls core ships,
// as a package writes it.
const mergeModule = `import type { BlockModule } from "@blockr/core";
import { controls, strings } from "@blockr/core/controls";

type MergeState = { by?: string[]; all_x: boolean; all_y: boolean };

export const api = 1;

// The joins, each with the state args that make it.
const joins = [
  { id: "inner", name: "Inner", all_x: false, all_y: false },
  { id: "left", name: "Left", all_x: true, all_y: false },
  { id: "right", name: "Right", all_x: false, all_y: true },
  { id: "full", name: "Full", all_x: true, all_y: true },
];

const merge: BlockModule<MergeState> = {
  render({ el, host, signal }) {
    const ui = controls(host, signal);
    const by = ui.comboBox("by", {
      label: "By columns",
      selectionMode: "multiple",
      renderEmptyState: () => "No column is shared.",
    });
    ui.comboBox(
      (state) => joins.find((join) => join.all_x === state.all_x && join.all_y === state.all_y)?.id,
      (id) => {
        const join = joins.find((each) => each.id === id);
        return join === undefined ? {} : { all_x: join.all_x, all_y: join.all_y };
      },
      { label: "Join type", items: joins, isRequired: true },
    );
    ui.follow("shared", {
      loading() {
        by.setOutdated(true);
      },
      answer(answer) {
        by.setItems(strings(answer).map((id) => ({ id })));
        by.setOutdated(false);
      },
    });
    el.replaceChildren(ui.el);
    return ui.cleanup;
  },
};

export default merge;
`;

// A plugin class's module, whose default export is the class without its id,
// with the `ui` that draws the plugin of the class, by the name that the app
// gives it, and the storage, which gives the controls that a frontend draws
// and names a board to open as the page starts, as a package writes it.
const notesModule = `import type { Notification, PluginClass, PluginModule, Raised, StorageControl } from "@blockr/core";

export const api = 1;

const notes: PluginModule = {
  render({ el, core, plugin, signal }) {
    const draw = (): void => {
      el.textContent = core.plugins.appPlugins().get(plugin)?.name ?? "";
    };
    draw();
    const others = [...core.plugins.appPlugins().keys()].filter(
      (id) => id !== plugin && core.plugins.pluginClass(id).ui !== undefined,
    );
    const ends = others.map((id) => core.mountPlugin(el.appendChild(document.createElement("section")), id));
    const offFocus = core.focus.subscribe((block) => {
      el.dataset.focus = block ?? "";
    });
    const opened: Raised = { severity: "message", code: "notes_opened", message: "Notes opened." };
    const withdraw = core.notifications.notify(plugin, opened);
    signal.addEventListener("abort", withdraw);
    const off = core.store.subscribe(draw);
    return () => {
      off();
      offFocus();
      for (const end of ends) end();
    };
  },
};

export default {
  ui: notes,
  storage: {
    controls: ({ core }) => {
      const save: StorageControl = { kind: "button", id: "save", label: "Save", shortcut: "Mod+S", run: () => Promise.resolve() };
      const status: StorageControl = { kind: "status", id: "saved", text: core.store.board().name };
      return [save, { kind: "menu", id: "more", label: "More", items: [status] }];
    },
    subscribe: (listener) => {
      listener();
      return () => undefined;
    },
    load: ({ core, plugin }) =>
      Promise.resolve(
        core.lock.load
          ? undefined
          : {
              text: '{"format": 1}',
              loaded: (opened: boolean) => {
                if (!opened) core.notifications.notify(plugin, { severity: "warning", code: "notes_kept", message: "The notes did not open." });
              },
            },
      ),
  },
  start: ({ core, signal }) => {
    const off = core.notifications.subscribe((all: readonly Notification[]) => {
      const failing = all.some((n) => n.severity === "error" && n.source.kind === "r" && n.source.request.type === "evaluate");
      core.focus.set(failing ? null : core.focus.get());
    });
    signal.addEventListener("abort", off);
  },
} satisfies Omit<PluginClass, "id">;
`;

const headTest = `import { mount, stubBlockHost } from "@blockr/core/stubs";
import type { BlockFixture, StubBlockHost } from "@blockr/core/stubs";
import * as head from "./head-block.ts";

declare const fixture: BlockFixture;
const host: StubBlockHost<{ n: number; direction: "head" | "tail" }> = stubBlockHost(fixture, {
  context: { options: { "blockr.core": { n_rows: 10 } } },
});
const mounted = await mount(head, host);
await host.submit({ n: 2 });
mounted.unmount();
export const submitted: number = host.submitted.length;
`;

test.each(["bundler", "nodenext"] as const)(
  "a package's modules and their test type-check against what core ships, as %s resolution finds it",
  async (resolution) => {
    await installTypes();
    // Core's stubs load the stubs of blockr.ui, which make happy-dom do as a
    // browser does where blockr.ui's components need it.
    // Their declarations name React's types, so a package's test that mounts
    // on core's stubs type-checks with React and its types, as npm installs
    // React as the peer of `@blockr/core`.
    for (const name of ["react", "@types/react"]) {
      await mkdir(dirname(join(root, "node_modules", name)), { recursive: true });
      await symlink(join(repo, "node_modules", name), join(root, "node_modules", name), "dir");
    }
    await write({
      "package.json": JSON.stringify({ name: "blockr.test", private: true, type: "module" }),
      "src/head-block.ts": headModule,
      "src/head-block.test.ts": headTest,
      "src/merge-block.ts": mergeModule,
      "src/notes-plugin.ts": notesModule,
    });

    const sources = ["head-block.ts", "head-block.test.ts", "merge-block.ts", "notes-plugin.ts"].map((file) =>
      join(root, "src", file),
    );
    const program = ts.createProgram(sources, {
      target: ts.ScriptTarget.ES2022,
      lib: ["lib.es2022.d.ts", "lib.dom.d.ts"],
      module: resolution === "bundler" ? ts.ModuleKind.Preserve : ts.ModuleKind.NodeNext,
      moduleResolution: resolution === "bundler" ? ts.ModuleResolutionKind.Bundler : ts.ModuleResolutionKind.NodeNext,
      strict: true,
      verbatimModuleSyntax: true,
      allowImportingTsExtensions: true,
      noEmit: true,
      skipLibCheck: false,
      types: [],
    });

    const diagnostics = ts.getPreEmitDiagnostics(program).map((diagnostic) =>
      ts.flattenDiagnosticMessageText(diagnostic.messageText, "\n"),
    );
    expect(diagnostics).toEqual([]);
  },
  60_000,
);

test("a package's module mounts on the stubs that core ships, which answer from its class's fixture file", async () => {
  const stubs = (await import(pathToFileURL(join(repo, "inst/types/stubs/index.js")).href)) as Stubs;
  const fixture = JSON.parse(
    await readFile(join(repo, "tests/testthat/_snaps/transform-head/head_block.json"), "utf8"),
  ) as BlockFixture;
  const el = { textContent: "", title: "" } as unknown as HTMLElement;
  const host = stubs.stubBlockHost(fixture);
  const head: BlockModule = {
    render({ host: mountedHost }) {
      const draw = (): void => {
        el.textContent = JSON.stringify(mountedHost.state());
      };
      draw();
      void mountedHost.request("n_max").then((max) => {
        el.title = JSON.stringify(max);
      });
      return mountedHost.on("state", draw);
    },
  };

  const mounted = await stubs.mount({ api: 1, default: head }, host, el);
  await host.submit({ n: 10, direction: "tail" });
  await new Promise((done) => setTimeout(done, 0));
  mounted.unmount();

  expect(el.textContent).toBe('{"n":10,"direction":"tail"}');
  expect(el.title).toBe("[150]");
  await expect(host.submit({ n: 3 })).rejects.toThrow("which the fixture does not list");
});

// A renderer and a block's UI written in React on the React SDK that core
// ships and on blockr.ui's components, a block's UI that picks a colour with
// blockr.ui's colours, a block's UI in plain TypeScript on core's binding,
// and the build script that bundles them with core's build preset and with
// buildModules(), as a package writes them.
// A plugin's component follows the board, a block's status and the
// notifications about the block through the SDK, as the DAG's nodes do.
// Another shows the block's errors in the SDK's list of notifications, as the
// dock's card does.
const sdkFiles = {
  "src/text-renderer.tsx": `import type { TextOutput } from "@blockr/core";
import { outputRenderer } from "@blockr/core/react";

export const api = 1;

export default outputRenderer<TextOutput>(({ output }) => <pre>{output.text}</pre>);
`,
  "src/head-block.tsx": `import type { BlockHost } from "@blockr/core";
import { reactModule, useValue } from "@blockr/core/react";
import type { ModuleProps } from "@blockr/core/react";
import { Checkbox, FormLayout, NumberField } from "@blockr/ui";
import type { ReactElement } from "react";

type HeadState = { n: number; direction: "head" | "tail" };

function Head({ host }: ModuleProps<BlockHost<HeadState>>): ReactElement {
  const tail = useValue(
    host,
    (state) => state.direction === "tail",
    (value) => ({ direction: value === true ? "tail" : "head" }),
  );
  return (
    <FormLayout>
      <NumberField bound={useValue(host, "n")} label="Rows" minValue={1} step={1} />
      <Checkbox bound={tail}>From the end</Checkbox>
    </FormLayout>
  );
}

export const api = 1;

export default reactModule(Head);
`,
  "src/fill-block.tsx": `import type { BlockHost } from "@blockr/core";
import { reactModule, useValue } from "@blockr/core/react";
import type { ModuleProps } from "@blockr/core/react";
import { ColorArea, ColorField, ColorPicker, ColorSlider, ColorSwatchPicker, ColorSwatchPickerItem } from "@blockr/ui";
import type { Color } from "@blockr/ui";
import type { ReactElement } from "react";

type FillState = { fill: string };

function Fill({ host }: ModuleProps<BlockHost<FillState>>): ReactElement {
  const hex = (color: Color | null): string => color?.toString("hex") ?? "";
  return (
    <ColorPicker bound={useValue(host, "fill")} label="Fill">
      <ColorArea colorSpace="hsb" xChannel="saturation" yChannel="brightness" />
      <ColorSlider colorSpace="hsb" channel="hue" />
      <ColorField label="Hex" onChange={(color) => host.log.debug(hex(color))} />
      <ColorSwatchPicker aria-label="Palette">
        <ColorSwatchPickerItem color="#66c2a5" />
      </ColorSwatchPicker>
    </ColorPicker>
  );
}

export const api = 1;

export default reactModule(Fill);
`,
  "src/status-badge.tsx": `import type { BlockId, CoreApi } from "@blockr/core";
import { useBoard, useNotified, useStatus } from "@blockr/core/react";
import type { ReactElement } from "react";

export function StatusBadge({ core, block }: { core: CoreApi; block: BlockId }): ReactElement {
  const board = useBoard(core);
  const status = useStatus(core, block);
  const errors = useNotified(core, { block }).filter((notification) => notification.severity === "error");
  return (
    <span title={board.name} data-errors={errors.length}>
      {status?.status ?? "unevaluated"}
    </span>
  );
}
`,
  "src/block-errors.tsx": `import type { BlockId, CoreApi } from "@blockr/core";
import { NotificationList } from "@blockr/core/components";
import { useNotified } from "@blockr/core/react";
import type { ReactElement } from "react";

export function BlockErrors({ core, block }: { core: CoreApi; block: BlockId }): ReactElement {
  const errors = useNotified(core, { block }).filter((notification) => notification.severity === "error");
  return <NotificationList notifications={errors} aria-label="Errors" />;
}
`,
  "src/board-panel.tsx": `import type { CoreApi, Json, PluginClass } from "@blockr/core";
import { NameField } from "@blockr/core/components";
import { reactModule, runCommand, useBoard, useHistory } from "@blockr/core/react";
import { isObject, own } from "@blockr/core/util";
import { useState } from "react";
import type { ReactElement } from "react";

// The number of views that the state of a plugin holds. The helper isObject()
// narrows a Json to an object of Json, so that own() gives a Json.
export function viewCount(state: Json): number {
  const views = isObject(state) ? own(state, "views") : undefined;
  return isObject(views) ? Object.keys(views).length : 0;
}

function Panel({ core }: { core: CoreApi }): ReactElement {
  const name = useBoard(core, (board) => board.name);
  const { canUndo } = useHistory(core);
  const [renaming, setRenaming] = useState(false);
  const [byKeyboard, setByKeyboard] = useState(false);
  if (renaming) {
    return (
      <NameField
        label="Board name"
        name={name}
        onSubmit={(given) => {
          void runCommand(core, core.id("blockr.core", "change_board"), { name: given });
        }}
        onDone={(keyboard) => {
          setRenaming(false);
          setByKeyboard(keyboard);
        }}
      />
    );
  }
  return (
    <button type="button" disabled={!canUndo} data-keyboard={byKeyboard} onClick={() => setRenaming(true)}>
      {name}
    </button>
  );
}

export const api = 1;

export default { ui: reactModule(Panel) } satisfies Omit<PluginClass, "id">;
`,
  "src/head-plain.ts": `import type { BlockModule } from "@blockr/core";
import { bind } from "@blockr/core/binding";

type HeadState = { n: number; direction: "head" | "tail" };

export const api = 1;

const head: BlockModule<HeadState> = {
  render({ el, host }) {
    const input = document.createElement("input");
    const n = bind(host, "n", (value) => {
      input.value = typeof value === "number" ? String(value) : "";
    });
    // A number passes through wrong ones as the user types, so the input
    // submits it only as the user presses Enter or leaves the input.
    input.addEventListener("change", () => {
      void n.commit(Number(input.value));
    });
    const box = document.createElement("input");
    box.type = "checkbox";
    const tail = bind(
      host,
      (state) => state.direction === "tail",
      (value) => ({ direction: value === true ? "tail" : "head" }),
      (value) => {
        box.checked = value === true;
      },
    );
    box.addEventListener("change", () => {
      void tail.commit(box.checked);
    });
    el.replaceChildren(input, box);
    return () => {
      n.release();
      tail.release();
    };
  },
};

export default head;
`,
  "build.ts": `import * as esbuild from "esbuild";
import { buildModules, preset, typeSchemas } from "@blockr/core/build";

await esbuild.build({ ...preset, entryPoints: ["src/text-renderer.tsx", "src/head-block.tsx"], outdir: "inst/js" });

const types = typeSchemas("src/head-block.tsx", { tsconfig: "tsconfig.json" });
const written: string[] = await buildModules({
  root: ".",
  out: "inst/js",
  modules: [
    { name: "head-block", script: "src/head-block.tsx", schema: types("HeadState") },
    { name: "text-renderer", script: "src/text-renderer.tsx", stylesheet: "src/text-renderer.css", schema: null },
  ],
  vendors: [{ file: "src/vendor.ts", name: "vendor" }],
  kept: "src/licenses",
});
`,
};

test.each(["bundler", "nodenext"] as const)(
  "a package's modules on the React SDK, the components, the binding and the general helpers, and its build on the build preset and buildModules(), type-check against what core ships, as %s resolution finds them",
  async (resolution) => {
    await installTypes();
    // The React that npm installs with `@blockr/core`, and what a package
    // installs to type its modules in React and build them.
    for (const name of ["react", "@types/react", "esbuild"]) {
      await mkdir(dirname(join(root, "node_modules", name)), { recursive: true });
      await symlink(join(repo, "node_modules", name), join(root, "node_modules", name), "dir");
    }
    await write({ "package.json": JSON.stringify({ name: "blockr.test", private: true, type: "module" }), ...sdkFiles });

    const program = ts.createProgram(
      Object.keys(sdkFiles).map((file) => join(root, file)),
      {
        target: ts.ScriptTarget.ES2022,
        // The declarations of React Aria, which those of blockr.ui's
        // components name, use the types of Intl that ES2023 adds.
        lib: ["lib.es2023.d.ts", "lib.dom.d.ts"],
        module: resolution === "bundler" ? ts.ModuleKind.Preserve : ts.ModuleKind.NodeNext,
        moduleResolution: resolution === "bundler" ? ts.ModuleResolutionKind.Bundler : ts.ModuleResolutionKind.NodeNext,
        jsx: ts.JsxEmit.ReactJSX,
        strict: true,
        verbatimModuleSyntax: true,
        allowImportingTsExtensions: true,
        noEmit: true,
        skipLibCheck: false,
        types: [],
      },
    );

    const diagnostics = ts.getPreEmitDiagnostics(program).map((diagnostic) =>
      ts.flattenDiagnosticMessageText(diagnostic.messageText, "\n"),
    );
    expect(diagnostics).toEqual([]);
  },
  60_000,
);
