// @vitest-environment node

import { existsSync } from "node:fs";
import { mkdir, mkdtemp, readdir, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { afterEach, beforeEach, expect, test } from "vitest";
import type { PackageModule } from "./modules.ts";
import { buildModules } from "./modules.ts";

let root: string;

beforeEach(async () => {
  root = await mkdtemp(join(tmpdir(), "blockr-core-modules-"));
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

// A package from npm with a script and a stylesheet, which the fixtures' vendor files bundle.
const PAD = {
  "node_modules/@acme/pad/package.json": '{ "name": "@acme/pad", "version": "1.2.3", "type": "module", "main": "index.js" }\n',
  "node_modules/@acme/pad/index.js": "export const pad = (s, n) => String(s).padStart(n);\n",
  "node_modules/@acme/pad/pad.css": ".pad { padding: 1px; }\n",
  "node_modules/@acme/pad/LICENSE": "The license of pad.\n",
};

// The module of a plugin class, with its stylesheet, which imports the schema of its state,
// and a module that ships no schema.
const NOTE = {
  "srcts/modules/note/index.ts":
    'import schema from "../../../inst/js/note.schema.json" with { type: "json" };\nexport const note = { schema, title: "Note" };\n',
  "srcts/modules/note/index.css": ".note { color: var(--bk-color-foreground); }\n",
  "srcts/modules/plain/index.ts": 'export const plain = "plain";\n',
};

const STATE = { type: "object", properties: { text: { type: "string" } }, additionalProperties: false } as const;

const MODULES: readonly PackageModule[] = [
  { name: "note", script: "srcts/modules/note/index.ts", stylesheet: "srcts/modules/note/index.css", schema: STATE },
  { name: "plain", script: "srcts/modules/plain/index.ts", schema: null },
];

test("bundles each module into a file of its name, beside its stylesheet and the schema that it ships, and gives the files that it wrote", async () => {
  await write(NOTE);

  const written = await buildModules({ root, out: "inst/js", modules: MODULES });

  expect(written).toEqual(
    ["note.css", "note.js", "note.schema.json", "plain.js", "preload.json"].map((file) => `inst/js/${file}`),
  );
  const out = join(root, "inst/js");
  expect(JSON.parse(await readFile(join(out, "note.schema.json"), "utf8"))).toEqual(STATE);
  // The schema is written before the modules are bundled, so the module that imports it holds it.
  const note = await readFile(join(out, "note.js"), "utf8");
  expect(note).toContain('title: "Note"');
  expect(note).toContain('text: {\n      type: "string"');
  expect(await readFile(join(out, "note.css"), "utf8")).toContain(".note {\n  color: var(--bk-color-foreground);\n}");
  // Nothing imports another file up front, and no file holds code from npm.
  expect(JSON.parse(await readFile(join(out, "preload.json"), "utf8"))).toEqual({});
  expect(existsSync(join(out, "LICENSES"))).toBe(false);
});

test("empties the directory first, so that no file is left of a module that is gone", async () => {
  await write({ ...NOTE, "inst/js/gone.js": "export const gone = true;\n" });

  await buildModules({ root, out: "inst/js", modules: MODULES });

  expect(existsSync(join(root, "inst/js/gone.js"))).toBe(false);
});

test("bundles each vendor file into a bundle of its own, which the modules and the stylesheets import, and lists what the bundles hold and import", async () => {
  await write({
    ...PAD,
    "srcts/vendor.ts": 'export { pad } from "@acme/pad";\n',
    "srcts/vendor.css": '@import "@acme/pad/pad.css";\n',
    "srcts/modules/note/index.ts": 'import { pad } from "../../vendor.ts";\nexport const title = pad("Note", 6);\n',
    "srcts/modules/note/index.css": '@import "../../vendor.css";\n.note { color: var(--bk-color-foreground); }\n',
  });

  const written = await buildModules({
    root,
    out: "inst/js",
    modules: [{ name: "note", script: "srcts/modules/note/index.ts", stylesheet: "srcts/modules/note/index.css", schema: null }],
    vendors: [
      { file: "srcts/vendor.ts", name: "vendor" },
      { file: "srcts/vendor.css", name: "vendor" },
    ],
  });

  const out = join(root, "inst/js");
  const files = await readdir(out);
  const script = files.find((file) => /^vendor-[A-Z0-9]{8}\.js$/.test(file)) ?? "";
  const sheet = files.find((file) => /^vendor-[A-Z0-9]{8}\.css$/.test(file)) ?? "";
  expect(written).toEqual(
    ["LICENSES", "note.css", "note.js", "preload.json", sheet, script].map((file) => `inst/js/${file}`).sort(),
  );
  // The module and its stylesheet import the bundles by their names, and hold none of the package's code.
  const note = await readFile(join(out, "note.js"), "utf8");
  expect(note).toContain(`from "./${script}"`);
  expect(note).not.toContain("padStart");
  const css = await readFile(join(out, "note.css"), "utf8");
  expect(css).toContain(`@import "./${sheet}";`);
  expect(css).not.toContain("padding");
  expect(JSON.parse(await readFile(join(out, "preload.json"), "utf8"))).toEqual({
    "note.css": [`./${sheet}`],
    "note.js": [`./${script}`],
  });
  // Each bundle holds the package's code, whose license LICENSES gives once.
  expect(await readFile(join(out, "LICENSES"), "utf8")).toContain(`@acme/pad 1.2.3, in ${sheet} and ${script}\n\nThe license of pad.\n`);
});

test("takes the license of a package that npm installs without one from the directory of kept license files", async () => {
  await write({
    "node_modules/@acme/bare/package.json": '{ "name": "@acme/bare", "version": "0.1.0", "type": "module", "main": "index.js" }\n',
    "node_modules/@acme/bare/index.js": "export const bare = (s) => s.trim();\n",
    "srcts/build/licenses/@acme/bare/LICENSE": "The kept license of bare.\n",
    "srcts/vendor.ts": 'export { bare } from "@acme/bare";\n',
    "srcts/modules/plain/index.ts": 'import { bare } from "../../vendor.ts";\nexport const plain = bare(" plain ");\n',
  });
  const modules = [{ name: "plain", script: "srcts/modules/plain/index.ts", schema: null }];
  const vendors = [{ file: "srcts/vendor.ts", name: "vendor" }];

  await expect(buildModules({ root, out: "inst/js", modules, vendors })).rejects.toThrow("@acme/bare");

  await buildModules({ root, out: "inst/js", modules, vendors, kept: "srcts/build/licenses" });

  expect(await readFile(join(root, "inst/js/LICENSES"), "utf8")).toContain("The kept license of bare.\n");
});

test("fails where a module would bundle a package from node_modules, through the vendor check", async () => {
  await write({
    ...PAD,
    "srcts/modules/plain/index.ts": 'import { pad } from "@acme/pad";\nexport const plain = pad("plain", 6);\n',
  });

  await expect(
    buildModules({ root, out: "inst/js", modules: [{ name: "plain", script: "srcts/modules/plain/index.ts", schema: null }] }),
  ).rejects.toThrow("The build put code of @acme/pad, from node_modules, into inst/js/plain.js.");
});

test("fails where esbuild warns", async () => {
  await write({ "srcts/modules/plain/index.ts": "export const plain = { a: 1, a: 2 };\n" });

  await expect(
    buildModules({ root, out: "inst/js", modules: [{ name: "plain", script: "srcts/modules/plain/index.ts", schema: null }] }),
  ).rejects.toThrow("esbuild warned, as printed above");
});

test("fails where a stylesheet sets a variable of blockr.ui's, through the theme check", async () => {
  await write({ ...NOTE, "srcts/modules/note/index.css": ".note { --bk-color-card: #fff; }\n" });

  await expect(buildModules({ root, out: "inst/js", modules: MODULES })).rejects.toThrow(
    "The stylesheet sets --bk-color-card, but only blockr.ui's stylesheet sets variables under --bk-.",
  );
});

test("checks the classes in the package's code that a module holds, and not in the code that no module holds", async () => {
  await write({
    ...NOTE,
    "srcts/modules/plain/index.ts": 'import { banner } from "./banner.ts";\nexport const plain = banner;\n',
    "srcts/modules/plain/banner.ts": 'export const banner = "plain:bg-red-500";\n',
    "srcts/modules/plain/index.test.ts": 'export const tried = "plain:bg-blue-600";\n',
  });

  await expect(buildModules({ root, out: "inst/js", modules: MODULES })).rejects.toThrow(
    /srcts\/modules\/plain\/banner\.ts:1: plain:bg-red-500 names red-500 of Tailwind's palette/,
  );

  await write({ "srcts/modules/plain/banner.ts": 'export const banner = "banner";\n' });

  await expect(buildModules({ root, out: "inst/js", modules: MODULES })).resolves.toContain("inst/js/plain.js");
});

test("refuses two modules of one name, whose files would replace each other", async () => {
  await write(NOTE);

  await expect(
    buildModules({ root, out: "inst/js", modules: [...MODULES, { name: "note", script: "srcts/modules/plain/index.ts", schema: null }] }),
  ).rejects.toThrow("The name note names more than one module, whose files would replace each other.");
});

test("refuses a module that names no schema, not even null, before it empties the directory", async () => {
  await write({ ...NOTE, "inst/js/plain.js": "export const plain = 'built';\n" });
  const plain = { name: "plain", script: "srcts/modules/plain/index.ts" } as unknown as PackageModule;

  await expect(buildModules({ root, out: "inst/js", modules: [plain] })).rejects.toThrow(
    "The module plain names no schema. Give each module the JSON Schema that it ships, or null if it ships none.",
  );
  expect(existsSync(join(root, "inst/js/plain.js"))).toBe(true);
});
