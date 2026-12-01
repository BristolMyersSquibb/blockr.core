// @vitest-environment node

// The JSON Schemas that typeSchemas() makes of a package's types.
// Each test writes the types of a state into a package of its own, with core's
// declarations in its node_modules, as npm installs them.

import { mkdir, mkdtemp, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { afterEach, beforeEach, expect, test } from "vitest";
import { typeSchemas } from "./schema.ts";

let root: string;

beforeEach(async () => {
  root = await mkdtemp(join(tmpdir(), "blockr-core-schema-"));
});

afterEach(async () => {
  await rm(root, { recursive: true, force: true });
});

// Writes a package with the state's types given and the declarations of core
// that they import, and gives the schemas of the state's types.
async function stateSchemas(types: readonly string[]): Promise<ReturnType<typeof typeSchemas>> {
  const files = {
    "tsconfig.client.json": JSON.stringify({ compilerOptions: { module: "preserve", types: [] } }),
    "node_modules/@blockr/core/package.json": JSON.stringify({ name: "@blockr/core", types: "index.d.ts" }),
    "node_modules/@blockr/core/index.d.ts": [
      "/** A block's id. */",
      "export type BlockId = string;",
      "/** A stack of blocks. */",
      "export interface Stack {",
      "  /** The stack's name. */",
      "  readonly name: string;",
      "  /**",
      "   * The stack's color.",
      "   * @pattern ^#[0-9a-f]{6}$",
      "   */",
      "  readonly color: string;",
      "}",
      "",
    ].join("\n"),
    "srcts/state/types.ts": [...types, ""].join("\n"),
  };
  for (const [path, content] of Object.entries(files)) {
    const file = join(root, path);
    await mkdir(dirname(file), { recursive: true });
    await writeFile(file, content);
  }
  return typeSchemas(join(root, "srcts", "state", "types.ts"), { tsconfig: join(root, "tsconfig.client.json") });
}

test("takes the descriptions from the package's own comments, and none from core's, whose keywords stay", async () => {
  const schema = (
    await stateSchemas([
      'import type { BlockId, Stack } from "@blockr/core";',
      "export type { BlockId };",
      "/** The state. */",
      "export type State = {",
      "  /** The block that the state is about. */",
      "  readonly block: BlockId;",
      "  readonly stack: Stack;",
      "  readonly part: Part;",
      "};",
      "/** A part of a stack. */",
      'export type Part = Pick<Stack, "name">;',
    ])
  )("State");

  // The package's own comments, on its types and on a property that names a
  // type of core's.
  expect(schema).toMatchObject({
    description: "The state.",
    properties: { block: { $ref: "#/definitions/BlockId", description: "The block that the state is about." } },
  });
  expect(schema).toHaveProperty(["definitions", "Part", "description"], "A part of a stack.");

  // A type of core's gets no description, even where the package's file exports
  // it again, and neither do its properties, which keep their keywords.
  expect(schema).toHaveProperty(["definitions", "BlockId"], { type: "string" });
  expect(schema).toHaveProperty(["definitions", "Stack"], {
    type: "object",
    properties: { name: { type: "string" }, color: { type: "string", pattern: "^#[0-9a-f]{6}$" } },
    required: ["name", "color"],
    additionalProperties: false,
  });

  // The package's own type, which takes a property of core's type, takes no
  // description for it.
  expect(schema).toHaveProperty(["definitions", "Part", "properties", "name"], { type: "string" });
}, 60_000);

test("allows no property that a type does not declare unless asked, and gives no definitions where it refers to none", async () => {
  const types = ["export type State = { readonly n: number };"];

  expect((await stateSchemas(types))("State")).toEqual({
    $schema: "http://json-schema.org/draft-07/schema#",
    type: "object",
    properties: { n: { type: "number" } },
    required: ["n"],
    additionalProperties: false,
  });

  const open = typeSchemas(join(root, "srcts", "state", "types.ts"), {
    tsconfig: join(root, "tsconfig.client.json"),
    additionalProperties: true,
  });
  expect(open("State")).not.toHaveProperty("additionalProperties");
}, 60_000);
