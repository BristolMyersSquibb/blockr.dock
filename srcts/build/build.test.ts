// @vitest-environment node

// The JSON Schema that the build writes of the dock plugin's state.
// Each test writes the types of a state into a package of its own, with
// core's declarations in its node_modules, as npm installs them.

import { mkdir, mkdtemp, readFile, rm, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { afterEach, beforeEach, expect, test } from "vitest";
import { stateSchema } from "./build.ts";

let root: string;

beforeEach(async () => {
  root = await mkdtemp(join(tmpdir(), "blockr-dock-build-"));
});

afterEach(async () => {
  await rm(root, { recursive: true, force: true });
});

async function write(files: Readonly<Record<string, string>>): Promise<void> {
  for (const [path, content] of Object.entries(files)) {
    const file = join(root, path);
    await mkdir(dirname(file), { recursive: true });
    await writeFile(file, content);
  }
}

test("keeps the comments on the dock's own types as their descriptions, and leaves out those on core's", async () => {
  await write({
    "tsconfig.client.json": JSON.stringify({ compilerOptions: { module: "preserve", types: [] } }),
    "node_modules/@blockr/core/package.json": JSON.stringify({ name: "@blockr/core", types: "index.d.ts" }),
    "node_modules/@blockr/core/index.d.ts": "/** A block's id. */\nexport type BlockId = string;\n",
    "srcts/state/types.ts": [
      'import type { BlockId } from "@blockr/core";',
      "/** The dock's state. */",
      "export type DockState = {",
      "  /** Every view, by its id. */",
      "  readonly views: Keyed<View>;",
      "  /** The block that the dock shows. */",
      "  readonly block: BlockId;",
      "};",
      "/** A view. */",
      "export type View = { readonly name: string };",
      "/** A value for each view, by the view's id. */",
      "export type Keyed<T> = Readonly<Record<string, T>>;",
      "",
    ].join("\n"),
  });

  const out = join(root, "inst", "js");
  await mkdir(out, { recursive: true });
  expect(await stateSchema(root, out)).toEqual([join("inst", "js", "dock.schema.json")]);

  const schema: unknown = JSON.parse(await readFile(join(out, "dock.schema.json"), "utf8"));

  // The definition of core's type keeps the type, without core's comment.
  expect(schema).toHaveProperty(["definitions", "BlockId"], { type: "string" });

  // The dock's own types keep their comments, a generic one's included, and so
  // does the dock's property that names core's type.
  expect(schema).toHaveProperty(["definitions", "View", "description"], "A view.");
  expect(schema).toHaveProperty(["definitions", "Keyed<View>", "description"], "A value for each view, by the view's id.");
  expect(schema).toMatchObject({
    description: "The dock's state.",
    properties: {
      block: { $ref: "#/definitions/BlockId", description: "The block that the dock shows." },
    },
  });
});
