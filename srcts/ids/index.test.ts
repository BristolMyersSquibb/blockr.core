// @vitest-environment node

// What core ships as `@blockr/core/ids`: how a message names an id, and
// whether a value holds one as JSON holds one, for code that gets no `core`.

import { describe, expect, test } from "vitest";
import { interned } from "../internal/index.ts";
import { idText, isIdRecord } from "./index.ts";

describe("idText()", () => {
  test("names an id as core's messages do, and one that an app script defines by its id alone", () => {
    expect(idText({ package: "blockr.core", id: "head_block" })).toBe("head_block of blockr.core");
    expect(idText({ package: null, id: "my_block" })).toBe("my_block");
  });

  test("names the Id that core makes of a pair as it names the pair", () => {
    expect(idText(interned("blockr.dock", "dock_plugin"))).toBe("dock_plugin of blockr.dock");
  });
});

describe("isIdRecord()", () => {
  test("takes the pairs that CoreApi's id() takes, and the Id that it gives", () => {
    expect(isIdRecord({ package: "blockr.core", id: "head_block" })).toBe(true);
    expect(isIdRecord({ id: "head_block", package: "blockr.core" })).toBe(true);
    expect(isIdRecord(interned("blockr.core", "head_block"))).toBe(true);
  });

  test("takes a package of null only where it is nullable", () => {
    expect(isIdRecord({ package: null, id: "my_block" })).toBe(false);
    expect(isIdRecord({ package: null, id: "my_block" }, true)).toBe(true);
  });

  test("takes any package that is a non-empty string, and refuses an empty package and an empty id", () => {
    for (const pkg of ["blockr core", "a", "1pkg", "pkg."]) {
      expect(isIdRecord({ package: pkg, id: "head_block" })).toBe(true);
    }
    expect(isIdRecord({ package: "", id: "head_block" })).toBe(false);
    expect(isIdRecord({ package: "blockr.core", id: "" })).toBe(false);
    expect(isIdRecord({ package: "blockr.core", id: 3 })).toBe(false);
  });

  test("refuses what holds more or less than an id", () => {
    expect(isIdRecord({ package: "blockr.core" })).toBe(false);
    expect(isIdRecord({ package: "blockr.core", id: "head_block", name: "Head" })).toBe(false);
    expect(isIdRecord(["blockr.core", "head_block"])).toBe(false);
    expect(isIdRecord("head_block of blockr.core")).toBe(false);
    expect(isIdRecord(null)).toBe(false);
  });
});
