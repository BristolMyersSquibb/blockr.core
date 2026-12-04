// @vitest-environment node

// The general helpers that core ships as `@blockr/core/util`, for code that
// gets no `core`: those for plain data, for errors and for the text of
// messages, and the one that names a board's file.
// The two that move a JSON file need a page, so ./files.test.ts tests them.

import { describe, expect, test } from "vitest";
import { asError, asLogical, asNumber, errorMessage, fileName, isObject, jsonEqual, listing, own } from "./index.ts";

describe("own()", () => {
  test("gives the value that the record holds under the key itself, and never one off the prototype", () => {
    const record: Readonly<Record<string, number>> = { a: 1 };
    expect(own(record, "a")).toBe(1);
    expect(own(record, "b")).toBeUndefined();
    expect(own(record, "constructor")).toBeUndefined();
    expect(own(record, "toString")).toBeUndefined();
  });
});

describe("errorMessage() and asError()", () => {
  test("give the message of an Error, and a thrown value that is no Error as a string", () => {
    const error = new TypeError("bad value");
    expect(errorMessage(error)).toBe("bad value");
    expect(errorMessage("timed out")).toBe("timed out");
    expect(errorMessage(3)).toBe("3");

    expect(asError(error)).toBe(error);
    expect(asError("timed out")).toBeInstanceOf(Error);
    expect(asError("timed out").message).toBe("timed out");
  });
});

describe("isObject()", () => {
  test("takes an object, but neither an array nor null nor a scalar", () => {
    expect(isObject({ a: 1 })).toBe(true);
    expect(isObject({})).toBe(true);
    for (const value of [[1], null, "a", 1, true, undefined]) {
      expect(isObject(value)).toBe(false);
    }
  });
});

describe("jsonEqual()", () => {
  test("finds the same scalars, arrays of equal values in the same order, and objects of equal values in any order equal", () => {
    expect(jsonEqual(1, 1)).toBe(true);
    expect(jsonEqual("a", "a")).toBe(true);
    expect(jsonEqual(null, null)).toBe(true);
    expect(jsonEqual([1, [2, { a: 3 }]], [1, [2, { a: 3 }]])).toBe(true);
    expect(jsonEqual({ a: 1, b: { c: [2] } }, { b: { c: [2] }, a: 1 })).toBe(true);
  });

  test("finds values of another kind, order, length or key unequal", () => {
    expect(jsonEqual(1, "1")).toBe(false);
    expect(jsonEqual([1, 2], [2, 1])).toBe(false);
    expect(jsonEqual([1], [1, 2])).toBe(false);
    expect(jsonEqual({ a: 1 }, { a: 1, b: 2 })).toBe(false);
    expect(jsonEqual({ a: 1 }, { b: 1 })).toBe(false);
    expect(jsonEqual([], {})).toBe(false);
    expect(jsonEqual({ a: null }, {})).toBe(false);
  });
});

describe("listing()", () => {
  test("lists items in prose", () => {
    expect(listing([])).toBe("");
    expect(listing(["a"])).toBe("a");
    expect(listing(["a", "b"])).toBe("a and b");
    expect(listing(["a", "b", "c"])).toBe("a, b and c");
  });
});

describe("fileName()", () => {
  test("names a board's file by the board's id and the local time, as today's stack does", () => {
    expect(fileName({ id: "brisk_otter" }, new Date(2026, 10, 6, 14, 3, 9))).toBe("brisk_otter_2026-11-06_14-03-09.json");
    // Each part of the date and the time takes two digits, the year four.
    expect(fileName({ id: "brisk_otter" }, new Date(2027, 0, 2, 3, 4, 5))).toBe("brisk_otter_2027-01-02_03-04-05.json");
  });
});

describe("asNumber() and asLogical()", () => {
  test("read a number from text, or NaN where the text holds no finite number", () => {
    expect(asNumber("3")).toBe(3);
    expect(asNumber(" 2.5 ")).toBe(2.5);
    expect(asNumber("1e3")).toBe(1000);
    for (const text of ["", "  ", "a", "Inf", "NaN"]) {
      expect(asNumber(text)).toBeNaN();
    }
  });

  test("read a logical as R's as.logical() reads the text without the spaces around it, or undefined where R reads NA", () => {
    for (const text of ["TRUE", "true", "True", "T", " TRUE "]) {
      expect(asLogical(text)).toBe(true);
    }
    for (const text of ["FALSE", "false", "False", "F"]) {
      expect(asLogical(text)).toBe(false);
    }
    for (const text of ["", "yes", "1", "tRUE"]) {
      expect(asLogical(text)).toBeUndefined();
    }
  });
});
