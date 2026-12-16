// The rule of core's searches, matchesSearch() of `@blockr/core/util`, on the
// examples of core's own searches and on texts and queries that the tests
// generate, with properties fixed before the run.

import { describe, expect, test } from "vitest";
import { pick, seeded } from "../testing/random.ts";
import { matchesSearch } from "./index.ts";

// The texts by which core's block picker finds the block class head/tail
// block: its name, description, id, category, package and keywords.
const HEAD = ["head/tail block", "Data head/tail", "head_block", "transform", "blockr.core", "head", "tail", "first", "last", "rows", "limit"];

describe("matchesSearch()", () => {
  test("matches where each word sits in one of the texts, in any order and in any of them", () => {
    for (const query of ["head", "head/tail", "transform", "head core", "core head", "first rows", "tail block", "data head"]) {
      expect([query, matchesSearch(query, HEAD)]).toEqual([query, true]);
    }
    expect(matchesSearch("head merge", HEAD)).toBe(false);
  });

  test("compares without regard to case or accents", () => {
    expect(matchesSearch("cafe", ["Café"])).toBe(true);
    expect(matchesSearch("CAFÉ", ["cafe"])).toBe(true);
    expect(matchesSearch("Naïve DATA", ["naive", "data"])).toBe(true);
    expect(matchesSearch("istanbul", ["İstanbul"])).toBe(true);
  });

  test("keeps a diacritic that stands on its own, rather than an accent on a letter", () => {
    expect([matchesSearch("x^2", ["X^2"]), matchesSearch("x^2", ["x2"])]).toEqual([true, false]);
    expect([matchesSearch("·", ["b · head"]), matchesSearch("·", ["head"])]).toEqual([true, false]);
  });

  test("keeps with a phrase what its words keep, as the options of a select of blocks show", () => {
    const options = [
      ["Dataset", "b · dataset block", "b"],
      ["Dataset 2", "c · dataset block", "c"],
      ["Head", "d · head/tail block", "d"],
    ];
    const kept = (query: string): string[] => options.filter((texts) => matchesSearch(query, texts)).map((texts) => texts[2] ?? "");
    expect(kept("b ·")).toEqual(kept("b"));
    expect(kept("b")).toEqual(["b", "c", "d"]);
    expect(kept("dataset 2")).toEqual(["c"]);
  });

  test("matches every item where the query holds no word, and no item without texts where it holds one", () => {
    expect([matchesSearch("", HEAD), matchesSearch("  \t ", HEAD), matchesSearch("", [])]).toEqual([true, true, true]);
    expect(matchesSearch("head", [])).toBe(false);
  });

  test("does not find a word across two texts", () => {
    expect(matchesSearch("adta", ["head", "tail"])).toBe(false);
    expect(matchesSearch("adta", ["headtail"])).toBe(true);
  });
});

describe("matchesSearch() on generated texts and queries", () => {
  // Letters in both cases, some with accents, digits and marks.
  // "q" is left out, so that a word of it sits in no text.
  const LETTERS = Array.from("abcdeéèfghiïjklmnoöprstuüvwxyzABCDEÉFGHIJKLMNOÖPRSTUVWXYZ0123456789/_.·^-");

  const draws = (seed: number, n: number): (() => number)[] => Array.from({ length: n }, (_, i) => seeded(seed + i));

  function word(next: () => number, length = 1 + Math.floor(next() * 6)): string {
    return Array.from({ length }, () => pick(next, LETTERS)).join("");
  }

  // A text of one to four words, as a name or a description is.
  function text(next: () => number): string {
    return Array.from({ length: 1 + Math.floor(next() * 4) }, () => word(next)).join(" ");
  }

  function textsOf(next: () => number): string[] {
    return Array.from({ length: 1 + Math.floor(next() * 4) }, () => text(next));
  }

  // A query of words that each come from one of the texts or from nowhere.
  function query(next: () => number, texts: readonly string[]): string {
    return Array.from({ length: 1 + Math.floor(next() * 3) }, () => {
      if (next() < 0.3) return word(next);
      const from = pick(next, texts).replace(/\s+/g, "");
      const start = Math.floor(next() * from.length);
      return from.slice(start, start + 1 + Math.floor(next() * 4)) || "a";
    }).join(" ");
  }

  test("keeps every item that the whole query keeps, as a part of one of its texts", () => {
    for (const next of draws(1, 500)) {
      const texts = textsOf(next);
      const from = pick(next, texts);
      const start = Math.floor(next() * from.length);
      const part = from.slice(start, start + 1 + Math.floor(next() * 12));
      expect([texts, part, matchesSearch(part, texts)]).toEqual([texts, part, true]);
    }
  });

  test("gives the same answer for the words of a query in any order", () => {
    for (const next of draws(1000, 500)) {
      const texts = textsOf(next);
      const words = query(next, texts).split(" ");
      const turned = [...words].reverse().join(" ");
      expect([texts, turned, matchesSearch(turned, texts)]).toEqual([texts, turned, matchesSearch(words.join(" "), texts)]);
    }
  });

  test("gives the same answer whatever whitespace separates the words of a query and surrounds them", () => {
    const SPACES = [" ", "  ", "\t", "\n", "\u00a0", " \t "];
    for (const next of draws(1500, 500)) {
      const texts = textsOf(next);
      const q = query(next, texts);
      const spaced = pick(next, SPACES) + q.split(" ").join(pick(next, SPACES)) + pick(next, SPACES);
      expect([texts, spaced, matchesSearch(spaced, texts)]).toEqual([texts, spaced, matchesSearch(q, texts)]);
    }
  });

  test("gives the same answer whatever the case of the query, and with accents on the texts' letters", () => {
    const accents: Readonly<Record<string, string>> = { a: "á", e: "ê", i: "í", o: "ò", u: "ú", A: "Å", E: "Ë" };
    for (const next of draws(2000, 500)) {
      const texts = textsOf(next);
      const q = query(next, texts);
      const accented = texts.map((t) => t.replace(/[aeiouAE]/g, (c) => accents[c] ?? c));
      const answer = matchesSearch(q, texts);
      expect([texts, q, matchesSearch(q.toUpperCase(), texts), matchesSearch(q, accented)]).toEqual([texts, q, answer, answer]);
    }
  });

  test("matches no item once the query holds a word that sits in none of its texts", () => {
    for (const next of draws(3000, 500)) {
      const texts = textsOf(next);
      const q = `${query(next, texts)} q${word(next)}`;
      expect([texts, q, matchesSearch(q, texts)]).toEqual([texts, q, false]);
    }
  });

  test("does not find a word that only the end of one text and the start of the next hold together", () => {
    let tried = 0;
    for (const next of draws(4000, 500)) {
      const [x, y] = [word(next, 3 + Math.floor(next() * 4)), word(next, 3 + Math.floor(next() * 4))];
      const across = x.slice(-1 - Math.floor(next() * 2)) + y.slice(0, 1 + Math.floor(next() * 2));
      // A word that x or y holds alone matches through that one text, so only
      // the other words can show that the rule does not join two texts.
      if (matchesSearch(across, [x]) || matchesSearch(across, [y])) continue;
      tried++;
      expect([x, y, across, matchesSearch(across, [x, y]), matchesSearch(across, [x + y])]).toEqual([x, y, across, false, true]);
    }
    expect(tried).toBeGreaterThan(400);
  });
});
