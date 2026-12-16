// The one rule by which core's searches keep what the user searches for,
// which core ships to packages in `@blockr/core/util` (./index.ts), so that a
// package's searches keep the same items as core's.
// Core's selects keep their options by it (../ui/search.ts), and so do the
// tables of the Edit board plugin (../ui/table.tsx) and the filter of a quick
// action (../actions/quick.ts), which core's runtime draws.
// Core's runtime loads no React Aria, so the rule compares text by core's own
// folding, not by the `contains()` of React Aria's `useFilter()`.

/**
 * Whether an item matches what the user typed into a search, by the item's
 * texts, such as its name, its ID and its description: whether each word of
 * the query sits in one of the texts.
 * The words may come in any order, and each may sit in another of the texts.
 * So "head core" finds the block class "head/tail block" of the package
 * "blockr.core".
 * It compares the words and the texts in lower case and without accents, so
 * that "cafe" finds "Café".
 * A query of no words, such as "", matches every item.
 */
export function matchesSearch(query: string, texts: readonly string[]): boolean {
  const words = folded(query)
    .split(/\s+/)
    .filter((word) => word !== "");
  const folds = texts.map(folded);
  return words.every((word) => folds.some((text) => text.includes(word)));
}

// Text as the search compares it: in lower case, and without the marks that
// Unicode counts as diacritics, such as accents and the dot in "b · head".
function folded(text: string): string {
  return text.normalize("NFD").replace(/\p{Diacritic}/gu, "").toLocaleLowerCase();
}
