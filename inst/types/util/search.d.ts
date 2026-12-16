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
export declare function matchesSearch(query: string, texts: readonly string[]): boolean;
