// The search of a select of core's UIs whose items the user finds by more
// than their names, such as a block by its id or a block class by a keyword.
// The select keeps the items that useFiltered() below finds for what the user
// typed into its field, so that "b ·" finds the block b by its detail
// "b · dataset block".
// The select takes them as its `items`, which React Aria leaves to its caller
// to filter, with the handlers below: the field's text, as the user types,
// and the list's opening by a press, which shows all items again, where the
// field shows the pick.
// The search may start from a text, such as the one that the user typed into
// the filter of a quick action, which the select's field then holds as it
// shows. Opening the list keeps that text until the field's text first
// changes, since the field shows no pick until then.
// Its list says `none` where there is no item at all, and "No matches" where
// the search keeps none.
// The props are the select's, so that it takes them all at once.

import { useState } from "react";
import { useFilter } from "@blockr/ui";

export interface Search<T> {
  readonly items: readonly T[];
  readonly onInputChange: (text: string) => void;
  readonly onOpenChange: (isOpen: boolean, trigger?: string) => void;
  readonly renderEmptyState: () => string;
}

// The items that a search finds: those one of whose texts holds the query, as
// one text, by `contains()` of React Aria's `useFilter()`.
// The search ignores case and accents by the rules of the browser's language,
// so that in a Turkish browser "iris" does not find "Iris".
// The search ignores spaces around the query, so that a query of spaces alone
// finds every item.
export function useFiltered<T>(items: readonly T[], texts: (item: T) => readonly string[], query: string): readonly T[] {
  const { contains } = useFilter({ sensitivity: "base" });
  const needle = query.trim();
  return needle === "" ? items : items.filter((item) => texts(item).some((text) => contains(text, needle)));
}

export function useSearch<T>(all: readonly T[], texts: (item: T) => readonly string[], none = "No options", start = ""): Search<T> {
  const [query, setQuery] = useState(start);
  // Whether the query is still the text that the search started from.
  const [started, setStarted] = useState(start !== "");
  const items = useFiltered(all, texts, query);
  return {
    items,
    onInputChange: (text) => {
      setStarted(false);
      setQuery(text);
    },
    onOpenChange: (isOpen, trigger) => {
      if (isOpen && trigger === "manual" && !started) setQuery("");
    },
    renderEmptyState: () => (all.length === 0 ? none : "No matches"),
  };
}
