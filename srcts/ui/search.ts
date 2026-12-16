// The search of a select of core's UIs whose items the user finds by more
// than their names, such as a block by its id or a block class by a keyword.
// It keeps the items that match what the user typed into the select's field,
// by the rule of core's searches, matchesSearch() of core's util: each word
// typed sits in one of the item's texts. So "data head" finds the block class
// head/tail block by its description, "Data head/tail", and "b ·" keeps what
// "b" keeps.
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
import { matchesSearch } from "../internal/index.ts";

export interface Search<T> {
  readonly items: readonly T[];
  readonly onInputChange: (text: string) => void;
  readonly onOpenChange: (isOpen: boolean, trigger?: string) => void;
  readonly renderEmptyState: () => string;
}

export function useSearch<T>(all: readonly T[], texts: (item: T) => readonly string[], none = "No options", start = ""): Search<T> {
  const [query, setQuery] = useState(start);
  // Whether the query is still the text that the search started from.
  const [started, setStarted] = useState(start !== "");
  return {
    items: all.filter((item) => matchesSearch(query, texts(item))),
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
