// What the file browser block's UI reads from the request list_dir and from
// the state arg volumes, and how its list shows sizes and times.
// The module's tests check these helpers apart from the list that draws them.

import type { Json } from "../../types/json.ts";
import { isObject } from "../../internal/index.ts";

// What list_dir answers: the directories and the files in the directory it
// lists, each by its name, with the time it changed last, in UTC, and a file
// with its size in bytes.
// R sends null for a time or a size that it cannot read, as of a broken link.
interface DirEntry {
  readonly name: string;
  readonly modified: string | null;
}

interface FileEntry extends DirEntry {
  readonly size: number | null;
}

export interface Listing {
  readonly dirs: readonly DirEntry[];
  readonly files: readonly FileEntry[];
}

// A size in bytes as the list shows it: in bytes below a kilobyte, and
// otherwise in the largest unit that keeps it at 1 or more, with one decimal,
// where a kilobyte is 1,024 bytes, as blockr.io's path field shows sizes.
export function sizeText(bytes: number): string {
  if (bytes < 1024) return `${String(bytes)} B`;
  const units = ["KB", "MB", "GB", "TB"] as const;
  let value = bytes / 1024;
  let unit = 0;
  while (value >= 1024 && unit < units.length - 1) {
    value /= 1024;
    unit += 1;
  }
  return `${value.toFixed(1)} ${units[unit] ?? "TB"}`;
}

// The time an entry changed last, which R sends in UTC, as the list shows it:
// in the time zone of the user's browser, to the minute, as 2026-11-20 08:03.
// It shows nothing where R sent no time, and the text as R sent it where it
// reads as no time.
export function modifiedText(modified: string | null): string {
  if (modified === null) return "";
  const at = new Date(modified);
  if (Number.isNaN(at.getTime())) return modified;
  const two = (n: number): string => String(n).padStart(2, "0");
  return `${String(at.getFullYear())}-${two(at.getMonth() + 1)}-${two(at.getDate())} ${two(at.getHours())}:${two(at.getMinutes())}`;
}

// The volumes by name, as the state arg volumes holds them, or none where
// nothing gives them. A value that is no object of paths fails, rather than
// lose the volumes that it holds.
export function asVolumes(volumes: Json | undefined): Readonly<Record<string, string>> {
  if (volumes === undefined) return {};
  if (isObject(volumes) && Object.values(volumes).every((root) => typeof root === "string")) {
    return volumes as Readonly<Record<string, string>>;
  }
  throw new TypeError(`The state arg volumes is ${JSON.stringify(volumes)}, where the file browser takes the path of each volume by its name.`);
}

// What R answered to list_dir, as the directories and the files it lists, or
// none before R answers. An answer of another shape fails, rather than list
// nothing.
export function asListing(answer: unknown): Listing {
  if (answer === undefined) return { dirs: [], files: [] };
  if (isObject(answer) && isEntries(answer.dirs, isDirEntry) && isEntries(answer.files, isFileEntry)) {
    return { dirs: answer.dirs, files: answer.files };
  }
  throw new TypeError(
    `R answered list_dir with ${JSON.stringify(answer)}, where the file browser takes the dirs and the files that it lists, each with its name and the time it changed last, and each file with its size.`,
  );
}

function isEntries<T>(value: unknown, is: (entry: unknown) => entry is T): value is readonly T[] {
  return Array.isArray(value) && value.every(is);
}

function isDirEntry(entry: unknown): entry is DirEntry {
  return isObject(entry) && typeof entry.name === "string" && (entry.modified === null || typeof entry.modified === "string");
}

function isFileEntry(entry: unknown): entry is FileEntry {
  return isDirEntry(entry) && isObject(entry) && (entry.size === null || typeof entry.size === "number");
}
