// Core's own storage plugin, whose buttons save a board as a file that the
// browser downloads and open a file that the user picks.
// The helpers that name the file and move it between the page and the user's
// disk are in ../util, which core ships to packages as `@blockr/core/util`, so
// that other storage plugins use them too.
// The guide Storage follows Save and Open
// (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.html).

export { coreStorage } from "./storage.ts";
