/**
 * A stub of each host that core gives the modules it mounts, and a CoreApi for
 * tests, which the build ships beside core's types, as `@blockr/core/stubs`.
 *
 * With a stub of its host, a module mounts in a test runner with a state,
 * requests answered from fixtures and a record of what it submitted, needing
 * neither R nor a browser
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#testing).
 * On the CoreApi for tests, a frontend or a plugin runs on a board with R
 * played from the protocol's fixtures
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#testing).
 * Loading them makes happy-dom, the DOM that the tests run on, do as a
 * browser does where core's UIs need it: where blockr.ui's components, which
 * core's UIs draw with, need it, through the stubs of blockr.ui, and where
 * core's basic frontend needs it.
 *
 * The guide to the build and the tests explains how the stubs answer and
 * what they record, and how core's own tests run
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html).
 * @module
 */

import "@blockr/ui/stubs";
import "../testing/dom.ts";

export { stubBlockHost } from "./block.ts";
export type { BlockFixture, StubBlockHost, StubBlockHostOptions } from "./block.ts";
export { stubOptionHost } from "./option.ts";
export type { Answered, StubOptionHost, StubOptionHostOptions } from "./option.ts";
export { stubOutputHost } from "./output.ts";
export type { StubOutputHost, StubOutputHostOptions } from "./output.ts";
export { mount } from "./mount.ts";
export type { Mounted } from "./mount.ts";
export { READY } from "./util.ts";
export type { StubContext } from "./util.ts";
export { HELLO, INFO, stubCore } from "./core.ts";
export type { Answer, StubCore, StubCoreOptions } from "./core.ts";
export type { Measure } from "../mount/index.ts";
export type { StubMenu } from "./menu.ts";
export { menuModuleTests } from "./menu-module.ts";
export type { MenuModuleTest } from "./menu-module.ts";
export type { StubAdvanced } from "./advanced.ts";
// The id of what a package defines, as CoreApi's id() gives it, for a test
// that builds the data that a module reads, such as a board, without a stub of
// core. It is the function behind the id() of every stub here, so that the
// ids that a test makes are those that the stubs give, which === compares.
export { interned as id } from "../internal/index.ts";
