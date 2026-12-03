// Core's tests run by this file, as the guide to the build and the tests
// explains (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html).

import { fileURLToPath } from "node:url";
import { defineConfig } from "vitest/config";

// A test that loads a bundle that core builds, such as a block's module in
// inst/js, resolves the bundle's imports of core's React SDK, its components,
// its binding, its controls and its OpenTelemetry module to their sources,
// where the page resolves them through its import map, and its imports of
// React, of React Aria and of blockr.ui's components to those in node_modules,
// where blockr.core::install_js_types() installs `@blockr/ui`.
const source = (path: string): string => fileURLToPath(new URL(path, import.meta.url));

export default defineConfig({
  resolve: {
    alias: [
      { find: /^@blockr\/core\/react$/, replacement: source("./srcts/react/index.ts") },
      { find: /^@blockr\/core\/binding$/, replacement: source("./srcts/binding/index.ts") },
      { find: /^@blockr\/core\/controls$/, replacement: source("./srcts/controls/index.ts") },
      { find: /^@blockr\/core\/components$/, replacement: source("./srcts/components/index.ts") },
      { find: /^@blockr\/core\/otel$/, replacement: source("./srcts/otel/index.ts") },
    ],
  },
  test: {
    environment: "happy-dom",
    include: ["srcts/**/*.test.{ts,tsx}"],
    // A test that walks a UI through several of its selects, which React Aria
    // draws, takes a second or two alone, and longer while the other test files
    // run beside it.
    testTimeout: 15_000,
    // The setup that blockr.ui offers packages fails a test on an error or a
    // warning that the test prints to the console.
    // Core's own fails a test on an error that the test logs and does not
    // capture.
    // The setup of blockr.ui comes first, so that its check after each test
    // runs last.
    setupFiles: ["@blockr/ui/stubs/setup", "./srcts/testing/setup.ts"],
    // Every run measures the coverage of the tests, `npm test` included.
    // The typescript job of blockr.ci uploads coverage/lcov.info to Codecov.
    // The lcov reporter writes that file, and an HTML report beside it in
    // coverage/lcov-report.
    // Istanbul counts the code of the sources in srcts alone.
    // V8 counts all the code that runs, TypeScript's compiler included.
    // That makes the tests that run the compiler several times slower.
    // With `include` set, a source in srcts that no test imports counts as
    // uncovered.
    // Vitest leaves out the test files and the setup file by itself.
    // The `exclude` option leaves out the other helpers of the tests, in
    // srcts/testing.
    coverage: {
      enabled: true,
      provider: "istanbul",
      reporter: ["text", "lcov"],
      include: ["srcts/**/*.{ts,tsx}"],
      exclude: ["srcts/testing/**"],
    },
  },
});
