# The build and the tests

This guide covers how core’s client is built and tested. It follows the
build, `npm run build`, as it writes `inst/js` and `inst/types` from
`srcts/`. It covers what core ships to the builds and the tests of other
packages: the build preset with `typeSchemas()`, in
`@blockr/core/build`, and the stubs of the hosts with the CoreApi for
tests, in `@blockr/core/stubs`. It ends with how core’s own tests run.

The vignette [Create a block
class](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/create-block.md)
shows how a package builds and tests a block class’s UI module with what
core ships. The design page [UI modules in
JS](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#packaging)
gives why a package commits what it builds, and its section
[Testing](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#testing)
gives the stubs. The design page [Building on
blockr.ui](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4)
gives the build preset, the files that the page loads, and the import
map.

## The scripts

Core’s
[`package.json`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/package.json)
holds the scripts that build, check and document the client:

| Script | What it runs | What it does |
|----|----|----|
| `npm run typecheck` | `tsc -b` | Type-checks the client and its toolchain as two projects: [`tsconfig.client.json`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/tsconfig.client.json) for the code that runs in the browser, and [`tsconfig.node.json`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/tsconfig.node.json), with Node’s types, for the build, the tests and their helpers |
| `npm run lint` | `eslint .` | Lints the source by [`eslint.config.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/eslint.config.ts) |
| `npm test` | `vitest run` | Runs the tests, and measures their coverage |
| `npm run build` | `node srcts/build/build.ts` | Writes `inst/js`, `inst/types`, `inst/outputs`, `inst/board` and `inst/ids` |
| `npm run docs` | `typedoc --options typedoc.config.ts` | Writes the TypeScript reference into `vignettes/articles/typescript` |
| `npm run linkcheck` | `linkinator` | Checks the links of the articles of the built site, in `docs/` |

Before each of the first five, npm runs the script of the same name with
`pre` in front, such as `pretest` before `test`. Each such script calls
[`blockr.core::install_js_types()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/install_js_types.md).
In core’s repo, it installs `@blockr/ui` into `node_modules` from the
installed R package blockr.ui. Core’s code, its build and its tests
import blockr.ui’s components, its build preset and its stubs from
there.

Node runs `build.ts` with no compiler, since Node strips the types of a
TypeScript file itself from version 22.18 on.

## How the build runs

The script `npm run build` runs
[`srcts/build/build.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/build.ts).
It calls four functions in order, and prints each file that they write:

1.  The function `build()` writes `inst/js`: the files that the page
    loads, the import map, `preload.json`, the stylesheets and
    `LICENSES`.
2.  The function `schemas()` writes the JSON Schemas by which R writes
    values.
3.  The function `types()` writes `inst/types`, the package
    `@blockr/core`.
4.  The function `idWords()` writes the words that ids are made of into
    `inst/ids`.

The build owns `inst/js` and `inst/types`, and empties both first, so
that nothing is left of a module that is gone. In `inst/outputs` and
`inst/board`, it owns only the schemas. In `inst/ids`, it owns only the
files of words and `LICENSES`. Git keeps all of these, since
`R CMD check` and CRAN run no Node. CI checks that a rebuild changes
nothing in `inst/` ([CI](#ci)).

### The files of the page

The directory `inst/js` holds what the page loads, and what R reads
about it:

| File | What the build writes it from | Who reads it |
|----|----|----|
| `blockr-core.js` | `srcts/runtime/index.ts`, unminified | The page, whose module script calls `startPage()` from it |
| `blockr-core.css` | `srcts/runtime/index.css`, through Tailwind CSS | The page |
| `<name>.js`, `<name>.css` | `srcts/modules/<name>/`, through the build preset, with its stylesheet where it has one | Core’s runtime, which imports each module at the URL that R gives for it |
| `<name>.schema.json` | The type `State` in the `state.ts` of a block’s UI module, or the schema of one of core’s board options in `srcts/options/schemas.ts` | R, which writes the state of a block, or the value of a board option, by it |
| `blockr-core-react.js`, `blockr-core-components.js`, `blockr-core-binding.js`, `blockr-core-controls.js`, `blockr-core-ids.js`, `blockr-core-util.js` | `srcts/react`, `srcts/components`, `srcts/binding`, `srcts/controls`, `srcts/ids` and `srcts/util` | The page, as `@blockr/core/react` and the others |
| `blockr-core-otel.js` | `srcts/otel` | Core’s runtime, only where the page sends its log records or its spans to a collector |
| `opentelemetry-api.js`, `opentelemetry-<hash>.js` | OpenTelemetry’s API, and the parts of its SDK that `srcts/otel/sdk.ts` names, minified | The page, as `@opentelemetry/api`, and `blockr-core-otel.js` |
| `vendor-<hash>.js` | The packages that core’s code imports, @preact/signals-core and @cfworker/json-schema, with the icons that `srcts/icons` names, minified | Core’s files |
| `block-<hash>.js`, `board-<hash>.js` | The code that core’s runtime loads only as it first runs it: the card of a block that [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md) serves alone, and the forms that core draws on a board | Core’s runtime |
| `import-map.json` | `srcts/import-map` | Core’s R code, which writes the import map of the page |
| `preload.json` | What each file imports up front | Core’s R code, which names those files in the head of the page |
| `LICENSES` | The packages and projects whose work the files hold | The readers of the package |

The function `build()` takes these steps, and bundles with esbuild:

1.  It bundles the packages that core’s code imports into one minified
    file, the vendor file, `vendor-<hash>.js`. These are
    @preact/signals-core and @cfworker/json-schema, which
    `VENDOR_IMPORTS` names, and the icons of Lucide that
    `srcts/icons/index.ts` lists from `@blockr/ui/icons`.
2.  It bundles the parts of OpenTelemetry’s SDK that `srcts/otel/sdk.ts`
    names into another minified file, `opentelemetry-<hash>.js`.
3.  It bundles core’s runtime, `srcts/runtime`, into `blockr-core.js`,
    and each of core’s modules, `srcts/modules/<name>`, into
    `<name>.js`.
4.  It bundles each of core’s libraries that `LIBRARIES` names into a
    file of its own, named by `importFile()`, as `blockr-core-react.js`
    for `@blockr/core/react`. These are the React SDK, the components,
    the binding, the controls, the helpers for ids, the general helpers
    and core’s OpenTelemetry module.
5.  It checks that no file but core’s runtime holds core’s table of ids
    ([What fails the build](#what-fails-the-build)).
6.  Where a file imports OpenTelemetry’s API, it bundles the API into
    `opentelemetry-api.js`.
7.  It writes `import-map.json` and `preload.json`.
8.  It builds the stylesheets, and checks them.
9.  It writes `LICENSES`.

Core’s own files stay unminified, so that a diff of `inst/` shows what
an edit changed, as the
[Conventions](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1#conventions)
of State in JS ask. The code of other projects goes, minified, into the
vendor file and into OpenTelemetry’s two files. The vendor file, the
file of OpenTelemetry’s SDK and the files that load on demand hold a
hash of their content in their names, as `vendor-3f2a9c1d.js`. Core’s
files import them by those names. A changed file thus gets a new name,
so that no browser runs an old copy from its cache.

Every bundle of steps 3 and 4 passes through the same plugins of
esbuild, in this order:

| Plugin | What it does |
|----|----|
| `vendorImports()` | Turns each import of a package of the vendor file, or of `srcts/icons/index.ts`, into an import of the vendor file by its name. |
| `sourceImports()` | Turns each import of the `index.ts` of one of core’s libraries into an import of the library’s name in the import map, such as `@blockr/core/react`, but in the library’s own bundle. |
| `apart()` | Bundles each source that core’s code imports with `import()` into the file that holds it ([The files that load on demand](#the-files-that-load-on-demand)). |
| The plugins of the build preset | Keep each import that the page’s import map names as an import: core’s libraries, OpenTelemetry’s API, React’s entry points, `@blockr/ui` and React Aria’s three packages. The plugins of blockr.ui’s preset also fail a build that would bundle a second copy of React or of React Aria. |
| `vendorCheck` | Fails a build that would bundle any other package from `node_modules`. It is a check of `@blockr/ui/build`. |

So core’s runtime, its modules and its libraries each hold core’s own
code alone. Every file imports core’s libraries, the packages of the
vendor file, React, React Aria and blockr.ui’s components from one file
each. So the page runs one copy of each.

### The files that load on demand

The record `ON_DEMAND` names two files, each with the sources that it
holds:

- The block file holds the card in which core draws a block that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  serves alone, from `srcts/page/card.tsx`.
- The board file holds what core draws on a board with blockr.ui’s
  components: its dialog of advanced actions, the forms of the advanced
  actions of its board actions, the UIs of its board options, and the
  block picker.

Core’s code imports these sources with `import()`. The plugin `apart()`
bundles each such source into the file that holds it, `block-<hash>.js`
or `board-<hash>.js`, and turns the `import()` into an import of that
file. So a page loads that code only as core first draws it. With it,
the page loads blockr.ui’s components and React Aria, many times its
size. A board never loads the block file. A block that
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
serves alone loads the board file only where its UI draws one of the UIs
that the board file holds. Without `apart()`, esbuild would put the code
into the file that imports it, and the code’s imports would load as the
page starts ([Building on
blockr.ui](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-bundle)).

### The import map and the preloads

The module
[`srcts/import-map`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/import-map/index.ts)
lists the imports that the page resolves through its import map, in
`IMPORTS`. These are core’s libraries, core’s OpenTelemetry module and
OpenTelemetry’s API. Its function `importFile()` names the file of each.
The build writes `inst/js/import-map.json`, with an entry for each such
file that it wrote. R reads that file and blockr.ui’s, in
`page_imports()` of
[`R/served-modules.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/R/served-modules.R),
and writes the page’s one import map from both.

The build also writes `inst/js/preload.json`, with what each file
imports up front, from `staticImports()` of `@blockr/ui/build`. R names
those files in the head of the page, so that the browser fetches them at
once ([The page that R
serves](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-page-that-r-serves)).

### The stylesheets

Core’s runtime and each module may have a stylesheet, an `index.css` in
its folder. The build turns it, with Tailwind CSS, into
`blockr-core.css` or `<name>.css`, unminified. The stylesheet imports
the Tailwind half of blockr.ui’s build preset, as
`@blockr/ui/preset.css`. So core’s classes, under core’s prefix `bc:`,
compile to reads of blockr.ui’s theme variables
([Prefixes](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#prefixes)).

Then the build runs `themeCheck()` of `@blockr/ui/build` on the
stylesheets and on the files that Tailwind scanned for them. The check
fails the build on a class that names a colour of Tailwind’s palette, or
a step that the theme variables lack. It also fails the build on a
stylesheet that reads a variable of blockr.ui’s that blockr.ui’s list
lacks.

### The schemas

The function `schemas()` writes four kinds of JSON Schema. It makes each
with `typeSchemas()`, under the compiler options of
`tsconfig.client.json`:

| Schema | Made from | Written into | Read by |
|----|----|----|----|
| Of each output type | Each interface of `srcts/types/outputs.ts` whose name ends in `Output`, but `BlockOutput` | `inst/outputs`, as `table-output.schema.json` for `TableOutput` | R, which writes the outputs of the type’s class by it |
| Of a JSON board | The type `JsonBoard` of `srcts/types/board.ts` | `inst/board/json-board.schema.json` | R, which writes the board that an app script built by it |
| Of the value of each of core’s board options | The schemas in `srcts/options/schemas.ts` | `inst/js`, beside the board option’s module, as `n-rows-option.schema.json` for `n_rows` | R, which writes the value of a board option that an app script gives by it |
| Of the state of each of core’s block classes | The type `State` of the `state.ts` in the folder of the class’s UI module | `inst/js`, beside the module, as `head-block.schema.json` | R, which writes the state of the blocks that it builds by it |

The schema of a block’s state allows no property but the state args of
the block’s class. The other schemas allow the properties that a later
version may add, since both sides of the wire protocol skip the
properties that they do not know.

### The package `@blockr/core`

The function `types()` writes `inst/types`, the package that other
packages build and test against as `@blockr/core`:

1.  It emits the declarations of `srcts/index.ts`, and of each module
    that `BUNDLED` names, with the TypeScript compiler, under the
    options of `tsconfig.client.json`. A type error fails the build.
2.  It bundles each module that `BUNDLED` names into `<name>/index.js`.
    These are the stubs, the React SDK, the components, the binding, the
    controls, the helpers for ids, the general helpers, and the build
    preset with `typeSchemas()`.
3.  It writes `LICENSES`, and the package’s `package.json`, which
    `TYPES_PACKAGE` holds.

A package’s tests load the bundles of the stubs and of the libraries. A
package’s build loads the bundle of the build preset and
`typeSchemas()`. No bundle of `inst/types` reaches a page. A package’s
build leaves its imports of core’s libraries to the page’s import map,
which serves the files of `inst/js`.

The bundles keep three kinds of import as imports, rather than bundle
them:

- The peers of the package: React, React DOM, React Aria’s components
  and OpenTelemetry’s API, at the versions that the page runs. So npm
  installs one copy of each where a package has none, and refuses a
  package that asks for another version. A package’s tests then run on
  one copy of React, and the stubs draw core’s UIs with it.
- The dependencies of the package: @preact/signals-core,
  @cfworker/json-schema and ts-json-schema-generator, at the versions
  that core’s build uses. They are no peers, since no value of theirs
  passes between core’s code and a package’s code.
- The imports of blockr.ui, such as `@blockr/ui/stubs`. The package
  names no `@blockr/ui`, since no registry holds it. The function
  [`install_js_types()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/install_js_types.md)
  installs it beside `@blockr/core`, from the R package blockr.ui.

So the bundles hold core’s own code alone, as the
[Conventions](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1#conventions)
of State in JS ask. A package installs `@blockr/core` into its
`node_modules` with
[`install_js_types()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/install_js_types.md),
as a copy of the `inst/types` of the installed blockr.core.

### The licenses and the words of ids

The function `licenses()` of `@blockr/ui/build` writes `LICENSES` in
`inst/js`, `inst/types` and `inst/ids`. It writes a line for each npm
package whose code a file holds, as `bundledPackages()` of
`@blockr/ui/build` counts it. The line names the package’s version, its
author and the files that hold its code. Tailwind CSS counts as a
package of each stylesheet, since it writes them. Each project whose
work one of core’s sources holds gets a line too, as `COPIED` names it.
These are the projects whose word lists `srcts/store/words.ts` picks the
words of ids from. The text of each license follows the lines that share
it. A package that npm installs without a license file takes the file in
`srcts/build/licenses` under its name.

The function `idWords()` writes those words into
`inst/ids/adjectives.txt` and `inst/ids/animals.txt`, one word a line.
R’s
[`rand_names()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/rand_names.md)
draws from them, as the client’s `CoreApi.mintId()` draws from
`words.ts`.

## What fails the build

The build fails, rather than write a file that would break a page or a
package, where:

- A bundle makes esbuild warn.
- A file would bundle a package from `node_modules` that the vendor file
  does not hold, which the vendor check refuses.
- A file other than core’s runtime would hold core’s table of ids,
  `srcts/internal/interned.ts`. A copy of the table makes ids of its
  own, which are never `===` to core’s. So every other file takes its
  ids from `CoreApi.id()` or from a host’s `id()`.
- Two sources of a file of `ON_DEMAND` export the same name.
- Core’s code imports a source with `import()` that no file of
  `ON_DEMAND` holds, or such a file imports itself through others.
- A file imports one of these, which the plugins of blockr.ui’s preset
  refuse: an entry point of React that the import map does not name, a
  package under `@react-aria/` or `@react-stately/`, React Aria at
  another version than blockr.ui’s files hold, or one of Lucide’s
  packages.
- A stylesheet fails the theme check.
- A package that a file holds has no license.
- The declarations of `inst/types` fail to type-check.

## The build preset and `typeSchemas()`

What core ships to the builds of packages, `@blockr/core/build`, holds
two things:

- The build preset, `preset` of
  [`srcts/build/preset.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/preset.ts).
  It is blockr.ui’s preset with one plugin in front of blockr.ui’s
  plugins. That plugin keeps each import that core’s import map names as
  an import. A package spreads it into its call of esbuild, as
  `esbuild.build({ ...preset, entryPoints: ["srcts/head-block.tsx"], outdir: "inst/js" })`.
  To the builds of its own files, the package adds the vendor check of
  `@blockr/ui/build`, which the preset leaves out. Core’s build bundles
  core’s own modules with the same preset, so that they are built as a
  package’s modules are.
- The function `typeSchemas()` of
  [`srcts/build/schema.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/schema.ts),
  which makes the JSON Schemas of the types that a file exports, through
  ts-json-schema-generator. A package’s build writes the schema of each
  module’s state with it, as core’s build does. The comment on a type or
  a property becomes its description, and annotations such as `@minimum`
  become the keywords of their names. It takes the descriptions only
  from the comments in the package’s own files. So an edit of a comment
  in core leaves the schemas of other packages as they are.

Node loads both files in the build of a package. So they import nothing
but blockr.ui’s preset, core’s import map and ts-json-schema-generator.

## The stubs

What core ships to the tests of packages, `@blockr/core/stubs`, lets a
module, a frontend or a plugin run in a test runner, with neither R nor
a browser. Loading it sets up happy-dom, the DOM that the tests run on:

- It imports `@blockr/ui/stubs`, which makes happy-dom do as a browser
  does where blockr.ui’s components need it.
- It imports
  [`srcts/testing/dom.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/testing/dom.ts),
  which makes an `IntersectionObserver` report each element as in view,
  as core’s basic frontend needs it.

| Stub | What it stands for | Where its answers come from |
|----|----|----|
| `stubBlockHost()` | The host of a block’s UI module | The class’s fixture file, which the class’s R tests write with [`expect_block_fixture()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/expect_block_fixture.md) |
| `stubOptionHost()` | The host of a board option’s UI | The answers that the test gives |
| `stubOutputHost()` | The host of a renderer | The fixtures of the output class, such as those in `inst/outputs/fixtures` |
| `stubCore()` | `CoreApi`, on which a frontend or a plugin runs | R, played from the fixtures of the wire protocol |

Each stub of a host keeps a record of what the module did, such as what
it submitted, which requests it made, and what it raised and logged. The
test changes the block or the value through the stub, from outside the
module, as undo or the assistant would. A stub of a host carries as its
`core` the `CoreApi` that the test gives, such as that of `stubCore()`.
If the test does not give one, reading `core` throws.

### A module’s test

The stub of a block’s host refuses a submit that would leave the block
in a state that the fixture file does not list. So a module’s tests
check that the module submits only states that R has checked to run.
This is the pattern of consumer-driven contract tests ([Block classes in
R](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.5#testing)):

``` mermaid
sequenceDiagram
    participant R as R's test
    participant F as Fixture file
    participant T as Module's test
    participant H as Stub host
    participant M as Module
    R->>F: Writes the states and the answers
    T->>F: Reads it
    T->>H: stubBlockHost()
    T->>M: mount()
    M->>H: request()
    H->>M: The answer that R recorded
    T->>M: Acts as a user does
    M->>H: submit()
    H->>H: Checks the state that results
    H->>M: Resolves, or rejects
    T->>H: Reads submitted
```

1.  The class’s R test writes the fixture file with
    [`expect_block_fixture()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/expect_block_fixture.md):
    the states that a block of the class may hold, and what the class’s
    requests answered in R.
2.  The module’s test makes the stub of the host from the fixture file,
    and mounts the module on it with `mount()`.
3.  The module asks a request, and the stub answers it with what R
    answered for the same args.
4.  The test acts on the module’s inputs as a user does.
5.  The module submits a change through the stub.
6.  The stub applies the change where the fixture file lists the state
    that results, and refuses it otherwise.
7.  The test reads what the module submitted from the stub’s
    `submitted`.

The function `mount()` mounts a module as core mounts it on the page. It
checks what the module exports with `mountableModule()` of
`srcts/mount`, as core’s mounts do, and refuses a module with the same
`ModuleError`.

### The CoreApi for tests

The function `stubCore()` starts core with the same
[`start()`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
as the page ([Starting the
page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.md)).
Its transport plays R from the fixtures of the wire protocol:

- R replies to `hello` with the reply of the fixture `hello`, `HELLO`,
  unless the test gives another.
- R evaluates every block as ok, unless the test’s `evaluate` gives
  another reply.
- R makes a block’s output from the sample outputs of the renderer that
  the block’s class names, unless the test’s `output` gives another.
- R answers a request with what the test’s `answer` gives.

Core measures each output’s element as `INFO`, a panel of 640 by 400 CSS
pixels, unless the test gives a `measure` of its own. The stub serves
the modules of core’s own plugin classes and board options, and the
modules that the test gives. Its `settled()` resolves once R has replied
to every request, and core has sent nothing more for a few turns of the
event loop. Core runs the menus of board actions and its dialog of
advanced actions as on the page, but draws neither. The stub’s
[`menu()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#stubcoremenu)
opens the menu of a target, or gives the menu that is open. The stub’s
[`advanced()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#stubcoreadvanced)
gives the advanced action that core’s dialog shows. The test drives them
through `StubMenu` and `StubAdvanced`
([`menu.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/stubs/menu.ts),
[`advanced.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/stubs/advanced.ts)).
It picks the rows of a menu by their labels, since a quick action is a
level of rows that core runs without drawing them. So a test of a board
action needs no browser.

The function
[`menuModuleTests()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.html#menumoduletests)
gives the tests that a package runs against its own module that draws
the menus of board actions. Those tests open menus through the module,
and pick rows by their ARIA roles and labels, as a user would. Core runs
the same tests against its own menu ([Board
actions](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#what-a-frontend-gives)).
The function `id()` gives the ids that the stubs give, for a test that
builds data, such as a board, without a stub of core.

## How core’s tests run

### Vitest on happy-dom

The script `npm test` runs Vitest by
[`vitest.config.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/vitest.config.ts):

- Vitest runs each `*.test.ts` and `*.test.tsx` file in `srcts/`, which
  sits beside the file that it tests.
- Each test runs on happy-dom, but in the test files that name the
  environment `node` at their top, as those of the build do.
- A test may take up to 15 seconds, since a test that walks a UI through
  several selects of React Aria takes a second or two alone.
- The config resolves `@blockr/core/react`, `@blockr/core/components`,
  `@blockr/core/binding`, `@blockr/core/controls` and
  `@blockr/core/otel` to their sources. So a test that loads a file of
  `inst/js`, such as a block’s module, runs it on the sources of those
  libraries, as the page runs it on their files.
- Vitest runs two files of setup around every test, blockr.ui’s first
  ([The setup around every test](#the-setup-around-every-test)).
- Every run measures the coverage of the tests with Istanbul. It counts
  the sources in `srcts/`, but the helpers of `srcts/testing`. It writes
  `coverage/lcov.info`, which CI uploads to Codecov.

### The setup around every test

Two files of setup run around every test:

1.  The setup of blockr.ui, `@blockr/ui/stubs/setup`, fails a test that
    prints an error or a warning to the console.
2.  Core’s setup,
    [`srcts/testing/setup.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/testing/setup.ts),
    gives each test a logger of its own. It fails a test that logged an
    error that it did not capture with `logged()`. After each test, it
    unmounts every React root that the test made, empties the page,
    resets the page’s logging, and stops recording spans.

So no failure that core catches goes unseen, and the next test starts as
a page does. Core’s setup finds the React roots through a mock of
`react-dom/client`, so that the roots that core’s own code makes unmount
too. As a root unmounts, React runs the cleanups of its effects, which
clear the timers that React Aria set.

### The helpers of the tests

The directory
[`srcts/testing`](https://github.com/BristolMyersSquibb/blockr.core/tree/js-state/srcts/testing)
holds what core’s tests share:

| File | What it gives a test |
|----|----|
| `board.ts` | Boards of blocks of core’s classes and of the links between them, for the tests of what reads a board’s links |
| `dom.ts` | What makes happy-dom do as a browser does where core’s basic frontend needs it, which the stubs load too |
| `downloads.ts` | The function `downloads()`, which plays the browser’s download, and records each download that starts, with the file that it names |
| `loading.ts` | A wait for what core draws once it has loaded the code that it imports as it first draws |
| `logged.ts` | The function `logged()`, which captures what core and the modules log in place of the page’s logger |
| `modules.ts` | The fixture file of one of core’s block classes, a module mounted on a stub host in an element on the page, and time that passes under fake timers |
| `notifications.ts` | The notifications of a board, read by what each is of, and a record of what a request hands on of R’s replies |
| `plugins.ts` | The module of a plugin class or of a board option as a package writes it, and why core opens no board where such a module fails |
| `react.ts` | Mounting a module that draws with React, through React’s `act()` |
| `requests.ts` | The requests of a stub host, held until the test lets them through |
| `r.ts` | R, played over the protocol’s own client, for the tests of the scheduler and of what builds on it |
| `setup.ts` | The setup around every test |
| `spans.ts` | A record in memory of the spans that core and the modules start |
| `store.ts` | R’s replies from the fixtures of the wire protocol, and a store that holds the board of a core app |
| `typecheck.ts` | A type check of JSON fixtures against core’s types, by the compiler |

A test imports each of these files itself, since the lint rule that
makes each directory of `srcts/` a module leaves `srcts/testing` out
([The
source](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/client.html#the-source)).

### The fixtures that R and the client share

R’s tests and the client’s tests read the same fixtures:

- The fixtures of the wire protocol, in `inst/protocol/fixtures`, each
  hold a message that the client sends and the messages that R sends
  back
  ([Fixtures](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/inst/protocol/README.md#fixtures)).
  Both suites check them. The helper `store.ts` and the CoreApi for
  tests play R from them.
- The sample outputs of core’s output classes, in
  `inst/outputs/fixtures`, on which every renderer of a class is tested.
- The fixture file of each of core’s block classes, which the class’s R
  tests write with
  [`expect_block_fixture()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/expect_block_fixture.md),
  as `tests/testthat/_snaps/transform-head/head_block.json`. The tests
  of core’s block UI modules answer their requests from it.

The tests in `srcts/protocol/fixtures.test.ts`,
`srcts/types/board.test.ts` and `srcts/types/outputs.test.ts` check the
fixtures against core’s types, through `typecheck.ts`. So a fixture that
no longer fits a type fails a test.

### The tests of the build

The tests in
[`build.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/build.test.ts)
run `build()`, `schemas()` and `idWords()` on a tree of sources that
each test writes into a temporary directory. They then check what the
function wrote. The tests in
[`types.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/types.test.ts)
run `types()` in the same way. They also install the `inst/types` that
git holds into a temporary package, as
[`install_js_types()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/install_js_types.md)
does. They then check that a package’s code type-checks against it, that
its bundles import no package but its peers and its dependencies, and
that a module mounts on its stubs. The tests in
[`preset.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/preset.test.ts)
build a package’s module with the preset, and draw it. The tests in
[`preload.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/preload.test.ts)
read the `preload.json` that git holds.

Some of these tests read the files that git holds in `inst/`. So after a
change of the source, run `npm run build` before `npm test`.

### R’s tests and the end-to-end tests

R’s tests, in `tests/testthat`, run with testthat. Some of them test the
client on a page, in Chrome:

- The browser tests drive Chrome through chromote, with the app in
  another R process. They test the Shiny transport and the apps that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  returns.
- The end-to-end tests, in
  [`test-end-to-end.R`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/tests/testthat/test-end-to-end.R),
  drive Chrome through shinytest2. Each starts an app that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/dev/reference/serve.md)
  returns, and acts on its page as a user does. It then compares each
  block’s latest result with what R computes from the same data.

In Shiny’s test mode, the page imports `blockrTest()` from core’s module
for end-to-end tests, and puts what it returns on `window`, as
`blockrTest` ([The page that R
serves](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html#the-page-that-r-serves)).
A test reads the board and each block’s status through it, as in
`app$get_js("blockrTest.statuses()")`. R exports each block’s latest
result itself. The app runs on the installed blockr.core. So a change of
the client reaches these tests only once the build has run, and the
package is installed again.

### CI

The workflow
[`.github/workflows/ci.yaml`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/.github/workflows/ci.yaml)
runs blockr.ci’s reusable workflow on each pull request to main or to
`js-state`. Four of its jobs concern the client or its guides:

- The job `typescript` installs R’s dependencies and the package, audits
  the lockfile, and installs the npm packages with
  `npm ci --ignore-scripts`. It then runs `npm run typecheck`,
  `npm run lint`, `npm test` and `npm run build`. It fails where the
  tests wrote no coverage, and where the build changed a file in
  `inst/`. Last, it uploads the coverage to Codecov, under the flag
  `ts`.
- The job `pkgdown-dev` runs `npm run docs`, builds the site, runs
  blockr.ci’s action `remove-help-links` on it ([The documentation
  build](#the-documentation-build)), and runs `npm run linkcheck`.
- The job `smoke` runs `R CMD check`. It puts Node on the path, so that
  the R tests that call npm run too.
- The job `lint` runs lintr, but on `vignettes/articles`, which the
  input `lintr-exclusions` leaves out.

The steps that run npm get no token of GitHub’s, since they run the code
of npm packages.

## The documentation build

The script `npm run docs` runs TypeDoc by
[`typedoc.config.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/typedoc.config.ts).
That file gives core’s map of pages to `typedocOptions()` of
`@blockr/ui/docs`, which returns the options of TypeDoc that blockr.ui
offers every package. The index of the reference has a section for each
entry, and then one for the pages of core’s modules. TypeDoc documents
the exports of core’s entry points: `@blockr/core`, the entries beside
it, and core’s modules in `srcts/modules`. It writes the TypeScript
reference as pages into `vignettes/articles/typescript`, which git
ignores. Then pkgdown builds those pages into the site, beside the R
reference and the guides. A warning of TypeDoc fails the script, such as
for an export without a `/** ... */` comment. The design page
[Documentation of the new
stack](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.8.2#one-site-per-package)
gives the site.

When pkgdown builds an article, downlit links each code span that holds
a call without arguments to the help page of an R function of that name,
if core or base R has one. It leaves a span in a link alone. So a guide
puts a span that names a function or a method of the client, such as
[`open()`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Store.html#storeopen)
of the store, in a link to what it names, if R has a function of that
name. For the same reason, `typedocOptions()` sets a theme that writes a
method’s name without parentheses in the table of an object type’s
members, as `apply` of a multi in
[`QuickRow`](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Board-actions.html#quickrow).

CI runs blockr.ci’s action `remove-help-links` on the site that pkgdown
built. On every page outside the R reference, the action removes each
link that downlit put on a code span and that leads to rdrr.io, where
the help pages of base R are. The span keeps its text. The action keeps
the links to core’s own reference, and the link of a span that names its
package, as [`base::bquote()`](https://rdrr.io/r/base/bquote.html) does.
So a guide names the package of a function of base R, to keep the link
to the function’s help page.

## The modules

### The build

- **Entry point:**
  [`srcts/build/build.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/build.ts),
  which `npm run build` runs, and
  [`srcts/build/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/index.ts),
  which offers the build preset and `typeSchemas()` to packages as
  `@blockr/core/build`.
- **Data:** none that it keeps between runs. It reads `srcts/`, core’s
  `node_modules`, and the license files in `srcts/build/licenses`.
- **Calls:** esbuild, Tailwind CSS through PostCSS, the TypeScript
  compiler, ts-json-schema-generator, and `bundledPackages()`,
  `licenses()`, `staticImports()`, `themeCheck()` and the vendor check
  of `@blockr/ui/build`. Within core, it reads the import map of
  `srcts/import-map`.
- **Tests:**
  [`build.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/build.test.ts),
  [`schema.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/schema.test.ts),
  [`preset.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/preset.test.ts),
  [`types.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/types.test.ts)
  and
  [`preload.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/preload.test.ts).
- **Reference:**
  [Build](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Build.md).

### The import map

- **Entry point:**
  [`srcts/import-map/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/import-map/index.ts),
  which the build and the build preset read.
- **Data:** the imports that the page’s import map names for core, in
  `IMPORTS`.
- **Calls:** nothing.
- **Tests:** the tests in
  [`build.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/build.test.ts)
  that check the import map that the build writes, and those in
  [`preset.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/preset.test.ts)
  that leave a package’s imports of core’s libraries imports.
- **Reference:** none, since no entry exports it.

### The stubs

- **Entry point:**
  [`srcts/stubs/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/stubs/index.ts).
- **Data:** each stub of a host holds the state or the value, the
  context, and its record of what the module did. The CoreApi for tests
  holds what core sent R, and what core and the modules logged.
- **Calls:**
  [`start()`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/core/start.ts)
  and `pageFrontEnds()` of `srcts/core`, `mountableModule()` and
  `memoryStorage()` of `srcts/mount`, the modules of core’s own plugin
  classes, and the fixtures of the wire protocol and of core’s output
  classes.
- **Tests:**
  [`stubs.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/stubs/stubs.test.ts),
  [`core.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/stubs/core.test.ts)
  and
  [`menu-module.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/stubs/menu-module.test.ts).
  A test in
  [`types.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/build/types.test.ts)
  mounts a module on the stubs as core ships them.
- **Reference:**
  [Stubs](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Stubs.md).

### The module for end-to-end tests

- **Entry point:**
  [`srcts/modules/blockr-test/index.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/blockr-test/index.ts),
  whose `blockrTest()` the page imports in Shiny’s test mode.
- **Data:** none of its own. It reads the board that is open, and gives
  copies, so that nothing that a test does to them reaches the page.
- **Calls:** the store, the scheduler, the focus, what is on screen, the
  notifications and `show()`, of `CoreApi`.
- **Tests:**
  [`index.test.ts`](https://github.com/BristolMyersSquibb/blockr.core/blob/js-state/srcts/modules/blockr-test/index.test.ts)
  beside it, and the end-to-end tests of R.
- **Reference:** [Test
  mode](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/typescript/Test-mode.md).

### The setup and the helpers of the tests

- **Entry point:** none. Vitest loads `setup.ts` by `vitest.config.ts`,
  and each test imports the helpers that it uses.
- **Data:** the React roots that the test made, and the errors that it
  logged without capturing them.
- **Calls:** core’s logging, core’s tracing, and React’s `act()`.
- **Tests:** none of their own.
- **Reference:** none.
