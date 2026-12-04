# Build

What core ships to the builds of packages, as `@blockr/core/build`: the
build preset, which extends the preset of blockr.ui with core’s own
entry points, and typeSchemas(), which makes the JSON Schemas of a
package’s types, such as that of a module’s state.

A package imports the vendor check and staticImports() from
`@blockr/ui/build`, whichever preset it spreads
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset>).

The guide to the build and the tests explains how core’s build writes
its files with the preset, and how typeSchemas() writes the schemas
(<https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html>).

## Preset

### preset

> `const` **preset**: `object`

Defined in:
[srcts/build/preset.ts:47](https://github.com/BristolMyersSquibb/blockr.core/blob/d7def2064cdb396d961250af32da6b8bb9ca1ed3/srcts/build/preset.ts#L47)

The build preset, with which core’s build bundles core’s modules, and
which core ships to packages as `@blockr/core/build`, so that a package
that builds on core bundles its modules alike
(<https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset>).
It extends the preset of blockr.ui, `@blockr/ui/build`, with core’s own
entry points. It leaves the imports of core’s React SDK, its components,
its binding, its controls, its helpers for ids, its plain-data helpers
and its OpenTelemetry module, and of OpenTelemetry’s API, imports, as
blockr.ui’s preset leaves its own. The page that R serves resolves all
of them through its one import map. So a module’s bundle holds none of
them. A package’s build adds its entry points and where they go, as in
`esbuild.build({ ...preset, entryPoints: ["srcts/head-block.tsx"], outdir: "inst/js" })`.
To the builds of its own files, it adds the vendor check of
`@blockr/ui/build` as well, which the preset’s plugins leave out.

#### Type Declaration

| Name | Type | Description | Defined in |
|----|----|----|----|
|  `plugins` | [`Plugin`](https://esbuild.github.io/plugins/)\[\] | The plugins of blockr.ui’s preset, after one that leaves each import that core’s import map names an import. | [srcts/build/preset.ts:53](https://github.com/BristolMyersSquibb/blockr.core/blob/d7def2064cdb396d961250af32da6b8bb9ca1ed3/srcts/build/preset.ts#L53) |

## Schemas

### typeSchemas()

> **typeSchemas**(`path`, `options?`): (`type`) =\>
> [`JSONSchema7`](https://json-schema.org/draft-07)

Defined in:
[srcts/build/schema.ts:50](https://github.com/BristolMyersSquibb/blockr.core/blob/d7def2064cdb396d961250af32da6b8bb9ca1ed3/srcts/build/schema.ts#L50)

Reads the file at `path`, and gives the function that returns the JSON
Schema of a type that the file exports, by the type’s name. So a
package’s build writes the schema of a module’s state, which it ships
beside the module, as in
`typeSchemas("srcts/head-block/state.ts", { tsconfig: "tsconfig.json" })("State")`.
Each exported type that the type names, such as one of core’s, is a
definition of its own in the schema, which the schema refers to, and a
schema that refers to none has no definitions.

The comment on a type or a property becomes its description in the
schema, and annotations such as `@pattern` and `@minimum` become the
keywords of their names. The descriptions come from the comments in the
package’s own files alone. A type or a property that the package takes
from what npm installs, such as core’s declarations, keeps its keywords
but gets no description, since the reference of the package that
declares it documents it. So an edit of a comment in core leaves the
schemas of other packages as they are.

#### Parameters

| Parameter  | Type                                      |
|------------|-------------------------------------------|
| `path`     | `string`                                  |
| `options?` | [`TypeSchemaOptions`](#typeschemaoptions) |

#### Returns

(`type`) =\> [`JSONSchema7`](https://json-schema.org/draft-07)

------------------------------------------------------------------------

### TypeSchemaOptions

Defined in:
[srcts/build/schema.ts:13](https://github.com/BristolMyersSquibb/blockr.core/blob/d7def2064cdb396d961250af32da6b8bb9ca1ed3/srcts/build/schema.ts#L13)

The options of typeSchemas().

#### Properties

| Property | Modifier | Type | Description | Defined in |
|----|----|----|----|----|
|  `tsconfig?` | `readonly` | `string` | The tsconfig.json with whose compiler options TypeScript reads the file, such as the package’s `tsconfig.client.json`. Without one, TypeScript reads it with the options that ts-json-schema-generator sets. | [srcts/build/schema.ts:20](https://github.com/BristolMyersSquibb/blockr.core/blob/d7def2064cdb396d961250af32da6b8bb9ca1ed3/srcts/build/schema.ts#L20) |
|  `additionalProperties?` | `readonly` | `boolean` | Whether the schema of an object allows the properties that the object’s type does not declare, where the type gives no index signature. False by default, as in the schema of a block’s state, which allows no property but the state args of the block’s class. | [srcts/build/schema.ts:27](https://github.com/BristolMyersSquibb/blockr.core/blob/d7def2064cdb396d961250af32da6b8bb9ca1ed3/srcts/build/schema.ts#L27) |
