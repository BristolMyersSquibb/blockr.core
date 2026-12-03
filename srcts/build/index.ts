/**
 * What core ships to the builds of packages, as `@blockr/core/build`: the build
 * preset, which extends the preset of blockr.ui with core's own entry points,
 * and typeSchemas(), which makes the JSON Schemas of a package's types, such as
 * that of a module's state.
 *
 * A package imports the vendor check and staticImports() from
 * `@blockr/ui/build`, whichever preset it spreads
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset).
 *
 * The guide to the build and the tests explains how core's build writes its
 * files with the preset, and how typeSchemas() writes the schemas
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html).
 * @module
 */

export { preset } from "./preset.ts";
export { typeSchemas } from "./schema.ts";
export type { TypeSchemaOptions } from "./schema.ts";
