/**
 * What core ships to the builds of packages, as `@blockr/core/build`: the build
 * preset, which extends the preset of blockr.ui with core's own entry points,
 * typeSchemas(), which makes the JSON Schemas of a package's types, such as
 * that of a module's state, and buildModules(), which builds a package's modules.
 *
 * The function buildModules() runs the steps that every package's build shares.
 * It bundles the package's vendor files and its modules with the preset,
 * writes the schemas that the modules ship, runs the checks,
 * and writes the licenses and what each file imports up front.
 * A package that builds its modules itself imports the vendor check and
 * staticImports() from `@blockr/ui/build`, whichever preset it spreads
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.4#the-build-preset).
 *
 * The guide to the build and the tests explains how core's build writes its
 * files with the preset, how typeSchemas() writes the schemas,
 * and how buildModules() builds a package's modules
 * (https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html).
 * @module
 */

export { buildModules } from "./modules.ts";
export type { BuildModulesOptions, PackageModule, VendorFile } from "./modules.ts";
export { preset } from "./preset.ts";
export { typeSchemas } from "./schema.ts";
export type { TypeSchemaOptions } from "./schema.ts";
