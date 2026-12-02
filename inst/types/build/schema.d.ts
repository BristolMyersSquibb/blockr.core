import type { Schema } from "ts-json-schema-generator";
/**
 * The options of typeSchemas().
 */
export interface TypeSchemaOptions {
    /**
     * The tsconfig.json with whose compiler options TypeScript reads the file,
     * such as the package's `tsconfig.client.json`.
     * Without one, TypeScript reads it with the options that
     * ts-json-schema-generator sets.
     */
    readonly tsconfig?: string;
    /**
     * Whether the schema of an object allows the properties that the object's
     * type does not declare, where the type gives no index signature.
     * False by default, as in the schema of a block's state, which allows no
     * property but the state args of the block's class.
     */
    readonly additionalProperties?: boolean;
}
/**
 * Reads the file at `path`, and gives the function that returns the JSON
 * Schema of a type that the file exports, by the type's name.
 * So a package's build writes the schema of a module's state, which it ships
 * beside the module, as in
 * `typeSchemas("srcts/head-block/state.ts", { tsconfig: "tsconfig.json" })("State")`.
 * Each exported type that the type names, such as one of core's, is a
 * definition of its own in the schema, which the schema refers to, and a
 * schema that refers to none has no definitions.
 *
 * The comment on a type or a property becomes its description in the schema,
 * and annotations such as `@pattern` and `@minimum` become the keywords of
 * their names.
 * The descriptions come from the comments in the package's own files alone.
 * A type or a property that the package takes from what npm installs, such as
 * core's declarations, keeps its keywords but gets no description, since the
 * reference of the package that declares it documents it.
 * So an edit of a comment in core leaves the schemas of other packages as they
 * are.
 */
export declare function typeSchemas(path: string, options?: TypeSchemaOptions): (type: string) => Schema;
