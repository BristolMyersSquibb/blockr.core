# JSON

The JSON values that the client and R exchange, and the JSON Schemas
that describe some of them.

Import them from `@blockr/core`.

## Json

> **Json** = `null` \| `boolean` \| `number` \| `string` \| readonly
> [`Json`](#json)\[\] \| {\[`key`: `string`\]: [`Json`](#json); }

Defined in:
[srcts/types/json.ts:10](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/json.ts#L10)

A plain JSON value that the client and R exchange, read-only, so that
nothing changes a value that the board holds in place.

------------------------------------------------------------------------

## JsonSchema

> **JsonSchema** =
> [`Readonly`](https://www.typescriptlang.org/docs/handbook/utility-types.html#readonlytype)\<[`Record`](https://www.typescriptlang.org/docs/handbook/utility-types.html#recordkeys-type)\<`string`,
> [`Json`](#json)\>\>

Defined in:
[srcts/types/json.ts:22](https://github.com/BristolMyersSquibb/blockr.core/blob/feb85e39f752baf522c36d7ae185ec0577f6c047/srcts/types/json.ts#L22)

A JSON Schema, which describes some of the values that the client and R
exchange, such as the schema of a block’s state that its UI module
ships.
