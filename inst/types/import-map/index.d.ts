export declare const OTEL_API = "@opentelemetry/api";
export declare const IMPORTS: readonly ["@blockr/core/react", "@blockr/core/binding", "@blockr/core/controls", "@blockr/core/components", "@blockr/core/ids", "@blockr/core/util", "@blockr/core/otel", "@opentelemetry/api"];
export type Import = (typeof IMPORTS)[number];
export declare function importFile(name: Import): string;
