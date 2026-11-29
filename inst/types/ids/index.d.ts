export declare function idText(x: {
    readonly package: string | null;
    readonly id: string;
}): string;
export declare function isIdRecord(x: unknown, nullable?: false): x is {
    readonly package: string;
    readonly id: string;
};
export declare function isIdRecord(x: unknown, nullable: true): x is {
    readonly package: string | null;
    readonly id: string;
};
