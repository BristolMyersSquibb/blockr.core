export interface Search<T> {
    readonly items: readonly T[];
    readonly onInputChange: (text: string) => void;
    readonly onOpenChange: (isOpen: boolean, trigger?: string) => void;
    readonly renderEmptyState: () => string;
}
export declare function useFiltered<T>(items: readonly T[], texts: (item: T) => readonly string[], query: string): readonly T[];
export declare function useSearch<T>(all: readonly T[], texts: (item: T) => readonly string[], none?: string, start?: string): Search<T>;
