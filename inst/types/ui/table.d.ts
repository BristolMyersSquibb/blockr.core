import type { ReactElement } from "react";
export declare const PAGE_SIZE = 10;
export interface Page {
    readonly page: number;
    readonly first: number;
    readonly rows: number;
    readonly total: number | null;
    readonly last: number | null;
    readonly more: boolean;
}
export declare function pageOf(page: number, size: number, rows: number, total: number | null): Page;
export interface TableView<T> {
    readonly rows: readonly T[];
    readonly query: string;
    readonly setQuery: (query: string) => void;
    readonly found: number;
    readonly page: Page;
    readonly setPage: (page: number) => void;
}
export declare function useTableView<T>(rows: readonly T[], texts: (row: T) => readonly string[], size?: number): TableView<T>;
export declare function TableSearch({ label, view }: {
    label: string;
    view: TableView<unknown>;
}): ReactElement;
export declare function Pager({ label, page, onPage }: {
    label: string;
    page: Page;
    onPage: (page: number) => void;
}): ReactElement;
