/** A module that mount() mounted, which the test unmounts. */
export interface Mounted {
    /** The element the module draws in. */
    readonly el: HTMLElement;
    /** The signal that core gives the module, which unmount() aborts. */
    readonly signal: AbortSignal;
    /** Aborts the signal and runs the module's cleanup. */
    unmount(): void;
}
/**
 * Mounts the module, given as what it exports, in a new element unless one is
 * given, and resolves once its render() has. It rejects where the module does
 * not declare core's JS API major, has no render() or its render() throws, as
 * core refuses such a module and shows the error in its element.
 */
export declare function mount(exports: unknown, host: unknown, el?: HTMLElement): Promise<Mounted>;
export declare function renderable(exports: unknown): Readonly<Record<string, unknown>> & {
    readonly render: (...args: never[]) => unknown;
};
