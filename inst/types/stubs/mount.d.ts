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
 * given, and resolves once its render() has.
 * Where the module does not declare core's JS API major or has no render(),
 * it rejects as core's mounts refuse such a module, with the same ModuleError.
 * It rejects too where the module's render() throws.
 */
export declare function mount(exports: unknown, host: unknown, el?: HTMLElement): Promise<Mounted>;
