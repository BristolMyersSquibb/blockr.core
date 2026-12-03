/** One test of a module that draws the menus of board actions. */
export interface MenuModuleTest {
    /** What the test checks, as a test runner names it. */
    readonly name: string;
    /** Runs the test, and rejects with what the module failed to do. */
    readonly run: () => Promise<void>;
}
/**
 * The tests of the module, given as what it exports, as a package's test
 * imports it.
 * Where the module does not declare core's JS API major or has no default
 * export with a render() function, each rejects as core refuses such a module,
 * with the same ModuleError.
 */
export declare function menuModuleTests(exports: unknown): readonly MenuModuleTest[];
