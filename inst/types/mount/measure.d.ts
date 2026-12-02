import type { OutputInfo } from "../protocol/index.ts";
/**
 * What measures an output's element for the output's `info`, as core does
 * through the DOM, and as a test of core's stub may do in its place.
 */
export interface Measure {
    /** What the element measures, or null where it measures 0 by 0. */
    info(el: HTMLElement): OutputInfo | null;
    /**
     * Calls `fn` whenever what the element measures may have changed: its size,
     * the display's pixel ratio or the page's theme. It returns what stops it.
     */
    watch(el: HTMLElement, fn: () => void): () => void;
}
export declare function domMeasure(): Measure;
export declare function asHex(colour: string): string | null;
