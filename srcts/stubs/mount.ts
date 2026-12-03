// Mounting a module in a test as core mounts it on the page, with a stub of
// its host: core checks what the module exports, calls its render() with an
// element, the host and a signal, and on unmounting aborts the signal and runs
// the cleanup that render() returned.

import { mountableModule } from "../mount/index.ts";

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
export async function mount(
  exports: unknown,
  host: unknown,
  el: HTMLElement = document.createElement("div"),
): Promise<Mounted> {
  const mod = mountableModule<{ el: HTMLElement; host: unknown; signal: AbortSignal }>(exports, "under test", null);
  const controller = new AbortController();
  const cleanup = await mod.render({ el, host, signal: controller.signal });

  return {
    el,
    signal: controller.signal,
    unmount() {
      if (controller.signal.aborted) return;
      controller.abort();
      if (typeof cleanup === "function") cleanup();
    },
  };
}
