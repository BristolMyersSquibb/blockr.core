// A storage plugin whose controls a test sets, as the tests of core's basic
// frontend and of the React SDK draw them, with what the test gives the
// CoreApi for tests for an app that runs it in place of core's own storage
// plugin.

import { HELLO } from "../stubs/index.ts";
import type { StubCoreOptions } from "../stubs/index.ts";
import type { PluginClass, Storage, StorageControl } from "../store/index.ts";
import type { PluginClassId } from "../types/board.ts";
import type { CoreApi } from "../types/core-api.ts";
import { interned } from "../internal/index.ts";
import { listedModules } from "./plugins.ts";
import { withoutPlugins, withPlugins } from "./store.ts";

// What a storage plugin's controls() gives, as a test sets it.
export type Controls = (args: { core: CoreApi; plugin: PluginClassId }) => readonly StorageControl[];

// The storage plugin of blockr.test, "Session", whose controls() gives what the
// test sets. Its subscribe() calls back whenever the test sets the controls
// anew, unless the test gives a subscribe() of its own. The options start the
// CoreApi for tests on an app that runs the plugin in place of core's own
// storage plugin.
export function storagePlugin(controls: Controls, subscribe?: Storage["subscribe"]) {
  let current = controls;
  const listeners = new Set<() => void>();
  const cls: PluginClass = {
    id: interned("blockr.test", "session_plugin"),
    storage: {
      controls: (args) => current(args),
      subscribe:
        subscribe ??
        ((listener) => {
          listeners.add(listener);
          return () => {
            listeners.delete(listener);
          };
        }),
    },
  };
  const options: StubCoreOptions = {
    hello: withPlugins(
      { "blockr.test": { session_plugin: { name: "Session", storage: true } } },
      withoutPlugins(HELLO, interned("blockr.core", "file_storage_plugin")),
    ),
    ...listedModules([cls]),
  };
  return {
    options,
    set: (next: Controls): void => {
      current = next;
      for (const listener of [...listeners]) listener();
    },
    listening: () => listeners.size,
  };
}
