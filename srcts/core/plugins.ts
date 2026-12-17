// Running the app's plugins on the open board, as Running a plugin has it
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#running-a-plugin).
// The app's plugins are those that R names in its reply to `hello`, each under
// the id of its class, and they run on every board that the app opens, since
// core opens no board where the module of one of their classes fails
// (./start.ts):
// 1. As the store opens the board, core adds to the board the board options
//    that the entry of each plugin that runs names in `options`, from the
//    method of R's `plugin_options()` for its class, each with its default
//    where the board lacks it. Until the next board opens, it adds
//    again each that a delta removes, so that the board holds the value of
//    every board option that a plugin requires, as it holds those of a
//    mounted module (../mount/block.ts). For a block that serve() serves
//    alone, the app runs no plugin, so core adds none of them.
// 2. Core draws the board with the app's frontend, the plugin that runs whose
//    class has `frontend`, once the board options that its class names are on
//    the board (./start.ts).
// 3. Once the frontend's render() has returned, core calls the `start` of each
//    plugin that runs whose class has one, in the order of the app's plugins,
//    with CoreApi, the id of the plugin's class and a signal, once the board
//    options that the class names are on the board.
// 4. As the next board opens, core aborts each plugin's signal and runs the
//    cleanup that its `start` returned.
// Where a board option that a class names does not go onto the board, as where
// its default fails, nothing that requires it draws or runs: the element of the
// frontend shows why, the element of the plugin's UI stays empty, and core
// calls no `start` of the plugin, which it logs. A `start` that throws, and
// a `ui` that fails in render() or cannot draw without such a board option,
// each raise a notification that concerns the plugin, with its class's
// package, which holds until the next board opens. Core draws nothing in the
// element of the plugin's UI itself, so that the frontend alone says where a
// failure shows.
// A frontend places each plugin whose class has a `ui` with mountPlugin(),
// which calls the `ui` with the element that the frontend gives, as
// mountBlock() mounts a block's UI. Core keeps which plugin's UI each such
// element holds while the mount lasts, so that an output in the UI is on
// screen only while the plugin is (./core.ts).
// No change adds a plugin to the open board or removes one, so what core runs
// for the plugins ends only as the next board opens.

import { attempt, deferMount, onAbort, REPLACED, withoutOptions } from "../mount/index.ts";
import type { Mounts } from "../mount/index.ts";
import type { PluginEntry } from "../protocol/index.ts";
import { inRole } from "../store/index.ts";
import type { PluginClass, Store } from "../store/index.ts";
import type { OptionId, PluginClassId } from "../types/board.ts";
import type { CoreApi, FrontendModule, Plugin, PluginModule } from "../types/core-api.ts";
import { log } from "../log/index.ts";
import { asError, coreNotification, errorMessage, givenPluginClassId, idText, internedRecord, nestedValue, sourceModule } from "../internal/index.ts";
import type { Raise } from "../internal/index.ts";

// What the render() of the `ui` of a plugin's class gets.
export type PluginArgs = Parameters<PluginModule["render"]>[0];

// The frontend that draws the open board.
export interface Frontend {
  // What draws the page, its class's `frontend`.
  readonly frontend: FrontendModule;
  // The id of its class, which names the plugin that it is.
  readonly plugin: PluginClassId;
  // Resolves with why board options that it requires did not go onto the
  // board, once those that do are on it.
  readonly added: Promise<readonly string[]>;
}

// What core runs for the app's plugins on the open board: the members of
// CoreApi that reach them, and what starts them, which core calls as the board
// opens.
export interface RunningPlugins {
  appPlugins(): ReadonlyMap<PluginClassId, Plugin>;
  pluginClass(plugin: PluginClassId): PluginClass;
  storage(): ReturnType<CoreApi["plugins"]["storage"]>;
  mountPlugin(el: HTMLElement, plugin: PluginClassId): () => void;
  // The frontend that draws the open board, or undefined where no plugin that
  // runs is one, as for a block that serve() serves alone.
  frontend(): Frontend | undefined;
  // Calls the `start` of each plugin whose class has one, as step 3 above has
  // it, and resolves once it has called each, once.
  start(): Promise<void>;
}

export interface RunningDeps {
  readonly store: Store;
  readonly keepOptions: Mounts["keepOptions"];
  // The CoreApi that the plugins get, which core makes with what runPlugins()
  // returns.
  readonly core: () => CoreApi;
  // The app's plugins, from R's reply to `hello`, by the ids of their classes,
  // in the order of the rows that `serve()` takes.
  readonly plugins: ReadonlyMap<PluginClassId, PluginEntry>;
  // Raises a notification of the board (./notifications.ts).
  readonly raise: Raise;
  // The plugin whose UI core mounted in each element, which mountPlugin()
  // keeps while the mount lasts, so that core tells which plugin's UI holds
  // the element of an output (./core.ts).
  readonly uis: WeakMap<Element, PluginClassId>;
  // Aborts as the next board opens, which ends what core runs for the plugins.
  readonly signal?: AbortSignal;
}

const NONE: ReadonlyMap<PluginClassId, Plugin> = new Map();
const NOTHING_FAILED: Promise<readonly string[]> = Promise.resolve([]);

export function runPlugins(deps: RunningDeps): RunningPlugins {
  const { store, keepOptions } = deps;
  const replaced = deps.signal ?? new AbortController().signal;

  const registeredClass = (id: PluginClassId): PluginClass | undefined => store.plugins.registered().get(id);

  // Why board options that the class of each plugin names did not go onto the
  // board, by the id of the plugin's class. Each resolves once the board
  // options that do go onto the board are on it.
  const added = new Map<PluginClassId, Promise<readonly string[]>>();
  // What stops keeping the board options on the board, as the next board
  // opens.
  const stops: (() => void)[] = [];

  function keep(ids: readonly OptionId[], by: string): Promise<readonly string[]> {
    if (ids.length === 0) return NOTHING_FAILED;
    const kept = keepOptions(ids, by);
    stops.push(kept.stop);
    return kept.added;
  }

  // The board options that the plugin of a class reads, as R names them in
  // the plugin's entry, each by its id as core's table holds it.
  const optionsOf = (id: PluginClassId): readonly OptionId[] => (deps.plugins.get(id)?.options ?? []).map(internedRecord);

  function opened(): void {
    for (const id of appPlugins().keys()) {
      added.set(id, keep(optionsOf(id), `the plugin class "${idText(id)}"`));
    }
  }

  const offStore = store.subscribe((change) => {
    if ("opened" in change) opened();
  });
  onAbort(replaced, () => {
    offStore();
    for (const stop of stops.splice(0)) stop();
  });

  // The app's plugins, each with its name alone.
  const running: ReadonlyMap<PluginClassId, Plugin> = new Map(
    [...deps.plugins].map(([id, { name }]) => [id, Object.freeze({ name })]),
  );

  // The app's plugins, which run once the store has opened a board. Every
  // package has registered their classes by then, since core opens no board
  // where the module of one fails.
  function appPlugins(): ReadonlyMap<PluginClassId, Plugin> {
    return store.hasBoard() ? running : NONE;
  }

  function pluginClass(given: PluginClassId): PluginClass {
    const plugin = givenPluginClassId(given, "pluginClass()");
    const def = appPlugins().has(plugin) ? registeredClass(plugin) : undefined;
    if (def === undefined) throw new Error(`The app runs no plugin "${idText(plugin)}" on the open board.`);
    return def;
  }

  // The app's storage plugin, the same object while what it holds stays the
  // same, as while the board is open.
  let storagePlugin: ReturnType<CoreApi["plugins"]["storage"]>;
  function storage(): ReturnType<CoreApi["plugins"]["storage"]> {
    const [id] = inRole(appPlugins().keys(), registeredClass, "storage");
    const given = id === undefined ? undefined : pluginClass(id).storage;
    if (id === undefined || given === undefined) return undefined;
    if (storagePlugin?.plugin !== id || storagePlugin.storage !== given) storagePlugin = Object.freeze({ plugin: id, storage: given });
    return storagePlugin;
  }

  function frontend(): Frontend | undefined {
    const [id] = inRole(appPlugins().keys(), registeredClass, "frontend");
    const drawn = id === undefined ? undefined : pluginClass(id).frontend;
    if (id === undefined || drawn === undefined) return undefined;
    return { frontend: drawn, plugin: id, added: added.get(id) ?? NOTHING_FAILED };
  }

  let started = false;
  async function start(): Promise<void> {
    if (started) return;
    started = true;
    const starting = [...appPlugins().keys()].flatMap((id) => {
      const def = registeredClass(id);
      return def?.start === undefined ? [] : [{ id, def }];
    });
    const failures = await Promise.all(starting.map(({ id }) => added.get(id) ?? NOTHING_FAILED));
    starting.forEach(({ id, def }, i) => {
      if (replaced.aborted) return;
      if ((failures[i] ?? []).length > 0) {
        log.error(`The plugin "${idText(id)}" does not start, since board options that its class requires did not go onto the board.`);
        return;
      }
      launch(id, def);
    });
  }

  // Calls the plugin's `start`, and as the next board opens aborts its signal
  // and runs the cleanup that `start` returned.
  function launch(id: PluginClassId, def: PluginClass): void {
    const controller = new AbortController();
    let cleanup: (() => void) | undefined;
    onAbort(replaced, () => {
      controller.abort();
      if (cleanup !== undefined) attempt(cleanup);
    });
    let returned: unknown;
    try {
      returned = def.start?.({ core: deps.core(), plugin: id, signal: controller.signal });
    } catch (error) {
      const why = new Error(`The start of the plugin class "${idText(id)}" failed: ${errorMessage(error)}`, { cause: error });
      log.error(why);
      const module = sourceModule({ plugin: id }, id.package);
      deps.raise(coreNotification("plugin_start_failed", "error", why.message, { module }));
      return;
    }
    if (typeof returned !== "function") return;
    const given = returned as () => void;
    if (controller.signal.aborted) attempt(given);
    else cleanup = given;
  }

  // Checks the call at once, and starts the mount once the work in which the
  // frontend called mountPlugin() is done (deferMount(), ../mount/shared.ts).
  function mountPlugin(el: HTMLElement, given: PluginClassId): () => void {
    if (replaced.aborted) throw new Error(REPLACED);
    const plugin = givenPluginClassId(given, "mountPlugin()");
    const { ui } = pluginClass(plugin);
    if (ui === undefined) {
      throw new Error(`The class of the plugin "${idText(plugin)}" has no ui to mount.`);
    }
    return deferMount(() => startPlugin(el, plugin, ui));
  }

  // Mounts the plugin's UI in the element, and returns what ends the mount, or
  // undefined if another board has opened since the frontend called
  // mountPlugin().
  function startPlugin(el: HTMLElement, plugin: PluginClassId, ui: PluginModule): (() => void) | undefined {
    if (replaced.aborted) return undefined;

    // The mount ends as its signal aborts, which may happen whenever the
    // waiting below awaits.
    const controller = new AbortController();
    const { signal } = controller;
    const ended = (): boolean => signal.aborted;
    let cleanup: (() => void) | undefined;
    // Stops keeping the class's board options on the board.
    let stopKeeping: (() => void) | undefined;

    const end = (): void => {
      if (ended()) return;
      offEnd();
      if (deps.uis.get(el) === plugin) deps.uis.delete(el);
      stopKeeping?.();
      controller.abort();
      // The cleanup runs where render() has returned it, and runs at once
      // where render() resolves with it later.
      if (cleanup !== undefined) attempt(cleanup);
      el.replaceChildren();
    };
    const offEnd = onAbort(replaced, end);
    deps.uis.set(el, plugin);

    // A ui that cannot draw, which leaves its element empty.
    function fail(error: unknown): void {
      if (ended()) return;
      log.error(asError(error));
      cannotDraw(errorMessage(error));
    }

    // Raises that the ui cannot draw, which concerns the plugin.
    function cannotDraw(message: string): void {
      deps.raise(coreNotification("module_failed", "error", message, { module: sourceModule({ plugin }, plugin.package) }));
    }

    // Raises that the ui cannot draw without the board options that the class
    // names and that the board lacks, beside the notification about each board
    // option, which core has reported.
    function lacking(ids: readonly OptionId[]): void {
      const missing = ids.filter((id) => nestedValue(store.board().options, id) === undefined);
      cannotDraw(withoutOptions(`the ui of the plugin class "${idText(plugin)}"`, missing));
    }

    void (async () => {
      // Where a board option that the class names does not go onto the board,
      // the ui does not draw. A ui that has drawn ends then.
      const named = optionsOf(plugin);
      const kept = keepOptions(named, `the plugin class "${idText(plugin)}"`, () => {
        if (ended()) return;
        end();
        lacking(named);
      });
      stopKeeping = kept.stop;
      const failures = await kept.added;
      if (ended()) return;
      if (failures.length > 0) {
        kept.stop();
        lacking(named);
        return;
      }

      try {
        const rendered = await ui.render({ el, core: deps.core(), plugin, signal });
        if (typeof rendered !== "function") return;
        if (ended()) attempt(rendered);
        else cleanup = rendered;
      } catch (error) {
        fail(new Error(`The ui of the plugin class "${idText(plugin)}" failed in render(): ${errorMessage(error)}`, { cause: error }));
      }
    })();

    return end;
  }

  return { appPlugins, pluginClass, storage, mountPlugin, frontend, start };
}

// The members by which core tells a frontend and a storage plugin, each with
// the class in R that the class of such a plugin extends there, and what R
// runs such a plugin as.
const RUN_AS = [
  { member: "frontend", extended: "frontend_plugin", as: "the app's frontend" },
  { member: "storage", extended: "storage_plugin", as: "the app's storage plugin" },
] as const;

// Why the class of one of the app's plugins disagrees with the plugin's entry
// in R's reply to `hello`, or nothing where they agree. R tells a frontend and
// a storage plugin by the plugin's class in R, and its entry says which R runs
// the plugin as, in `frontend` and `storage`. Core tells them by the members
// of the class of the same names. So core refuses a class that has such a
// member where the entry does not say it, or lacks one where it does
// (./start.ts). Each reason names the class.
export function disagreements(cls: PluginClass, entry: Pick<PluginEntry, "frontend" | "storage">): string[] {
  const named = `The plugin class "${idText(cls.id)}"`;
  return RUN_AS.flatMap(({ member, extended, as }) => {
    const has = cls[member] !== undefined;
    if (has === (entry[member] === true)) return [];
    return [
      has
        ? `${named} has a ${member}, but its entry in R's reply does not say that R runs its plugin as ${as}. R says so only where the class extends ${extended} in R.`
        : `${named} has no ${member}, but its entry in R's reply says that R runs its plugin as ${as}. R says so where the class extends ${extended} in R.`,
    ];
  });
}
