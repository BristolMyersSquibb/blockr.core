// Modules drawn by a React component, which core mounts as it mounts any
// module (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#the-contract):
// reactModule() makes a module of any kind, the `ui` of a plugin class among
// them, and outputRenderer() a renderer of an output class. A package may use
// them, or write a module's render() itself.

import { Component } from "react";
import type { ComponentType, ReactElement, ReactNode } from "react";
import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import type { Condition } from "../protocol/index.ts";
import type { CoreFailure } from "../types/core-api.ts";
import type { OutputHost, OutputModule } from "../types/hosts.ts";
import type { Json } from "../types/json.ts";
import type { BlockOutput } from "../types/outputs.ts";
import { asError, errorMessage } from "../internal/index.ts";
import { useOutput } from "./hooks.ts";

/**
 * What a module that reactModule() makes hands its component, where the module
 * is the UI of a block class or of a board option, or a renderer: the host that
 * core mounts the module with, and the signal that core aborts as it unmounts
 * the module.
 */
export interface ModuleProps<H> {
  /** The host that core mounts the module with. */
  readonly host: H;
  /** The signal that core aborts as it unmounts the module. */
  readonly signal: AbortSignal;
}

/**
 * A module drawn by a React component, of any kind: the UI of a block class or
 * of a board option, a renderer, or the `ui` of a plugin class.
 * Core's render() call mounts the component in the element, drawing it before
 * it returns, and the cleanup unmounts it, which empties the element.
 * The component gets every argument of render() but the element: `host` and
 * `signal` for the UI of a block class or of a board option and for a
 * renderer, as ModuleProps has them, and `core`, `plugin` and `signal` for the
 * `ui` of a plugin class, as in `ui: reactModule(Panel)`, where Panel takes
 * `{ core }`.
 * The module's render() takes what the component takes, and `el`.
 * A test that calls it with every argument that core gives calls it through
 * the type of the module's kind, as
 * `const ui: PluginModule = reactModule(Panel)`.
 */
export function reactModule<P extends object>(Draw: ComponentType<P>): {
  /**
   * Mounts the component in `el`, drawing it before it returns, and returns
   * the cleanup, which unmounts it.
   */
  render(args: P & { readonly el: HTMLElement }): () => void;
} {
  return {
    render({ el, ...props }) {
      const root = createRoot(el);
      flushSync(() => {
        root.render(<Draw {...(props as P)} />);
      });
      return () => {
        root.unmount();
      };
    },
  };
}

/**
 * What outputRenderer() hands a renderer's component: what its output host
 * holds, with the output and its parameters typed by the output class's
 * contract, and the host itself.
 */
export interface OutputProps<O extends BlockOutput = BlockOutput, P = Json> {
  /** The output that the host holds, typed by the output class's contract. */
  readonly output: O;
  /** The output's binary body, such as a plot's PNG. */
  readonly body: Blob | null;
  /** The parameters that the output was asked with. */
  readonly params: P;
  /** Whether core is asking R for a newer output. */
  readonly loading: boolean;
  /**
   * Why the latest ask failed, which core raises as a notification about the
   * block too.
   */
  readonly error: Condition | CoreFailure | null;
  /**
   * The host itself, through which the renderer reads the board options of
   * its output family, asks for other parameters, calls requests and reports
   * what the user did.
   */
  readonly host: OutputHost;
}

/**
 * A renderer of an output class, drawn by a React component, which gets the
 * output as its class's contract types it, since R writes every output by its
 * class's schema. Around the component, the renderer does two things:
 * - It marks itself busy and dims what the component drew while core asks R
 *   for a newer output.
 * - It draws nothing in place of a component that throws, and raises why
 *   through the host's notify(), with the code "render_failed", until the
 *   component draws another output or the renderer is unmounted. It logs what
 *   the component threw through the host's log, at error.
 * It draws nothing of why the latest ask failed, which the component gets as
 * `error`, since core raises it as a notification about the block, which the
 * frontend places.
 */
export function outputRenderer<O extends BlockOutput = BlockOutput, P = Json>(
  Draw: ComponentType<OutputProps<O, P>>,
): OutputModule {
  function Renderer({ host }: ModuleProps<OutputHost>): ReactElement {
    const now = useOutput(host);
    return (
      <div className="bc:flex bc:max-h-full bc:flex-col bc:gap-2 bc:font-sans" aria-busy={now.loading}>
        <Boundary host={host} output={now.output}>
          <div className={`bc:flex bc:min-h-0 bc:flex-col ${now.loading ? "bc:opacity-60" : ""}`}>
            <Draw
              output={now.output as unknown as O}
              body={now.body}
              params={now.params as P}
              loading={now.loading}
              error={now.error}
              host={host}
            />
          </div>
        </Boundary>
      </div>
    );
  }
  return reactModule(Renderer);
}

// Draws nothing in place of a renderer's component that throws, and raises a
// notification of why through the host, which concerns the block. It draws the
// component again once another output comes, and withdraws the notification
// once the component draws, or replaces it where the component throws again.
// It logs what it caught too, at error, through the host's log.
class Boundary extends Component<{ host: OutputHost; output: Json; children?: ReactNode }, { failed: boolean }> {
  override state: { failed: boolean } = { failed: false };
  // What withdraws the notification of the latest throw, while one holds.
  private failure: (() => void) | undefined;

  static getDerivedStateFromError(): { failed: boolean } {
    return { failed: true };
  }

  override componentDidCatch(error: unknown): void {
    this.props.host.log.error(asError(error));
    const before = this.failure;
    this.failure = this.props.host.notify({
      severity: "error",
      code: "render_failed",
      message: `The renderer failed to draw the output: ${errorMessage(error)}`,
    });
    before?.();
  }

  // Another output draws the component again, but not the one that it threw
  // on, which may have come with the update in which it threw.
  override componentDidUpdate(before: { output: Json }, was: { failed: boolean }): void {
    if (this.state.failed) {
      if (was.failed && before.output !== this.props.output) this.setState({ failed: false });
    } else {
      this.withdrawFailure();
    }
  }

  override componentWillUnmount(): void {
    this.withdrawFailure();
  }

  private withdrawFailure(): void {
    const before = this.failure;
    this.failure = undefined;
    before?.();
  }

  override render(): ReactNode {
    return this.state.failed ? null : this.props.children;
  }
}
