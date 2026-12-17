// The element in which core mounts a module, for a block's UI and its output
// on both cards, for the board options and the plugins that core's basic
// frontend shows, and for the advanced actions that core's dialog and the Edit
// board plugin's places and room show.

import { useLayoutEffect, useRef } from "react";
import type { ReactElement } from "react";

// The element in which core mounts a module, as `mount` does it, until the
// component goes.
// Where it has a label, the element is a region of that name.
// The component calls `mount` as React commits the element, and the cleanup
// as the component goes.
// Core mounts the module once React has finished the work in which the
// component called `mount`, and unmounts it once React has finished the work
// in which the component called the cleanup (../types/core-api.ts).
// So a module written in React unmounts its own root outside React's work,
// and removes what it drew before core empties the element.
export function Mounted({
  mount,
  label,
  className,
  data,
}: {
  mount: (el: HTMLElement) => () => void;
  label?: string;
  className?: string;
  data?: Readonly<Record<`data-${string}`, string>>;
}): ReactElement {
  const ref = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const el = ref.current;
    if (el === null) return undefined;
    return mount(el);
  }, [mount]);
  return (
    <div ref={ref} role={label === undefined ? undefined : "region"} aria-label={label} className={className} {...data} />
  );
}
