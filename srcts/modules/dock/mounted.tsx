// The element in which core mounts a module, as `mount` does it, until the
// component goes: a block's UI and its output on the block's card (./card), a
// plugin's UI in the frame of its panel (./dock.tsx), and the UI of a board
// option or an advanced action in the options sidebar (./options-sidebar.tsx).
// Where it has a label, the element is a region of that name.
// Core mounts the module as React commits the element.
// The module may draw in a React root of its own, as core's Edit board plugin
// and the UIs of core's and the dock's board options do.
// Were the dock to end the mount as soon as React drops the element, this
// would happen:
// 1. React drops the element while it commits the dock's root, and runs the
//    cleanup of the element's effect.
// 2. The cleanup that core returned unmounts the module's root.
//    React puts that off until the commit is done.
// 3. That cleanup then empties the element.
// 4. Once the commit is done, React unmounts the module's root, and fails to
//    find what it drew in the element.
// So the dock ends the mount once the commit is done, as core's card does.
// Where `deferred` is set, core mounts the module only once the commit is
// done too, and not at all where the component has gone by then, as core's
// dialog mounts an advanced action. The options sidebar sets it for an
// advanced action, for two reasons:
// - A form of core's draws with flushSync() as core renders it. Within the
//   commit, flushSync() would flush nothing, and React would log an error.
// - A pinned sidebar mounts the advanced action again in the same element,
//   with another `mount`. The mount before then ends before the next starts,
//   since both wait for the commit, in order. Were the next to start at once,
//   the end of the one before would empty the element after it.

import { useLayoutEffect, useRef } from "react";
import type { ReactElement } from "react";

export interface MountedProps {
  // Mounts the module in the element, and returns what ends the mount.
  readonly mount: (el: HTMLElement) => () => void;
  readonly label?: string;
  readonly className?: string;
  // The element's data attributes, such as the plugin whose UI it holds.
  readonly data?: Readonly<Record<`data-${string}`, string>>;
  // Whether core mounts the module only once React has finished the commit.
  readonly deferred?: boolean;
}

export function Mounted({ mount, label, className, data, deferred = false }: MountedProps): ReactElement {
  const ref = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const el = ref.current;
    if (el === null) return undefined;
    let end: (() => void) | undefined;
    let gone = false;
    const start = (): void => {
      if (!gone) end = mount(el);
    };
    if (deferred) queueMicrotask(start);
    else start();
    return () => {
      gone = true;
      queueMicrotask(() => {
        end?.();
      });
    };
  }, [mount, deferred]);
  return <div ref={ref} role={label === undefined ? undefined : "region"} aria-label={label} className={className} {...data} />;
}
