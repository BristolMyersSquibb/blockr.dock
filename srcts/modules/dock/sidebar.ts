// What the dock holds about its options sidebar (./options-sidebar.tsx):
// whether it is open, which the options button on the bar sets (./navbar.tsx),
// whether it is pinned, which categories of board options are expanded
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.4#settings),
// and what it shows: the board options, or an advanced action, which the
// dock's place for advanced actions hands it (./advanced.ts).
// The dock holds it for the page, outside the board, so that nothing saves or
// undoes it.
// As the dock starts on a board, the sidebar is closed, shows the board
// options, and every category is collapsed.
// The sidebar shows one thing at a time:
// - An advanced action opens the sidebar on itself, in place of what the
//   sidebar showed. The pin stays as it was, so that the bar and the dock keep
//   their room for a pinned sidebar.
// - The options button shows the board options in place of an advanced
//   action, and closes the sidebar where it shows the board options already.
// Closing the sidebar unpins it, as today's sidebar does, and it then shows the
// board options again. The categories that the user expanded stay expanded,
// until another board opens or the page reloads.

// An advanced action that the sidebar shows, on the target that the sidebar
// shows it on now. The place makes a new one each time it mounts the advanced
// action, as on another target, and the sidebar mounts each anew.
export interface ShownAdvanced {
  // Which opening of an advanced action it is, the same for each mount of
  // that opening. The sidebar moves the focus into itself as another opens,
  // and gives each opening an element of its own, in which it mounts the
  // advanced action again, as core's block picker needs, which takes the focus
  // again where it added a block while it held the focus.
  readonly key: number;
  // The board action's label, which titles the sidebar.
  readonly title: string;
  // Has core render the advanced action in the element, and returns what
  // ends that, or is null where core renders nothing on the target.
  readonly mount: ((el: HTMLElement) => () => void) | null;
}

export interface SidebarState {
  // Whether the sidebar is open.
  readonly open: boolean;
  // Whether the sidebar is pinned, which it is only while it is open.
  readonly pinned: boolean;
  // The categories that are expanded, in the order in which they expanded.
  readonly expanded: readonly string[];
  // The advanced action that the sidebar shows, or null while it shows the
  // board options. It is null while the sidebar is closed.
  readonly advanced: ShownAdvanced | null;
}

export interface Sidebar {
  // The id of the sidebar's element, which the options button names as the
  // element that it controls.
  readonly id: string;
  // The state now, the same object until it changes.
  readonly state: () => SidebarState;
  // Opens or closes the sidebar.
  readonly set: (open: boolean) => void;
  // Pins or unpins the sidebar while it is open.
  readonly pin: (pinned: boolean) => void;
  // Expands or collapses the category.
  readonly expand: (category: string, expanded: boolean) => void;
  // What the options button does: it opens the sidebar on the board options,
  // shows them in place of an advanced action, or closes the sidebar where it
  // shows them already.
  readonly options: () => void;
  // Opens the sidebar on the advanced action, in place of what it showed.
  readonly show: (advanced: ShownAdvanced) => void;
  // Calls `fn` whenever the state changes, until the returned function runs.
  readonly subscribe: (fn: () => void) => () => void;
}

const CLOSED: SidebarState = { open: false, pinned: false, expanded: [], advanced: null };

// How many sidebars the dock has made, which gives each sidebar an id of its
// own.
let made = 0;

export function createSidebar(): Sidebar {
  made += 1;
  let state = CLOSED;
  const listeners = new Set<() => void>();
  const change = (next: SidebarState): void => {
    if (next.open === state.open && next.pinned === state.pinned && next.expanded === state.expanded && next.advanced === state.advanced) {
      return;
    }
    state = next;
    for (const fn of [...listeners]) fn();
  };
  const close = (): void => {
    change({ ...state, open: false, pinned: false, advanced: null });
  };
  return {
    id: `blockr-dock-sidebar-${String(made)}`,
    state: () => state,
    set(open) {
      if (open) change({ ...state, open: true });
      else close();
    },
    pin(pinned) {
      if (state.open) change({ ...state, pinned });
    },
    expand(category, expanded) {
      if (state.expanded.includes(category) === expanded) return;
      const next = expanded ? [...state.expanded, category] : state.expanded.filter((c) => c !== category);
      change({ ...state, expanded: next });
    },
    options() {
      if (state.open && state.advanced === null) close();
      else change({ ...state, open: true, advanced: null });
    },
    show(advanced) {
      change({ ...state, open: true, advanced });
    },
    subscribe(fn) {
      listeners.add(fn);
      return () => {
        listeners.delete(fn);
      };
    },
  };
}
