// The dock's place for advanced actions: its options sidebar, which shows an
// advanced action in place of the board options
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.4#places-besides-the-panel).
// Core calls the `advanced` member of the dock's frontend module with the board
// action's id, its label as a title, the target, a mount() and a close()
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#what-a-frontend-gives).
// The member hands the call to the place of the board that the dock draws,
// which takes these steps:
// 1. It opens the sidebar on the advanced action, titled with the board
//    action's label, in place of what the sidebar showed (./sidebar.ts).
// 2. The sidebar has core render the advanced action through mount()
//    (./options-sidebar.tsx).
// 3. Once done() ends the advanced action, core calls the function that the
//    place returned, and the sidebar closes.
// Core ends the advanced action that way as well where a board object that its
// target names leaves the board.
// The place calls close() once the sidebar no longer shows the advanced
// action, as when the user closes the sidebar, or the options button shows
// the board options in its place. That ends the advanced action.
// Core shows one advanced action in a place at a time: where it opens another
// there, it ends the one before itself.

import type { FrontendModule } from "@blockr/core";
import type { ShownAdvanced, Sidebar } from "./sidebar.ts";

type Place = NonNullable<FrontendModule["advanced"]>;
type PlaceArgs = Parameters<Place>[0];

// The advanced action that the sidebar shows, with what core handed the place
// for it.
interface Showing {
  readonly args: PlaceArgs;
  // What the sidebar shows, which tells whether it still shows the advanced
  // action.
  readonly shown: ShownAdvanced;
}

export interface AdvancedPlace {
  // Ends the advanced action that the sidebar shows, and stops following the
  // sidebar.
  readonly stop: () => void;
}

// The places of the boards that the dock draws, in the order in which the dock
// began to draw them. Core shows advanced actions only on the board that the
// dock draws now, which the last place serves.
const places: ((args: PlaceArgs) => () => void)[] = [];

// The `advanced` member of the dock's frontend module.
// Without a board that the dock draws, it throws, so that core shows the
// advanced action in its dialog.
// It is a function of its own, rather than a value of core's type, so that the
// reference shows the comment of the frontend's `advanced` alone, without
// core's.
export function showAdvanced(args: PlaceArgs): ReturnType<Place> {
  const show = places.at(-1);
  if (show === undefined) throw new Error("The dock draws no board, so its sidebar cannot show an advanced action.");
  return show(args);
}

// Makes the place of the board that the dock draws, whose sidebar is given.
export function createPlace(sidebar: Sidebar): AdvancedPlace {
  let showing: Showing | undefined;
  // How many advanced actions the place has shown, which keys each.
  let opened = 0;

  const off = sidebar.subscribe(() => {
    const current = showing;
    if (current === undefined || sidebar.state().advanced === current.shown) return;
    showing = undefined;
    current.args.close();
  });

  const show = (args: PlaceArgs): (() => void) => {
    const before = showing;
    showing = undefined;
    before?.args.close();
    opened += 1;
    const current: Showing = { args, shown: { key: opened, title: args.title, mount: (el) => args.mount(el) } };
    showing = current;
    sidebar.show(current.shown);
    return () => {
      if (showing === current) sidebar.set(false);
    };
  };
  places.push(show);

  return {
    stop() {
      off();
      const at = places.indexOf(show);
      if (at !== -1) places.splice(at, 1);
      const current = showing;
      showing = undefined;
      current?.args.close();
    },
  };
}
