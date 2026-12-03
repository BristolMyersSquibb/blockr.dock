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
//    The pin stays as it was.
// 2. The sidebar has core render the advanced action through mount()
//    (./options-sidebar.tsx).
// 3. Once done() ends the advanced action, core calls the function that the
//    place returned, with the deltas of the batch that done() ran, if any.
//    Unpinned, the sidebar closes.
//    Pinned, it stays open, and the place mounts the advanced action again on
//    the target of the next step.
// 4. That target is the one block, link or stack that the batch added, of a
//    kind that the board action's `on` names, where the board action applies
//    to it. So a pinned Append block moves on to the block that it appended.
//    Otherwise it is the same target, so that a pinned Add block stays on the
//    board.
// While the sidebar is pinned, the place also follows core.selection.
// As the selection comes to hold one board object, on which
// core.boardActions.on() offers the board action, the place mounts the
// advanced action on that object. So a pinned Edit inputs follows the blocks
// that the user selects in the DAG.
// Any other selection changes nothing. So a selection never swaps one board
// action's advanced action for another's. Only opening a board action, the
// options button and closing the sidebar do that.
// The place calls close() once the sidebar no longer shows the advanced
// action, as when the user closes the sidebar, or the options button shows
// the board options in its place. That ends the advanced action.
// Core shows one advanced action in a place at a time: where it opens another
// there, it ends the one before itself.
//
// Core ends the advanced action where a board object that its target names
// leaves the board, as a done() without a batch does.
// The board then no longer holds the target, so a pinned sidebar has core
// render nothing there. The sidebar says that it has nothing to show, until a
// selection moves the advanced action on. It says the same after a batch that
// leaves the board action applying to no target of the step above, as
// Prepend block, once the block's last free input takes the new block.

import type { Board, BoardAction, BoardActionId, BoardObject, CoreApi, Delta, FrontendModule, Target } from "@blockr/core";
import { sameJson } from "../../state/index.ts";
import type { ShownAdvanced, Sidebar } from "./sidebar.ts";

type Place = NonNullable<FrontendModule["advanced"]>;
type PlaceArgs = Parameters<Place>[0];

// The advanced action that the sidebar shows, with what core handed the place
// for it.
interface Showing {
  readonly args: PlaceArgs;
  // The kinds of target that the board action applies to.
  readonly on: BoardAction["on"];
  // The target that the sidebar shows it on now.
  target: Target;
  // What the sidebar shows, which tells whether it still shows the advanced
  // action.
  shown: ShownAdvanced;
}

export interface AdvancedPlace {
  // Ends the advanced action that the sidebar shows, and stops following the
  // sidebar and the selection.
  readonly stop: () => void;
}

// The places of the boards that the dock draws, in the order in which the dock
// began to draw them. Core shows advanced actions only on the board that the
// dock draws now, which the last place serves.
const places: ((args: PlaceArgs) => (deltas?: readonly Delta[]) => void)[] = [];

// The `advanced` member of the dock's frontend module.
// Without a board that the dock draws, it throws, so that core shows the
// advanced action in its dialog.
export const showAdvanced: Place = (args) => {
  const show = places.at(-1);
  if (show === undefined) throw new Error("The dock draws no board, so its sidebar cannot show an advanced action.");
  return show(args);
};

// Makes the place of the board that the dock draws, whose sidebar is given.
export function createPlace(core: CoreApi, sidebar: Sidebar): AdvancedPlace {
  let showing: Showing | undefined;
  // How many advanced actions the place has shown, which keys each.
  let opened = 0;

  // Mounts the advanced action on the target, in the sidebar.
  const mountOn = (current: Showing, target: Target): void => {
    const { args } = current;
    const shown: ShownAdvanced = {
      key: current.shown.key,
      title: args.title,
      mount: renders(core, args.id, target) ? (el) => args.mount(el, target) : null,
    };
    current.target = target;
    current.shown = shown;
    sidebar.show(shown);
  };

  const offSidebar = sidebar.subscribe(() => {
    const current = showing;
    if (current === undefined || sidebar.state().advanced === current.shown) return;
    showing = undefined;
    current.args.close();
  });

  const offSelection = core.selection.subscribe((objects) => {
    const current = showing;
    const [object] = objects;
    if (current === undefined || !sidebar.state().pinned || objects.length !== 1 || object === undefined) return;
    if (sameJson(object, current.target) || !renders(core, current.args.id, object)) return;
    mountOn(current, object);
  });

  const show = (args: PlaceArgs): ((deltas?: readonly Delta[]) => void) => {
    const before = showing;
    showing = undefined;
    before?.args.close();
    opened += 1;
    const action = core.boardActions.on(args.target).find((each) => core.id(each.package, each.id) === args.id);
    const current: Showing = {
      args,
      on: action?.on ?? [],
      target: args.target,
      shown: { key: opened, title: args.title, mount: null },
    };
    showing = current;
    mountOn(current, args.target);
    return (deltas) => {
      if (showing !== current) return;
      if (!sidebar.state().pinned) {
        sidebar.set(false);
        return;
      }
      const added = deltas === undefined ? undefined : addedOne(deltas, current.on);
      mountOn(current, added !== undefined && renders(core, args.id, added) ? added : current.target);
    };
  };
  places.push(show);

  return {
    stop() {
      offSidebar();
      offSelection();
      const at = places.indexOf(show);
      if (at !== -1) places.splice(at, 1);
      const current = showing;
      showing = undefined;
      current?.args.close();
    },
  };
}

// Whether core renders the advanced action of the board action on the target:
// the board holds every block, link and stack that the target names, and a
// menu of the target offers the board action.
function renders(core: CoreApi, id: BoardActionId, target: Target): boolean {
  if (!core.store.hasBoard() || !holds(core.store.board(), target)) return false;
  return core.boardActions.on(target).some((action) => core.id(action.package, action.id) === id);
}

// Whether the board holds every block, link and stack that the target names,
// the block of an input among them.
function holds(board: Board, target: Target): boolean {
  if ("selection" in target) return target.selection.every((object) => holds(board, object));
  if ("block" in target) return Object.hasOwn(board.blocks, target.block);
  if ("link" in target) return Object.hasOwn(board.links, target.link);
  if ("stack" in target) return Object.hasOwn(board.stacks, target.stack);
  return true;
}

// The one block, link or stack that the deltas add, of a kind that `on`
// names, or undefined where they add none or several.
function addedOne(deltas: readonly Delta[], on: BoardAction["on"]): BoardObject | undefined {
  const added: BoardObject[] = [];
  for (const delta of deltas) {
    if (on.includes("block")) for (const block of Object.keys(delta.blocks?.add ?? {})) added.push({ block });
    if (on.includes("link")) for (const link of Object.keys(delta.links?.add ?? {})) added.push({ link });
    if (on.includes("stack")) for (const stack of Object.keys(delta.stacks?.add ?? {})) added.push({ stack });
  }
  return added.length === 1 ? added[0] : undefined;
}
