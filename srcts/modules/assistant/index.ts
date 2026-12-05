/**
 * The module `assistant` of blockr.dock, which tells blockr.assistant's model
 * what the dock's state holds now.
 * The package lists it in R, in the `modules` of its `._BLOCKR_MODULES_`, so
 * that its id is `assistant` within blockr.dock, as
 * `core.id("blockr.dock", "assistant")` names it.
 * Each time the assistant calls its model, it loads the module and calls
 * describe() of its default export for each plugin of blockr.dock that the app
 * runs.
 * The guide to the client of blockr.dock shows the lines that describe()
 * returns
 * (https://bristolmyerssquibb.github.io/blockr.dock/dev/articles/client.html#the-module-assistant).
 * @module
 */

// The assistant passes describe() the Id of the plugin's class, as core makes
// it, and the plugin's state, or null if the board holds none.
// The dock needs no dependency on blockr.assistant for the module, as for its
// skill `layout` in inst/assistant/skills.

import type { Json, PluginClassId } from "@blockr/core";
import { gridPanels, isDockState, sameId, viewOrder } from "../../state/index.ts";
import type { DockState, View, ViewId } from "../../state/index.ts";

// The package and the id of the dock plugin's class.
// The module keeps its own copy of the DOCK of the dock's commands.
// Importing that one would bundle all of the commands' code into the module.
// The tests pass an Id of the commands' DOCK to describe(), so they fail where
// the two differ.
// The module gets no `core` to make the class's Id, so it compares the package
// and the id.
const DOCK = { package: "blockr.dock", id: "dock_plugin" };

// The lines about the state of a plugin of the class given.
// For the dock's class, it returns these lines, the most useful first, since
// the assistant may cut them at its cap:
// 1. A line that names the active view, by its name and id, if a view is
//    active.
// 2. A line for each view, in the order of the navigation, with its name, its
//    id and the panels that its grid places: blocks by their ids, and plugins
//    by the ids of their classes, each as package::id.
//    The system prompt of blockr.assistant writes an id in that form too.
//    A view that places no panel reads as empty.
// It returns no lines for another class.
// It returns none if the board holds no state for the dock either, since the
// default state holds no view.
// It throws if the state does not have the shape of the dock's state.
// The store checks the state against its schema after every change, so only a
// defect leaves such a state.
// The assistant then raises the error and leaves the lines out.
function describe(plugin: PluginClassId, state: Json): string[] {
  if (!sameId(plugin, DOCK) || state === null) return [];
  if (!isDockState(state)) throw new Error("The dock's state does not have the shape that its schema gives.");
  const views = orderedViews(state);
  const active = views.find(([id]) => id === state.active);
  return [
    ...(active === undefined ? [] : [`The active view is ${active[1].name} (id: ${active[0]}).`]),
    ...views.map(([id, view]) => `- ${view.name} (id: ${id}): ${placed(view)}`),
  ];
}

// Each view of the state, with its id, in the order of the navigation.
function orderedViews(state: DockState): [ViewId, View][] {
  return viewOrder(state).flatMap((id) => {
    const view = state.views[id];
    return view === undefined ? [] : [[id, view]];
  });
}

// The panels that the view's grid places, in reading order, each by the id of
// its block or by the id of its plugin's class, as
// blockr.core::edit_board_plugin, or "empty" where it places none.
function placed(view: View): string {
  const panels = gridPanels(view.grid).map((panel) => ("block" in panel ? panel.block : `${panel.plugin.package}::${panel.plugin.id}`));
  return panels.length === 0 ? "empty" : panels.join(", ");
}

/** What the module gives blockr.assistant, its describe(). */
export default {
  /**
   * Returns the lines that tell the model what the dock's state holds now: the
   * active view, and each view with the panels that its grid places.
   * It returns none for another plugin class, or if the board holds no state
   * for the dock.
   * It throws if the state does not have the shape of the dock's state.
   */
  describe,
};
