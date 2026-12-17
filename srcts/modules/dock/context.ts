// What the dock's components share through React's context: CoreApi and the
// app's plugins whose panels the dock draws, each fixed for one opening of a
// board.
// Dockview draws the content of each panel and the header of each tab group
// in a portal of the dock's React tree, so they read the context of the dock's
// root as well.
// The module also holds how the dock gives a block focus, and how it makes the
// id of the plugin whose panel its state names.
// The dock runs its edits through runCommand() of core's React SDK.

import type { BlockId, CoreApi, PluginClassId } from "@blockr/core";
import { createContext, useContext } from "react";
import type { Panel } from "../../state/index.ts";

export interface DockContextValue {
  readonly core: CoreApi;
  // The app's plugins whose class has a `ui`, each with its name, in the order
  // of the app's plugins.
  readonly drawn: ReadonlyMap<PluginClassId, string>;
}

export const DockContext = createContext<DockContextValue | null>(null);

export function useDock(): DockContextValue {
  const value = useContext(DockContext);
  if (value === null) throw new Error("A component of the dock is drawn outside the dock.");
  return value;
}

// The id of the class of the plugin whose panel the dock's state names, as
// core makes it of the package and the id that the state holds.
// So === finds it among the ids that core gives, as `drawn` holds them, and
// core finds the plugin by it.
export function panelClass(core: Pick<CoreApi, "id">, panel: Extract<Panel, { readonly plugin: unknown }>): PluginClassId {
  return core.id(panel.plugin.package, panel.plugin.id);
}

// Gives a block focus in CoreApi.focus, unless it has it.
export function giveFocus(core: CoreApi, block: BlockId): void {
  if (core.focus.get() !== block) core.focus.set(block);
}
