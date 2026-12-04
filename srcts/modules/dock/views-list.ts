// The items of a tree that lists the views and folders of the navigation, and
// where a view or folder that a drag moves among them lands
// (./views-menu.tsx).
// A tree lists the views and folders of a folder, or of the top, in the order
// of the navigation, with what each folder holds as the items below the
// folder's item (../../state/navigation.ts).
//
// React Aria's tree says where a drag would land, as a drop target: on an
// item, or before or after it.
// The dock moves the view or folder there:
// - On a folder, it goes last in the folder.
// - Before or after a view or a folder, it goes right before or after it, in
//   the folder that lists it.
// A drop on a view lands nowhere, and so does a drop that leaves the view or
// folder where it is, or that moves a folder into itself or into a folder that
// it holds.

import { foldersHolding, inFolder, sameEntry, sitsAt, within } from "../../state/index.ts";
import type { DockState, Entry, FolderId } from "../../state/index.ts";

export interface Item {
  readonly entry: Entry;
  // The items that a folder holds, or undefined for a view.
  readonly items: readonly Item[] | undefined;
}

// The items that a tree lists from a folder, or from the top for null.
// A folder that the tree has listed already, which only a patch set with
// core's command could leave, holds no items where the tree lists it again,
// so that the tree ends.
export function itemsOf(state: DockState, root: FolderId | null): Item[] {
  const walked = new Set<FolderId>(root === null ? [] : [root]);
  const walk = (folder: FolderId | null): Item[] =>
    inFolder(state, folder).map((entry) => {
      if ("view" in entry) return { entry, items: undefined };
      if (walked.has(entry.folder)) return { entry, items: [] };
      walked.add(entry.folder);
      return { entry, items: walk(entry.folder) };
    });
  return walk(root);
}

// The key of a view's or a folder's item, which differs between a view and a
// folder of the same id.
export function keyOf(entry: Entry): string {
  return "view" in entry ? `view:${entry.view}` : `folder:${entry.folder}`;
}

// The view or folder that an item's key names, or undefined for a key that
// names neither.
export function entryOf(key: string | number): Entry | undefined {
  const text = String(key);
  if (text.startsWith("view:")) return { view: text.slice("view:".length) };
  if (text.startsWith("folder:")) return { folder: text.slice("folder:".length) };
  return undefined;
}

// Where React Aria's tree would drop a drag: on the item, or before or after
// it.
export interface Target {
  readonly entry: Entry;
  readonly position: "on" | "before" | "after";
}

// Where a view or folder that a drag moves lands, as the dock's commands
// move_view and move_folder take it: in a folder, or at the top for null,
// before the view or folder that `before` names, or last where it names none.
export interface Drop {
  readonly folder: FolderId | null;
  readonly before: Entry | undefined;
}

// Where `moving` lands on the target, or undefined where it lands nowhere, as
// the comment at the top of this file says.
export function dropOn(state: DockState, moving: Entry, target: Target): Drop | undefined {
  const drop = placeOf(state, target);
  if (drop === undefined) return undefined;
  if ("folder" in moving && drop.folder !== null && within(state, drop.folder, moving.folder)) return undefined;
  if (drop.before !== undefined && sameEntry(drop.before, moving)) return undefined;
  if (folderOf(state, moving) === drop.folder && sitsAt(state, moving, drop.folder, drop.before)) return undefined;
  return drop;
}

// The place of the target, whatever moves there.
function placeOf(state: DockState, { entry, position }: Target): Drop | undefined {
  if (position === "on") return "folder" in entry ? { folder: entry.folder, before: undefined } : undefined;
  const folder = folderOf(state, entry);
  if (position === "before") return { folder, before: entry };
  const listed = inFolder(state, folder);
  return { folder, before: listed[listed.findIndex((other) => sameEntry(other, entry)) + 1] };
}

// The folder that the navigation lists a view or folder in, or null at the
// top.
function folderOf(state: DockState, entry: Entry): FolderId | null {
  return foldersHolding(state, entry)[0] ?? null;
}
