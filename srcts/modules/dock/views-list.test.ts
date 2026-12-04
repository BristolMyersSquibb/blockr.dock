// The items of a tree of views and folders, and where a drag among them
// lands.

import { describe, expect, test } from "vitest";
import { defaultState } from "../../state/index.ts";
import type { DockState, Entry, Folder, FolderId, View } from "../../state/index.ts";
import { dropOn, entryOf, itemsOf, keyOf } from "./views-list.ts";
import type { Item, Target } from "./views-list.ts";

function view(folder: FolderId | null, index: string): View {
  return { name: "View", folder, index, grid: { orientation: "horizontal", children: [], sizes: [] } };
}

function folder(parent: FolderId | null, index: string): Folder {
  return { name: "Folder", folder: parent, index };
}

// The page's board: Overview at the top, then the folder Safety, which holds
// Adverse events and the folder Nested, which holds Labs, and then Listing.
const state: DockState = {
  ...defaultState,
  views: {
    overview: view(null, "a0"),
    ae: view("safety", "a0"),
    labs: view("nested", "a0"),
    listing: view(null, "a2"),
  },
  folders: { safety: folder(null, "a1"), nested: folder("safety", "a1") },
  active: "overview",
};

// Each item as its key, followed by the items that a folder holds, indented by
// two spaces.
function listed(items: readonly Item[], depth = 0): string[] {
  return items.flatMap(({ entry, items: held }) => [`${"  ".repeat(depth)}${keyOf(entry)}`, ...listed(held ?? [], depth + 1)]);
}

describe("itemsOf()", () => {
  test("lists the views and folders of the top, each folder with what it holds", () => {
    expect(listed(itemsOf(state, null))).toEqual([
      "view:overview",
      "folder:safety",
      "  view:ae",
      "  folder:nested",
      "    view:labs",
      "view:listing",
    ]);
    // A view holds no items, and an empty folder holds none.
    expect(itemsOf(state, null)[0]?.items).toBeUndefined();
    expect(itemsOf({ ...defaultState, folders: { empty: folder(null, "a0") } }, null)).toEqual([{ entry: { folder: "empty" }, items: [] }]);
  });

  test("lists what a folder holds, for the popover of its tab", () => {
    expect(listed(itemsOf(state, "safety"))).toEqual(["view:ae", "folder:nested", "  view:labs"]);
  });

  test("lists at the top the folders that sit in themselves", () => {
    const loop: DockState = {
      ...defaultState,
      views: { inside: view("x", "a0") },
      folders: { x: folder("y", "a0"), y: folder("x", "a1") },
    };
    expect(listed(itemsOf(loop, null))).toEqual(["folder:x", "  view:inside", "folder:y"]);
    expect(listed(itemsOf(loop, "x"))).toEqual(["view:inside"]);
  });
});

describe("the key of an item", () => {
  test("names a view or a folder, and gives it back", () => {
    expect(keyOf({ view: "ae" })).toBe("view:ae");
    expect(keyOf({ folder: "safety" })).toBe("folder:safety");
    expect(entryOf("view:ae")).toEqual({ view: "ae" });
    expect(entryOf("folder:safety")).toEqual({ folder: "safety" });
    // An id may hold the separator.
    expect(entryOf(keyOf({ view: "a:b" }))).toEqual({ view: "a:b" });
    expect(entryOf("ae")).toBeUndefined();
  });
});

describe("dropOn()", () => {
  const on = (moving: Entry, entry: Entry, position: Target["position"]) => dropOn(state, moving, { entry, position });

  test("puts a view or a folder last in a folder that it drops on", () => {
    expect(on({ view: "listing" }, { folder: "safety" }, "on")).toEqual({ folder: "safety", before: undefined });
    expect(on({ view: "overview" }, { folder: "nested" }, "on")).toEqual({ folder: "nested", before: undefined });
  });

  test("puts it before or after a view or a folder, in the folder that lists it", () => {
    expect(on({ view: "listing" }, { view: "overview" }, "before")).toEqual({ folder: null, before: { view: "overview" } });
    expect(on({ view: "listing" }, { view: "ae" }, "after")).toEqual({ folder: "safety", before: { folder: "nested" } });
    expect(on({ view: "listing" }, { folder: "safety" }, "before")).toEqual({ folder: null, before: { folder: "safety" } });
    // After the last in its folder, it goes last there.
    expect(on({ view: "listing" }, { folder: "nested" }, "after")).toEqual({ folder: "safety", before: undefined });
    expect(on({ view: "overview" }, { view: "listing" }, "after")).toEqual({ folder: null, before: undefined });
  });

  test("lands nowhere on a view", () => {
    expect(on({ view: "listing" }, { view: "overview" }, "on")).toBeUndefined();
  });

  test("lands nowhere where the view or folder would stay where it is", () => {
    expect(on({ view: "listing" }, { view: "listing" }, "before")).toBeUndefined();
    expect(on({ view: "listing" }, { folder: "safety" }, "after")).toBeUndefined();
    // Overview sits right before Safety already.
    expect(on({ view: "overview" }, { folder: "safety" }, "before")).toBeUndefined();
    // Labs sits alone in Nested already.
    expect(on({ view: "labs" }, { folder: "nested" }, "on")).toBeUndefined();
  });

  test("lands nowhere where a folder would go into itself or into a folder that it holds", () => {
    expect(on({ folder: "safety" }, { folder: "safety" }, "on")).toBeUndefined();
    expect(on({ folder: "safety" }, { folder: "nested" }, "on")).toBeUndefined();
    expect(on({ folder: "safety" }, { view: "ae" }, "before")).toBeUndefined();
    expect(on({ folder: "safety" }, { view: "labs" }, "after")).toBeUndefined();
    expect(on({ folder: "safety" }, { view: "overview" }, "before")).toEqual({ folder: null, before: { view: "overview" } });
    expect(on({ folder: "nested" }, { view: "listing" }, "after")).toEqual({ folder: null, before: undefined });
  });
});
