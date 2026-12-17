// The views menu on the bar, with its folders, its manage mode and the line
// of tabs, on blockr.core's CoreApi for tests
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.5#the-docks-own-parts).

import type { CoreApi, Json, JsonBoard } from "@blockr/core";
import { stubCore } from "@blockr/core/stubs";
import { Check, ChevronDown, ChevronRight, GripVertical, Plus, SlidersHorizontal, X } from "@blockr/ui/icons";
import { fieldError, pressAndRelease, rowOf, rows, shownIcon, shownTip, step, tipOnFocus } from "@blockr/ui/stubs";
import { act } from "react";
import { describe, expect, onTestFinished, test } from "vitest";
import type { DockState, Folder, FolderId, View } from "../../state/index.ts";
import {
  DOCK,
  click,
  drawn,
  hello as dockHello,
  modules,
  offered,
  pressOn,
  TIP_SHOWS,
  typeInto,
  waitFor,
} from "./testing.ts";

function view(name: string, folder: FolderId | null, index: string): View {
  return { name, folder, index, grid: { orientation: "horizontal", children: [], sizes: [] } };
}

function folder(name: string, parent: FolderId | null, index: string): Folder {
  return { name, folder: parent, index };
}

// The page's board: Overview at the top, then the folder Safety, which holds
// Adverse events and the folder Nested, which holds Labs, and then Listing.
// Adverse events is the active view.
const navigation: DockState = {
  views: {
    overview: view("Overview", null, "a0"),
    ae: view("Adverse events", "safety", "a0"),
    labs: view("Labs", "nested", "a0"),
    listing: view("Listing", null, "a2"),
  },
  folders: { safety: folder("Safety", null, "a1"), nested: folder("Nested", "safety", "a1") },
  active: "ae",
  visible: {},
};

interface StartOptions {
  readonly state?: DockState;
  readonly tabs?: boolean;
  readonly locked?: boolean;
  // The navbar items as R writes them, none for the default bar.
  readonly navbar?: readonly Json[];
}

// Starts core with the dock as the app's frontend on a board that holds the
// dock's state given, the page's unless given, and stops it as the test
// finishes.
async function startViews(options: StartOptions = {}) {
  const board: JsonBoard = {
    format: 1,
    packages: { "blockr.core": "0.2.0", "blockr.dock": "0.2.1" },
    board: {
      id: "curious_otter",
      name: "Curious otter",
      blocks: {},
      links: {},
      stacks: {},
      options: {
        "blockr.dock": {
          compact: { value: false, version: 1 },
          view_tabs: { value: options.tabs ?? false, version: 1 },
          sync_rails: { value: true, version: 1 },
        },
      },
      plugins: { [DOCK.package]: { [DOCK.id]: { state: options.state ?? navigation, version: 1 } } },
    },
  };
  const frontend: Record<string, Json> = options.navbar === undefined ? {} : { navbar: [...options.navbar] };
  const hello = { ...dockHello, lock: { board: options.locked ?? false, load: false }, frontend, board };
  const el = document.createElement("div");
  document.body.append(el);
  const s = await stubCore({ hello, modules, offered, el });
  onTestFinished(() => {
    s.stop();
    el.remove();
  });
  await s.settled();
  await drawn();
  return { ...s, el };
}

// The dock's state on the board.
function stateOf(core: CoreApi): DockState {
  return core.store.board().plugins[DOCK.package]?.[DOCK.id] as DockState;
}

function bar(el: HTMLElement): HTMLElement {
  const found = el.querySelector<HTMLElement>(".blockr-dock-bar");
  if (found === null) throw new Error("The dock draws no bar.");
  return found;
}

// The button of the views menu on the bar.
function viewsButton(el: HTMLElement): HTMLButtonElement {
  const found = bar(el).querySelector<HTMLButtonElement>(".blockr-dock-views-button, .blockr-dock-views-chevron");
  if (found === null) throw new Error("The bar draws no views menu.");
  return found;
}

// The dialog of a popover of the views menu that is open, by its name: "Views"
// for the menu, "Manage views" for manage mode, and a folder's name for the
// popover of the folder's tab.
function dialog(label: string): HTMLElement {
  const found = document.querySelector<HTMLElement>(`[role="dialog"][aria-label="${label}"]`);
  if (found === null) throw new Error(`No dialog "${label}" is open.`);
  return found;
}

// The items of a dialog's tree, each as its name, indented by two spaces for
// each folder that holds it, with a folder's name after "+" while it is
// collapsed and "-" while it is expanded, and "*" after the active view's.
function treeRows(root: HTMLElement): string[] {
  return rows(root).map((item) => {
    const depth = Number(item.getAttribute("aria-level")) - 1;
    const fold = item.getAttribute("aria-expanded");
    const mark = fold === null ? "" : fold === "true" ? "- " : "+ ";
    const active = item.dataset.current === undefined ? "" : " *";
    return `${"  ".repeat(depth)}${mark}${item.textContent}${active}`;
  });
}

// The items of manage mode, each as its name, indented by two spaces for each
// folder that holds it.
function managedRows(root: HTMLElement): string[] {
  return rows(root).map((item) => `${"  ".repeat(Number(item.getAttribute("aria-level")) - 1)}${item.textContent}`);
}

// The button inside the element whose label or text is given.
function button(root: ParentNode, name: string): HTMLButtonElement {
  const found = [...root.querySelectorAll<HTMLButtonElement>("button")].find(
    (b) => b.getAttribute("aria-label") === name || b.textContent === name,
  );
  if (found === undefined) throw new Error(`No button "${name}".`);
  return found;
}

// The item of manage mode of the view or folder whose name is given.
function managed(root: HTMLElement, name: string): HTMLElement {
  const found = rows(root).find((item) => item.querySelector(".blockr-dock-views-name")?.textContent === name);
  if (found === undefined) throw new Error(`No item "${name}".`);
  return found;
}

// The name of a view or a folder in manage mode, which renames it on a press.
function nameOf(item: HTMLElement): HTMLElement {
  const found = item.querySelector<HTMLElement>(".blockr-dock-views-name");
  if (found === null) throw new Error("The item shows no name.");
  return found;
}

// The field that renames a view or a folder in manage mode.
function field(root: HTMLElement): HTMLInputElement {
  const found = root.querySelector<HTMLInputElement>(".blockr-dock-views-field input");
  if (found === null) throw new Error("No field shows.");
  return found;
}

// Opens the views menu with a click, and gives its dialog.
// The button takes the focus first, as a browser's click gives it, and as
// React Aria gives it back as the popover closes.
async function openViews(el: HTMLElement): Promise<HTMLElement> {
  act(() => {
    viewsButton(el).focus();
  });
  click(viewsButton(el));
  await drawn();
  return dialog("Views");
}

// Opens the views menu and turns it to manage mode, and gives its dialog.
async function openManage(el: HTMLElement): Promise<HTMLElement> {
  const menu = await openViews(el);
  click(button(menu, "Manage views"));
  await drawn();
  return dialog("Manage views");
}

// Presses a key on the element that has the focus and lets it go, as React
// Aria runs a button or a tree's key as the key goes up, and lets the page
// draw.
async function key(name: string): Promise<void> {
  await step(() => {
    pressAndRelease(document.activeElement as HTMLElement, name);
  });
  await drawn();
}

// The text of the element that has the focus, or its label where it has one.
function focused(): string {
  const active = document.activeElement;
  return active?.getAttribute("aria-label") ?? active?.textContent ?? "";
}

describe("the views menu", () => {
  test("shows the active view's name on the bar, with a rule after it", async () => {
    const { el } = await startViews();

    const views = viewsButton(el);
    expect(views.textContent).toBe("Adverse events");
    expect(views.getAttribute("aria-label")).toBe("Views: Adverse events");
    expect(views.getAttribute("aria-expanded")).toBe("false");
    expect(shownIcon(views.querySelector(".blockr-dock-chevron"))).toEqual(ChevronDown);
    expect(views.parentElement?.lastElementChild?.className).toBe("blockr-dock-bar-rule");
    expect(bar(el).dataset.tabs).toBeUndefined();
  });

  test("lists the views and folders in a tree in a popover, in the order of the navigation, with the folders that hold the active view open", async () => {
    const { el } = await startViews();
    const menu = await openViews(el);

    expect(viewsButton(el).getAttribute("aria-expanded")).toBe("true");
    // The popover sits at the end of the page's body, outside the dock.
    expect(el.contains(menu)).toBe(false);
    expect(menu.closest(".blockr-dock-views-popover")).not.toBeNull();
    expect(menu.querySelector('[role="treegrid"]')?.getAttribute("aria-label")).toBe("Views");
    expect(treeRows(menu)).toEqual(["Overview", "- Safety", "  Adverse events *", "  + Nested", "Listing"]);
    // The active view's item takes the focus, and a folder's item starts on
    // its chevron.
    expect(document.activeElement).toBe(rowOf(menu, "Adverse events"));
    expect(shownIcon(rowOf(menu, "Safety").querySelector('[slot="chevron"]'))).toEqual(ChevronRight);
    // A screen reader hears the active view's item as the active view.
    expect(rowOf(menu, "Adverse events").getAttribute("aria-label")).toBe("Adverse events, active view");
    expect(rowOf(menu, "Listing").getAttribute("aria-label")).toBe("Listing");
    // Below the tree, after a rule, the buttons that manage the views and
    // show them as tabs.
    const actions = [...menu.querySelectorAll(".blockr-dock-views-action")];
    expect(actions.map((action) => action.textContent)).toEqual(["Manage views", "Show views as tabs"]);
    expect(actions[0]?.previousElementSibling?.getAttribute("role")).toBe("separator");
    expect(shownIcon(button(menu, "Manage views"))).toEqual(SlidersHorizontal);
  });

  test("opens and closes a folder in place, and keeps which folders are open on the screen, out of the board", async () => {
    const { el, core } = await startViews();
    const before = core.store.board();
    let menu = await openViews(el);

    click(rowOf(menu, "Nested"));
    await drawn();
    expect(treeRows(menu)).toEqual(["Overview", "- Safety", "  Adverse events *", "  - Nested", "    Labs", "Listing"]);
    // The menu stays open.
    expect(viewsButton(el).getAttribute("aria-expanded")).toBe("true");

    click(rowOf(menu, "Safety").querySelector('[slot="chevron"]'));
    await drawn();
    expect(treeRows(menu)).toEqual(["Overview", "+ Safety", "Listing"]);

    // The menu opens again with the folders that hold the active view open,
    // and Nested still open inside Safety.
    click(viewsButton(el));
    await drawn();
    expect(document.querySelector('[role="dialog"][aria-label="Views"]')).toBeNull();
    menu = await openViews(el);
    expect(treeRows(menu)).toEqual(["Overview", "- Safety", "  Adverse events *", "  - Nested", "    Labs", "Listing"]);

    expect(core.store.board()).toBe(before);
    expect(core.store.canUndo()).toBe(false);
  });

  test("switches views on a press of a view's item, with no undo step, and closes", async () => {
    const { el, core } = await startViews();
    const menu = await openViews(el);

    click(rowOf(menu, "Listing"));
    await drawn();
    expect(stateOf(core).active).toBe("listing");
    expect(core.store.canUndo()).toBe(false);
    expect(viewsButton(el).getAttribute("aria-expanded")).toBe("false");
    expect(document.querySelector('[role="dialog"][aria-label="Views"]')).toBeNull();
    expect(viewsButton(el).textContent).toBe("Listing");
  });

  test("switches views under the board lock, which leaves out managing them and showing them as tabs", async () => {
    const { el, core } = await startViews({ locked: true });
    const menu = await openViews(el);

    expect(treeRows(menu)).toEqual(["Overview", "- Safety", "  Adverse events *", "  + Nested", "Listing"]);
    expect(menu.textContent).not.toContain("Manage views");
    expect(menu.textContent).not.toContain("Show views as tabs");
    expect(menu.querySelector('[role="separator"]')).toBeNull();
    click(rowOf(menu, "Overview"));
    await drawn();
    expect(stateOf(core).active).toBe("overview");
  });

  test("opens from the keyboard on the active view, through whose tree the arrow keys move and open and close folders, and Tab moves on to the buttons below it", async () => {
    const { el, core } = await startViews();
    act(() => {
      viewsButton(el).focus();
    });
    await key("Enter");
    const menu = dialog("Views");

    expect(document.activeElement).toBe(rowOf(menu, "Adverse events"));
    await key("ArrowDown");
    expect(focused()).toBe("Nested");
    await key("ArrowRight");
    expect(treeRows(menu)).toContain("    Labs");
    await key("ArrowLeft");
    expect(treeRows(menu)).not.toContain("    Labs");
    await key("ArrowLeft");
    expect(focused()).toBe("Safety");
    await key("Home");
    expect(focused()).toBe("Overview");
    await key("End");
    expect(focused()).toBe("Listing");
    await key("Tab");
    expect(focused()).toBe("Manage views");
    await key("Tab");
    expect(focused()).toBe("Show views as tabs");
    // The focus stays in the popover.
    await key("Tab");
    expect(focused()).toBe("Listing");
    await key("Enter");
    expect(stateOf(core).active).toBe("listing");
    expect(document.activeElement).toBe(viewsButton(el));
  });

  test("closes on Escape, and the focus goes back to its button", async () => {
    const { el } = await startViews();
    act(() => {
      viewsButton(el).focus();
    });
    await key("Enter");
    expect(focused()).toBe("Adverse events, active view");
    await key("Escape");
    expect(document.querySelector('[role="dialog"][aria-label="Views"]')).toBeNull();
    expect(document.activeElement).toBe(viewsButton(el));
  });

  test("names the active view in full in its button's tooltip where the bar cuts the name short, and nothing while the menu is open", async () => {
    const { el } = await startViews();
    const views = viewsButton(el);
    const label = views.querySelector<HTMLElement>(".blockr-dock-bar-label");
    if (label === null) throw new Error("The button shows no name.");
    Object.defineProperty(label, "scrollWidth", { configurable: true, value: 120 });
    Object.defineProperty(label, "clientWidth", { configurable: true, value: 40 });
    const enter = () => {
      act(() => {
        views.dispatchEvent(new PointerEvent("pointerenter", { pointerType: "mouse" }));
      });
    };

    enter();
    await waitFor(() => {
      expect(shownTip()).toBe("Adverse events");
    }, TIP_SHOWS);
    pressOn(document.body, "Escape");
    await drawn();
    expect(shownTip()).toBeNull();

    // While the menu is open, none shows, where one would show at once, as
    // just after another.
    const menu = await openViews(el);
    enter();
    await drawn();
    expect(shownTip()).toBeNull();
    pressOn(menu, "Escape");
    await drawn();
    expect(document.querySelector('[role="dialog"][aria-label="Views"]')).toBeNull();

    enter();
    await waitFor(() => {
      expect(shownTip()).toBe("Adverse events");
    }, TIP_SHOWS);
    pressOn(document.body, "Escape");
    await drawn();
    // The bar shows the name whole.
    Object.defineProperty(label, "scrollWidth", { configurable: true, value: 40 });
    enter();
    await drawn();
    expect(shownTip()).toBeNull();
  });

  test("turns the line of tabs on and off from the toggle Show views as tabs, which ends on a check while it is on, and closes", async () => {
    const { el, core } = await startViews();
    let menu = await openViews(el);
    const toggle = button(menu, "Show views as tabs");
    expect(toggle.getAttribute("aria-pressed")).toBe("false");
    expect(toggle.querySelector(".blockr-dock-check")).toBeNull();

    click(toggle);
    await drawn();
    expect(core.store.board().options["blockr.dock"]?.view_tabs).toBe(true);
    expect(viewsButton(el).getAttribute("aria-expanded")).toBe("false");

    menu = await openViews(el);
    expect(button(menu, "Show views as tabs").getAttribute("aria-pressed")).toBe("true");
    expect(shownIcon(button(menu, "Show views as tabs").querySelector(".blockr-dock-check"))).toEqual(Check);
    click(button(menu, "Show views as tabs"));
    await drawn();
    expect(core.store.board().options["blockr.dock"]?.view_tabs).toBe(false);
  });
});

describe("the views menu in manage mode", () => {
  test("turns on from Manage views, and back to the tree on Done or as the popover closes", async () => {
    const { el } = await startViews();
    let menu = await openManage(el);

    expect(managedRows(menu)).toEqual(["Overview", "Safety", "  Adverse events", "  Nested", "Listing"]);
    // The active view's item takes the focus.
    expect(document.activeElement).toBe(managed(menu, "Adverse events"));
    expect([...menu.querySelectorAll(".blockr-dock-views-foot button")].map((b) => b.textContent)).toEqual([
      "New view",
      "New folder",
      "Done",
    ]);
    // An item starts on the button that drags it, a folder's on its chevron
    // too, and ends on its cross, while the buttons that add start on a plus.
    const safety = managed(menu, "Safety");
    expect(shownIcon(button(safety, "Drag Safety"))).toEqual(GripVertical);
    expect(shownIcon(safety.querySelector('[slot="chevron"]'))).toEqual(ChevronRight);
    expect(shownIcon(button(safety, "Remove Safety"))).toEqual(X);
    expect(shownIcon(button(menu, "New view"))).toEqual(Plus);
    expect(shownIcon(button(menu, "New folder"))).toEqual(Plus);

    click(button(menu, "Done"));
    await drawn();
    menu = dialog("Views");
    expect(treeRows(menu)).toContain("Overview");

    click(button(menu, "Manage views"));
    await drawn();
    dialog("Manage views");
    click(viewsButton(el));
    await drawn();
    expect(document.querySelector('[role="dialog"][aria-label="Manage views"]')).toBeNull();
    menu = await openViews(el);
    expect(treeRows(menu)).toContain("Overview");

    // Escape closes manage mode, and the focus goes back to the button.
    click(button(menu, "Manage views"));
    await drawn();
    pressOn(dialog("Manage views"), "Escape");
    await drawn();
    expect(document.querySelector('[role="dialog"][aria-label="Manage views"]')).toBeNull();
    expect(document.activeElement).toBe(viewsButton(el));
  });

  test("adds a view last at the top, makes it active, and opens its name in a field that renames it", async () => {
    const { el, core } = await startViews();
    const menu = await openManage(el);

    click(button(menu, "New view"));
    await drawn();
    const state = stateOf(core);
    const added = state.active ?? "";
    expect(state.views[added]).toMatchObject({ name: "View 5", folder: null });
    expect(managedRows(menu).at(-1)).toBe("");
    const name = field(menu);
    expect(name.value).toBe("View 5");
    expect(document.activeElement).toBe(name);

    typeInto(name, "Demographics");
    // Enter's default goes, since the keypress that follows would press the
    // name, which takes the focus back, and open the field again.
    expect(pressOn(name, "Enter")).toBe(true);
    await drawn();
    expect(stateOf(core).views[added]?.name).toBe("Demographics");
    expect(managedRows(menu).at(-1)).toBe("Demographics");
    // The keyboard stays on the item.
    expect(document.activeElement).toBe(nameOf(managed(menu, "Demographics")));
    expect(viewsButton(el).textContent).toBe("Demographics");
  });

  test("adds a folder last at the top, and opens its name in a field", async () => {
    const { el, core } = await startViews();
    const menu = await openManage(el);

    click(button(menu, "New folder"));
    await drawn();
    const added = Object.keys(stateOf(core).folders).find((id) => id !== "safety" && id !== "nested") ?? "";
    expect(stateOf(core).folders[added]).toMatchObject({ name: "Folder 3", folder: null });
    const name = field(menu);
    expect(name.value).toBe("Folder 3");
    typeInto(name, "Efficacy");
    act(() => {
      name.blur();
    });
    await drawn();
    expect(stateOf(core).folders[added]?.name).toBe("Efficacy");
    expect(stateOf(core).active).toBe("ae");
  });

  test("renames a view or a folder on a press of its name, gives up on Escape, and refuses an empty name, while the popover stays open", async () => {
    const { el, core } = await startViews();
    const menu = await openManage(el);
    // The keyboard moves on to the name from its item.
    act(() => {
      managed(menu, "Safety").focus();
    });
    expect(await tipOnFocus(nameOf(managed(menu, "Safety")))).toBe("Click to rename");

    click(nameOf(managed(menu, "Safety")));
    await drawn();
    let name = field(menu);
    expect(name.getAttribute("aria-label")).toBe("Folder name");
    typeInto(name, "Safety tables");
    pressOn(name, "Enter");
    await drawn();
    expect(stateOf(core).folders.safety?.name).toBe("Safety tables");

    click(nameOf(managed(menu, "Listing")));
    await drawn();
    name = field(menu);
    typeInto(name, "Listings");
    const escaped = pressOn(name, "Escape");
    await drawn();
    // Escape gives up the edit alone, and keeps the popover open.
    expect(escaped).toBe(true);
    expect(stateOf(core).views.listing?.name).toBe("Listing");
    expect(menu.querySelector(".blockr-dock-views-field")).toBeNull();
    expect(viewsButton(el).getAttribute("aria-expanded")).toBe("true");

    click(nameOf(managed(menu, "Listing")));
    await drawn();
    name = field(menu);
    typeInto(name, "   ");
    pressOn(name, "Enter");
    await drawn();
    // The field stays and says why, and gives the empty name up when it loses
    // the focus.
    expect(field(menu)).toBe(name);
    expect(fieldError(menu)).toBe("A name cannot be empty.");
    act(() => {
      name.blur();
    });
    await drawn();
    expect(menu.querySelector(".blockr-dock-views-field")).toBeNull();
    expect(stateOf(core).views.listing?.name).toBe("Listing");
    expect(viewsButton(el).getAttribute("aria-expanded")).toBe("true");
  });

  test("leaves the keys to the field while it shows, rather than moving the focus by the arrow keys or to the item that starts with a letter typed", async () => {
    const { el } = await startViews();
    const menu = await openManage(el);

    click(nameOf(managed(menu, "Safety")));
    await drawn();
    const name = field(menu);
    for (const typed of ["O", "L", "ArrowLeft", "ArrowRight", "ArrowDown", "ArrowUp", "Home", "End"]) {
      await key(typed);
      expect(document.activeElement, typed).toBe(name);
    }
  });

  test("removes a view or a folder once its item asks, and gives the question up on Escape", async () => {
    const { el, core } = await startViews();
    const menu = await openManage(el);
    act(() => {
      managed(menu, "Listing").focus();
    });
    expect(await tipOnFocus(button(managed(menu, "Listing"), "Remove Listing"))).toBe("Remove view");

    click(button(managed(menu, "Listing"), "Remove Listing"));
    await drawn();
    const asking = menu.querySelector<HTMLElement>(".blockr-dock-views-confirming");
    expect(asking?.textContent).toBe("Remove “Listing”?Remove");
    expect(focused()).toBe("Remove");
    pressOn(document.activeElement, "Escape");
    await drawn();
    expect(menu.querySelector(".blockr-dock-views-confirming")).toBeNull();
    expect(Object.keys(stateOf(core).views)).toContain("listing");
    // Escape gives up the question alone, and keeps the popover open.
    expect(viewsButton(el).getAttribute("aria-expanded")).toBe("true");

    click(button(managed(menu, "Listing"), "Remove Listing"));
    await drawn();
    click(button(menu, "Remove"));
    await drawn();
    expect(Object.keys(stateOf(core).views)).not.toContain("listing");
    expect(core.store.canUndo()).toBe(true);

    // Removing a folder moves what it holds up, in its place.
    click(button(managed(menu, "Safety"), "Remove Safety"));
    await drawn();
    click(button(menu, "Remove"));
    await drawn();
    expect(managedRows(menu)).toEqual(["Overview", "Adverse events", "Nested"]);
  });

  test("offers no cross for the last view, which the dock does not remove", async () => {
    const lone: DockState = { views: { only: view("Only", null, "a0") }, folders: {}, active: "only", visible: {} };
    const { el } = await startViews({ state: lone });
    const menu = await openManage(el);

    expect(managedRows(menu)).toEqual(["Only"]);
    expect(managed(menu, "Only").querySelector(".blockr-dock-views-remove")).toBeNull();
  });

  test("moves a view or a folder where a drag by the keyboard drops it, as one undo step", async () => {
    const { el, core } = await startViews();
    const menu = await openManage(el);

    // Listing goes into Safety, by a drop on Safety's item.
    act(() => {
      button(managed(menu, "Listing"), "Drag Listing").focus();
    });
    await key("Enter");
    while (focused() !== "Drop on Safety") await key("ArrowDown");
    await key("Enter");
    expect(stateOf(core).views.listing?.folder).toBe("safety");
    expect(managedRows(dialog("Manage views"))).toEqual(["Overview", "Safety", "  Adverse events", "  Nested", "  Listing"]);

    act(() => {
      core.store.undo();
    });
    await drawn();
    expect(stateOf(core).views.listing).toEqual(navigation.views.listing);

    // Overview goes between Adverse events and Nested.
    act(() => {
      button(managed(menu, "Overview"), "Drag Overview").focus();
    });
    await key("Enter");
    while (focused() !== "Insert between Adverse events and Nested") await key("ArrowDown");
    await key("Enter");
    expect(managedRows(dialog("Manage views"))).toEqual(["Safety", "  Adverse events", "  Overview", "  Nested", "Listing"]);
  });

  test("offers no drop on a view, none that leaves the view or folder where it is, and none of a folder into itself", async () => {
    const { el, core } = await startViews();
    const before = core.store.board();
    const menu = await openManage(el);
    // The places that a drag offers, from the first that it moves to on, as
    // React Aria names them.
    const offered = async (name: string): Promise<string[]> => {
      act(() => {
        button(managed(menu, name), `Drag ${name}`).focus();
      });
      await key("Enter");
      const places = [focused()];
      for (;;) {
        await key("ArrowDown");
        if (places.includes(focused())) break;
        places.push(focused());
      }
      await key("Escape");
      return places.toSorted();
    };

    expect(await offered("Listing")).toEqual(
      [
        "Insert before Overview",
        "Insert between Overview and Safety",
        "Drop on Safety",
        "Insert before Adverse events",
        "Insert between Adverse events and Nested",
        "Drop on Nested",
        "Insert after Nested",
      ].toSorted(),
    );
    expect(await offered("Safety")).toEqual(["Insert before Overview", "Insert after Listing"].toSorted());
    expect(core.store.board()).toBe(before);
  });
});

describe("the line of tabs", () => {
  test("draws a tab for each view and folder at the top, then the menu as a chevron alone, and grows the bar over the dock", async () => {
    const { el } = await startViews({ tabs: true });

    const line = bar(el).querySelector<HTMLElement>(".blockr-dock-bar-views");
    expect(line?.dataset.tabs).toBe("");
    expect([...(line?.querySelectorAll(".blockr-dock-tab") ?? [])].map((tab) => tab.textContent)).toEqual([
      "Overview",
      "Safety",
      "Listing",
    ]);
    const chevron = viewsButton(el);
    expect(chevron.className).toContain("blockr-dock-views-chevron");
    expect(chevron.textContent).toBe("");
    expect(chevron.getAttribute("aria-label")).toBe("Views");
    expect(shownIcon(chevron)).toEqual(ChevronDown);
    expect(line?.querySelector(".blockr-dock-bar-rule")).toBeNull();
    expect(bar(el).dataset.tabs).toBe("");
    expect(el.querySelector<HTMLElement>(".blockr-dock")?.dataset.tabs).toBe("");
  });

  test("switches views from a view's tab, and marks the tab of the active view or of the folder that holds it", async () => {
    const { el, core } = await startViews({ tabs: true });
    const tab = (name: string) => button(bar(el).querySelector(".blockr-dock-tabs") ?? el, name);

    expect(tab("Safety").getAttribute("aria-current")).toBe("true");
    expect(tab("Overview").getAttribute("aria-current")).toBeNull();
    click(tab("Listing"));
    await drawn();
    expect(stateOf(core).active).toBe("listing");
    expect(tab("Listing").getAttribute("aria-current")).toBe("page");
    expect(tab("Safety").getAttribute("aria-current")).toBeNull();
    expect(core.store.canUndo()).toBe(false);
  });

  test("opens from a folder's tab a popover with a tree of what the folder holds, in which folders open and close", async () => {
    const { el, core } = await startViews({ tabs: true });
    const safety = button(bar(el).querySelector(".blockr-dock-tabs") ?? el, "Safety");
    expect(safety.getAttribute("aria-expanded")).toBe("false");
    expect(shownIcon(safety.querySelector(".blockr-dock-chevron"))).toEqual(ChevronDown);

    click(safety);
    await drawn();
    const menu = dialog("Safety");
    expect(safety.getAttribute("aria-expanded")).toBe("true");
    expect(treeRows(menu)).toEqual(["Adverse events *", "+ Nested"]);
    click(rowOf(menu, "Nested"));
    await drawn();
    expect(treeRows(menu)).toEqual(["Adverse events *", "- Nested", "  Labs"]);

    // The views menu shows Nested open too.
    click(safety);
    await drawn();
    click(viewsButton(el));
    await drawn();
    expect(treeRows(dialog("Views"))).toContain("    Labs");
    click(viewsButton(el));
    await drawn();

    click(safety);
    await drawn();
    click(rowOf(dialog("Safety"), "Labs"));
    await drawn();
    expect(stateOf(core).active).toBe("labs");
    expect(safety.getAttribute("aria-expanded")).toBe("false");
    expect(safety.getAttribute("aria-current")).toBe("true");
  });

  test("says so where a folder holds nothing", async () => {
    const empty: DockState = { ...navigation, folders: { ...navigation.folders, empty: folder("Empty", null, "a3") } };
    const { el } = await startViews({ state: empty, tabs: true });

    click(button(bar(el).querySelector(".blockr-dock-tabs") ?? el, "Empty"));
    await drawn();
    expect(dialog("Empty").textContent).toBe("This folder is empty.");
  });

  test("is a toolbar of blockr.ui, through whose tabs the arrow keys move the focus, beside the menu's chevron, whose tooltip names it", async () => {
    const { el } = await startViews({ tabs: true });
    const line = bar(el).querySelector<HTMLElement>(".blockr-dock-tabs");
    if (line === null) throw new Error("The bar draws no line of tabs.");
    expect(line.getAttribute("role")).toBe("toolbar");
    expect(line.getAttribute("aria-label")).toBe("Views");

    // React Aria steps back through a tree walker, whose previousNode()
    // happy-dom does not run as a browser does, so the test steps forward
    // only.
    act(() => {
      button(line, "Overview").focus();
    });
    pressOn(document.activeElement, "ArrowRight");
    expect(document.activeElement).toBe(button(line, "Safety"));
    pressOn(document.activeElement, "ArrowRight");
    expect(document.activeElement).toBe(button(line, "Listing"));

    expect(await tipOnFocus(viewsButton(el))).toBe("Views");
  });

  test("opens a folder's popover at the end of the page's body, outside the line, so that the tree's arrow keys reach the tree", async () => {
    const { el } = await startViews({ tabs: true });
    const line = bar(el).querySelector<HTMLElement>(".blockr-dock-tabs");
    if (line === null) throw new Error("The bar draws no line of tabs.");
    const safety = button(line, "Safety");

    act(() => {
      safety.focus();
    });
    await key("Enter");
    const menu = dialog("Safety");
    expect(el.contains(menu)).toBe(false);
    expect(menu.closest(".blockr-dock-views-popover")).not.toBeNull();
    expect(document.activeElement).toBe(rowOf(menu, "Adverse events"));

    await key("ArrowDown");
    expect(focused()).toBe("Nested");
    await key("ArrowRight");
    expect(treeRows(menu)).toEqual(["Adverse events *", "- Nested", "  Labs"]);
    await key("ArrowLeft");
    expect(treeRows(menu)).toEqual(["Adverse events *", "+ Nested"]);
    expect(focused()).toBe("Nested");
  });

  test("leaves the bar and the dock as they are where the bar holds no views menu", async () => {
    const navbar: Json[] = [
      { kind: "part", id: "logo" },
      { kind: "part", id: "options" },
    ];
    const { el } = await startViews({ tabs: true, navbar });

    expect(bar(el).querySelector(".blockr-dock-tabs")).toBeNull();
    expect(bar(el).dataset.tabs).toBeUndefined();
    expect(el.querySelector<HTMLElement>(".blockr-dock")?.dataset.tabs).toBeUndefined();
  });
});
