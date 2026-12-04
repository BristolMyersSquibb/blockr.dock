// The dock's options sidebar, on blockr.core's CoreApi for tests, with the
// dock as the app's frontend
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.4#settings).
// Besides core's plugins and the dock, the app runs a plugin class of a
// package that only the tests know, blockr.test, which requires a board option
// of that package, zoom. The package defines two more board options, grain and
// texture, which nothing requires. They share a category that no other board
// option has. The default of grain fails.
// Where a test asks, the class requires two more, layout and shade, whose UIs
// are a menu and a select of blockr.ui.

import type { CoreApi, JsonBoard, Option, OptionHost, OptionId, OptionModule, PluginClass } from "@blockr/core";
import { idText } from "@blockr/core/ids";
import { reactModule, useValue } from "@blockr/core/react";
import type { ModuleProps } from "@blockr/core/react";
import { HELLO, id, stubCore } from "@blockr/core/stubs";
import { Button, ComboBox, ComboBoxItem, Menu, MenuItem, MenuTrigger } from "@blockr/ui";
import { ChevronRight, Pin, X } from "@blockr/ui/icons";
import { expectedErrors, find, listFromField, menuItem, openMenu, optionFromLabel, shownIcon, tipOnFocus } from "@blockr/ui/stubs";
import { act } from "react";
import type { ReactElement } from "react";
import { describe, expect, onTestFinished, test, vi } from "vitest";
import * as compactOption from "../compact-option/index.ts";
import * as syncRailsOption from "../sync-rails-option/index.ts";
import * as viewTabsOption from "../view-tabs-option/index.ts";
import * as dock from "./index.tsx";
import { click, drawn, modules, pressFocused, typeInto, waitFor } from "./testing.ts";

// The classes of the dock, of core's basic frontend, which the dock takes the
// place of, and of the plugin of blockr.test, by their Ids.
const DOCK = id("blockr.dock", "dock_plugin");
const BASIC = id("blockr.core", "basic_frontend_plugin");
const VIEWER = id("blockr.test", "viewer_plugin");

// The board options that the tests name, by their Ids.
const COMPACT = id("blockr.dock", "compact");
const VIEW_TABS = id("blockr.dock", "view_tabs");
const ZOOM = id("blockr.test", "zoom");
const GRAIN = id("blockr.test", "grain");
const TEXTURE = id("blockr.test", "texture");
const SHADE = id("blockr.test", "shade");

// The categories of the board options of the dock and of blockr.test.
// Core puts board options of its own on the board too, for reasons of its own.
// A test that lists categories leaves out those that hold core's alone.
const OWN_CATEGORIES = ["Board options", "Extra options", "Theme options", "View options"];

// A UI that shows the board option's value in a number field, and submits the
// number that the user types as the user types it. Escape in a field whose
// number differs from the value reverts the field, and takes the key, so that
// nothing else acts on it.
function numberUi(): OptionModule<number> {
  return {
    render({ el, host }) {
      const field = el.ownerDocument.createElement("input");
      field.type = "number";
      const show = () => {
        field.value = String(host.value());
      };
      show();
      const off = host.on("value", show);
      field.addEventListener("input", () => {
        void host.submit(Number(field.value));
      });
      field.addEventListener("keydown", (event) => {
        if (event.key !== "Escape" || field.value === String(host.value())) return;
        event.preventDefault();
        show();
      });
      el.append(field);
      return () => {
        off();
        field.remove();
      };
    },
  };
}

// The board option of blockr.test that its plugin class requires.
const zoom: Omit<Option, "id"> = {
  label: "Zoom",
  category: "View options",
  schema: { type: "integer", minimum: 1 },
  default: 2,
  ui: numberUi(),
};

// The board option of blockr.test that nothing requires, whose default fails.
const grain: Omit<Option, "id"> = {
  label: "Grain",
  category: "Extra options",
  schema: { type: "integer" },
  default: () => Promise.reject(new Error("Grain has no default.")),
  ui: numberUi(),
};

// The board option of blockr.test that nothing requires, in the category of
// grain.
const texture: Omit<Option, "id"> = {
  label: "Texture",
  category: "Extra options",
  schema: { type: "integer" },
  default: 1,
  ui: numberUi(),
};

// A UI that sets the board option's value from a menu of blockr.ui,
// which React Aria opens in a portal at the end of the page's body, over an
// element that it lays over the whole page.
function menuUi(): OptionModule<string> {
  function MenuUi({ host }: ModuleProps<OptionHost<string>>): ReactElement {
    return (
      <MenuTrigger>
        <Button variant="secondary">Layout</Button>
        <Menu
          aria-label="Layouts"
          onAction={(key) => {
            void host.submit(String(key));
          }}
        >
          <MenuItem id="grid">Grid</MenuItem>
          <MenuItem id="list">List</MenuItem>
        </Menu>
      </MenuTrigger>
    );
  }
  return reactModule(MenuUi);
}

// The board option of blockr.test whose UI is a menu, which its plugin class
// requires where a test asks.
const layout: Omit<Option, "id"> = {
  label: "Layout",
  category: "Overlay options",
  schema: { type: "string", enum: ["grid", "list"] },
  default: "grid",
  ui: menuUi(),
};

// The shades that shade's select offers.
const SHADES = [
  { id: "pale", name: "Pale" },
  { id: "deep", name: "Deep" },
];

// A UI that binds the board option's value to a select of blockr.ui,
// which React Aria opens in a portal at the end of the page's body, while the
// focus stays in its field.
function selectUi(): OptionModule<string> {
  function SelectUi({ host }: ModuleProps<OptionHost<string>>): ReactElement {
    return (
      <ComboBox bound={useValue(host)} label="Shade" defaultItems={SHADES} isRequired>
        {(item) => <ComboBoxItem id={item.id}>{item.name}</ComboBoxItem>}
      </ComboBox>
    );
  }
  return reactModule(SelectUi);
}

// The board option of blockr.test whose UI is a select, which its plugin class
// requires where a test asks, with layout.
const shade: Omit<Option, "id"> = {
  label: "Shade",
  category: "Overlay options",
  schema: { type: "string", enum: ["pale", "deep"] },
  default: "pale",
  ui: selectUi(),
};

// The plugin class of blockr.test, which names no board option itself.
// Its entry in R's reply to hello names zoom, as the method of R's
// plugin_options() for the class would.
const viewer: Omit<PluginClass, "id"> = {};

interface Start {
  // Whether the app sets the board lock.
  readonly locked?: boolean;
  // Whether the plugin class of blockr.test requires layout and shade too.
  readonly overlays?: boolean;
  // The board options that the board holds as it opens, each as its value with
  // the version of its shape, by the package of each and then by its id,
  // those of the board of core's reply to hello unless given.
  readonly options?: JsonBoard["board"]["options"];
}

// Starts core with the dock as the app's frontend, which draws the page in an
// element of the document, and stops it as the test finishes.
async function startSidebar(start: Start = {}) {
  const given: JsonBoard = HELLO.board;
  const board = start.options === undefined ? given : { ...given, board: { ...given.board, options: start.options } };
  const hello = {
    ...HELLO,
    packages: { ...HELLO.packages, "blockr.dock": "0.2.1", "blockr.test": "1.0.0" },
    plugins: [
      ...HELLO.plugins.filter((entry) => id(entry.package, entry.id) !== BASIC),
      {
        package: DOCK.package,
        id: DOCK.id,
        name: "Dock",
        version: 1,
        options: [
          { package: "blockr.dock", id: "compact" },
          { package: "blockr.dock", id: "view_tabs" },
          { package: "blockr.dock", id: "sync_rails" },
          { package: "blockr.core", id: "dark_mode" },
        ],
        frontend: true as const,
        module: "blockr.dock/js/dock.js",
      },
      {
        package: VIEWER.package,
        id: VIEWER.id,
        name: "Viewer",
        version: 1,
        options: (start.overlays === true ? ["zoom", "layout", "shade"] : ["zoom"]).map((option) => ({ package: "blockr.test", id: option })),
        module: "blockr.test/viewer.js",
      },
    ],
    options: {
      ...HELLO.options,
      "blockr.dock": {
        compact: { module: "blockr.dock/compact-option.js", version: 1 },
        view_tabs: { module: "blockr.dock/view-tabs-option.js", version: 1 },
        sync_rails: { module: "blockr.dock/sync-rails-option.js", version: 1 },
      },
      "blockr.test": {
        zoom: { module: "blockr.test/zoom-option.js", version: 1 },
        grain: { module: "blockr.test/grain-option.js", version: 1 },
        texture: { module: "blockr.test/texture-option.js", version: 1 },
        layout: { module: "blockr.test/layout-option.js", version: 1 },
        shade: { module: "blockr.test/shade-option.js", version: 1 },
      },
    },
    lock: { board: start.locked ?? false, load: false },
    board,
  };
  // The modules of the plugin classes and of the board options, by the
  // package and then by the id of each.
  const offered = {
    [DOCK.package]: { [DOCK.id]: dock, compact: compactOption, view_tabs: viewTabsOption, sync_rails: syncRailsOption },
    [VIEWER.package]: {
      [VIEWER.id]: { api: 1, default: viewer },
      zoom: { api: 1, default: zoom },
      grain: { api: 1, default: grain },
      texture: { api: 1, default: texture },
      layout: { api: 1, default: layout },
      shade: { api: 1, default: shade },
    },
  };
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

const sidebarIn = (el: HTMLElement): HTMLElement => find(el, ".blockr-dock-sidebar");
const optionsButton = (el: HTMLElement): HTMLElement => find(el, ".blockr-dock-bar-options");
const isOpen = (el: HTMLElement): boolean => sidebarIn(el).hasAttribute("data-open");

// The categories, in order, each a disclosure of blockr.ui, by their names,
// and those that are expanded.
const categoriesIn = (el: HTMLElement): HTMLElement[] => [...sidebarIn(el).querySelectorAll<HTMLElement>(".blockr-dock-sidebar-category")];
const nameOf = (shown: HTMLElement): string | null => find(shown, ".blockr-dock-sidebar-summary-name").textContent;
const names = (el: HTMLElement): (string | null)[] => categoriesIn(el).map(nameOf);
const ownNames = (el: HTMLElement): (string | null)[] => names(el).filter((name) => name !== null && OWN_CATEGORIES.includes(name));
const expanded = (el: HTMLElement): (string | null)[] => categoriesIn(el).filter((shown) => shown.hasAttribute("data-expanded")).map(nameOf);

function category(el: HTMLElement, name: string): HTMLElement {
  const found = categoriesIn(el).find((shown) => nameOf(shown) === name);
  if (found === undefined) throw new Error(`The sidebar has no category "${name}".`);
  return found;
}

// The button of a category's header, which expands and collapses it.
const summary = (el: HTMLElement, name: string): HTMLElement => find(category(el, name), ".blockr-dock-sidebar-summary button");
const summaries = (el: HTMLElement): HTMLElement[] => categoriesIn(el).map((shown) => find(shown, ".blockr-dock-sidebar-summary button"));

// The board options whose UIs the category holds, in order, each by its id as
// the sidebar writes it in `data-option`, as "zoom of blockr.test".
const optionsIn = (el: HTMLElement, name: string): (string | undefined)[] =>
  [...category(el, name).querySelectorAll<HTMLElement>(".blockr-dock-sidebar-option")].map((frame) => frame.dataset.option);

// The row of the board option given, which holds the option's UI and its
// Reset button, or null where no expanded category shows the option.
const rowOf = (el: HTMLElement, option: OptionId): HTMLElement | null =>
  sidebarIn(el).querySelector<HTMLElement>(`.blockr-dock-sidebar-option[data-option="${idText(option)}"]`);

// The field that the UI of the board option given drew, or null for none.
const fieldOf = (el: HTMLElement, option: OptionId): HTMLElement | null =>
  rowOf(el, option)?.querySelector<HTMLElement>(":is(input, select)") ?? null;

// The input that the UI of the board option given drew.
const inputOf = (el: HTMLElement, option: OptionId): HTMLInputElement =>
  find(sidebarIn(el), `.blockr-dock-sidebar-option[data-option="${idText(option)}"] input`, HTMLInputElement);

// The Reset button of the board option given, or null for none.
const resetOf = (el: HTMLElement, option: OptionId): HTMLElement | null =>
  rowOf(el, option)?.querySelector<HTMLElement>(".blockr-dock-sidebar-reset") ?? null;

// The button whose accessible name, or else whose text, is the one given.
function button(root: ParentNode, name: string): HTMLElement {
  const found = [...root.querySelectorAll<HTMLElement>("button")].find(
    (b) => b.getAttribute("aria-label") === name || (!b.hasAttribute("aria-label") && b.textContent === name),
  );
  if (found === undefined) throw new Error(`No button "${name}".`);
  return found;
}

// The field of shade's select, its combobox.
function shadeField(el: HTMLElement): HTMLInputElement {
  const field = fieldOf(el, SHADE);
  if (!(field instanceof HTMLInputElement)) throw new Error("No field of shade.");
  return field;
}


// Opens the sidebar from the options button, which has the focus first, as a
// click on it gives it in a browser.
async function open(el: HTMLElement): Promise<void> {
  act(() => {
    optionsButton(el).focus();
  });
  click(optionsButton(el));
  await drawn();
}

// Expands the category by a click on its header, and waits for core to draw
// the UIs of the board options given, of that category.
async function expand(el: HTMLElement, name: string, ...options: readonly OptionId[]): Promise<void> {
  click(summary(el, name));
  await waitFor(() => {
    for (const option of options) expect(fieldOf(el, option)).not.toBeNull();
  });
}

// Counts the mounts of board options' UIs that started and ended, each by the
// board option's id as the sidebar writes it.
function countMounts(core: CoreApi): { readonly started: string[]; readonly ended: string[] } {
  const started: string[] = [];
  const ended: string[] = [];
  const mount = core.mountOption.bind(core);
  vi.spyOn(core, "mountOption").mockImplementation((el, option) => {
    started.push(idText(option));
    const end = mount(el, option);
    return () => {
      ended.push(idText(option));
      end();
    };
  });
  return { started, ended };
}

describe("the options sidebar", () => {
  test("is closed and inert as the dock starts, and opens from the options button with every category collapsed, the first of which takes the focus", async () => {
    const { el } = await startSidebar();
    const sidebar = sidebarIn(el);
    expect(isOpen(el)).toBe(false);
    expect(sidebar.hasAttribute("inert")).toBe(true);
    expect(optionsButton(el).getAttribute("aria-controls")).toBe(sidebar.id);

    await open(el);
    expect(isOpen(el)).toBe(true);
    expect(sidebar.hasAttribute("inert")).toBe(false);
    expect(optionsButton(el).getAttribute("aria-expanded")).toBe("true");
    expect(sidebar.getAttribute("role")).toBe("dialog");
    expect(sidebar.getAttribute("aria-labelledby")).toBe(find(sidebar, "h2").id);
    expect(find(sidebar, "h2").textContent).toBe("Board options");
    expect(expanded(el)).toEqual([]);
    expect(sidebar.querySelectorAll(".blockr-dock-sidebar-option")).toHaveLength(0);
    expect(document.activeElement).toBe(summaries(el)[0]);
  });

  test("lists the categories of the board options that the board holds in alphabetical order, those that a plugin class of another package requires among them", async () => {
    const { el } = await startSidebar({ options: { "blockr.test": { grain: { value: 5, version: 1 } } } });
    await open(el);
    expect(ownNames(el)).toEqual(["Board options", "Extra options", "Theme options", "View options"]);
  });

  test("shows how many board options each category holds, which a screen reader hears as a phrase", async () => {
    // The category of grain and texture holds no other board option.
    const { el, core } = await startSidebar({ options: { "blockr.test": { grain: { value: 5, version: 1 } } } });
    await open(el);
    expect(summary(el, "Extra options").textContent).toBe("Extra options1, 1 board option");
    // The header is blockr.ui's, whose button shows its chevron and says
    // whether the category is expanded.
    expect(shownIcon(summary(el, "Extra options"))).toEqual(ChevronRight);
    expect(summary(el, "Extra options").getAttribute("aria-expanded")).toBe("false");

    await act(() => core.commands.run(id("blockr.core", "set_option"), { id: TEXTURE, value: 2 }));
    await drawn();
    expect(summary(el, "Extra options").textContent).toBe("Extra options2, 2 board options");
  });

  test("resets a board option to its default with the Reset button by its UI, which hands the focus to the UI", async () => {
    const { el, core } = await startSidebar({ options: { "blockr.dock": { compact: { value: true, version: 1 } } } });
    await open(el);
    await expand(el, "Theme options", COMPACT, VIEW_TABS);
    await waitFor(() => {
      expect(resetOf(el, COMPACT)).not.toBeNull();
    });
    // The board holds the default of view_tabs.
    expect(resetOf(el, VIEW_TABS)).toBeNull();

    const reset = button(category(el, "Theme options"), "Reset Compact to its default");
    expect(reset.hasAttribute("data-rac")).toBe(true);
    expect(await tipOnFocus(reset)).toBe("Reset to the default");
    click(reset);
    await waitFor(() => {
      expect(core.store.board().options["blockr.dock"]?.compact).toBe(false);
    });
    await drawn();
    expect(resetOf(el, COMPACT)).toBeNull();
    expect(document.activeElement).toBe(fieldOf(el, COMPACT));
  });

  test("expands every category from its header, and collapses them all once every one is expanded", async () => {
    const { el } = await startSidebar();
    await open(el);
    const toggle = find(sidebarIn(el), ".blockr-dock-sidebar-expand");
    expect(toggle.hasAttribute("data-rac")).toBe(true);
    expect(toggle.textContent).toBe("Expand all");
    expect(toggle.getAttribute("aria-expanded")).toBe("false");

    await expand(el, "Theme options", COMPACT);
    expect(toggle.textContent).toBe("Expand all");
    click(toggle);
    await waitFor(() => {
      expect(expanded(el)).toEqual(names(el));
    });
    expect(toggle.textContent).toBe("Collapse all");
    expect(toggle.getAttribute("aria-expanded")).toBe("true");

    click(toggle);
    await waitFor(() => {
      expect(expanded(el)).toEqual([]);
    });
    expect(toggle.textContent).toBe("Expand all");
  });

  test("expands a category in place, where core mounts the UI of each of its board options, in the alphabetical order of their labels", async () => {
    const { el, core } = await startSidebar({ options: { "blockr.test": { grain: { value: 5, version: 1 }, texture: { value: 2, version: 1 } } } });
    const mounts = countMounts(core);
    await open(el);

    await expand(el, "Extra options", GRAIN, TEXTURE);
    expect(expanded(el)).toEqual(["Extra options"]);
    expect(optionsIn(el, "Extra options")).toEqual(["grain of blockr.test", "texture of blockr.test"]);
    expect(mounts.started).toEqual(["grain of blockr.test", "texture of blockr.test"]);

    typeInto(inputOf(el, TEXTURE), "3");
    await waitFor(() => {
      expect(core.store.board().options["blockr.test"]?.texture).toBe(3);
    });
  });

  test("expands several categories at once, and ends the mounts of a category as it collapses", async () => {
    const { el, core } = await startSidebar({ options: { "blockr.test": { grain: { value: 5, version: 1 }, texture: { value: 2, version: 1 } } } });
    const mounts = countMounts(core);
    await open(el);

    await expand(el, "Extra options", GRAIN, TEXTURE);
    await expand(el, "View options", ZOOM);
    expect(expanded(el)).toEqual(["Extra options", "View options"]);

    click(summary(el, "Extra options"));
    await waitFor(() => {
      expect(mounts.ended).toEqual(["grain of blockr.test", "texture of blockr.test"]);
    });
    expect(expanded(el)).toEqual(["View options"]);
    expect(optionsIn(el, "Extra options")).toEqual([]);
    expect(fieldOf(el, ZOOM)).not.toBeNull();
  });

  test("keeps the UIs of a category until its panel has folded shut", async () => {
    const { el, core } = await startSidebar({ options: { "blockr.test": { texture: { value: 2, version: 1 } } } });
    const mounts = countMounts(core);
    await open(el);
    await expand(el, "Extra options", TEXTURE);
    // The transition of the panel's height, which ends as the test says.
    const panel = find(category(el, "Extra options"), ".blockr-dock-sidebar-panel");
    const folded = Promise.withResolvers<undefined>();
    vi.spyOn(panel, "getAnimations").mockReturnValue([{ transitionProperty: "height", finished: folded.promise } as unknown as Animation]);

    click(summary(el, "Extra options"));
    await drawn();
    expect(expanded(el)).toEqual([]);
    expect(optionsIn(el, "Extra options")).toEqual(["texture of blockr.test"]);
    expect(mounts.ended).toEqual([]);

    folded.resolve(undefined);
    await waitFor(() => {
      expect(mounts.ended).toEqual(["texture of blockr.test"]);
    });
    expect(optionsIn(el, "Extra options")).toEqual([]);
  });

  test("keeps its categories expanded as it closes and opens again, unpinned", async () => {
    const { el } = await startSidebar();
    await open(el);
    click(button(sidebarIn(el), "Pin sidebar"));
    await expand(el, "View options", ZOOM);
    click(button(sidebarIn(el), "Close sidebar"));
    await drawn();

    await open(el);
    expect(expanded(el)).toEqual(["View options"]);
    expect(fieldOf(el, ZOOM)).not.toBeNull();
    expect(button(sidebarIn(el), "Pin sidebar").getAttribute("aria-pressed")).toBe("false");
  });

  test("closes on Escape, on its close button and on a press outside it, and gives the focus back to the options button", async () => {
    const { el } = await startSidebar();

    await open(el);
    expect(pressFocused("Escape")).toBe(true);
    await drawn();
    expect(isOpen(el)).toBe(false);
    expect(sidebarIn(el).hasAttribute("inert")).toBe(true);
    expect(optionsButton(el).getAttribute("aria-expanded")).toBe("false");
    expect(document.activeElement).toBe(optionsButton(el));

    await open(el);
    const close = button(sidebarIn(el), "Close sidebar");
    expect(close.hasAttribute("data-rac")).toBe(true);
    expect(await tipOnFocus(close)).toBe("Close");
    click(close);
    await drawn();
    expect(isOpen(el)).toBe(false);
    expect(document.activeElement).toBe(optionsButton(el));

    await open(el);
    act(() => {
      find(el, ".blockr-dock").dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
    });
    await drawn();
    expect(isOpen(el)).toBe(false);
  });

  test("leaves Escape to a UI in it that takes the key, as a field that reverts what the user typed", async () => {
    const { el, core } = await startSidebar();
    await open(el);
    await expand(el, "View options", ZOOM);
    const field = fieldOf(el, ZOOM);
    if (!(field instanceof HTMLInputElement)) throw new Error("No field.");

    act(() => {
      field.focus();
    });
    field.value = "7";
    expect(pressFocused("Escape")).toBe(true);
    await drawn();
    expect(field.value).toBe("2");
    expect(isOpen(el)).toBe(true);

    typeInto(field, "3");
    await waitFor(() => {
      expect(core.store.board().options["blockr.test"]?.zoom).toBe(3);
    });
    pressFocused("Escape");
    await drawn();
    expect(isOpen(el)).toBe(false);
  });

  test("stays open as the user picks from the list of a select in a board option's UI, which React Aria draws outside it, and closes on a press on the dock", async () => {
    const { el, core } = await startSidebar({ overlays: true });
    await open(el);
    await expand(el, "Overlay options", SHADE);
    const field = shadeField(el);

    act(() => {
      field.click();
    });
    await drawn();
    const list = listFromField(field);
    if (list === null) throw new Error("The select's list did not open.");
    expect(sidebarIn(el).contains(list)).toBe(false);
    const deep = optionFromLabel(field, "Deep");
    act(() => {
      deep.dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
    });
    act(() => {
      deep.click();
    });
    await waitFor(() => {
      expect(core.store.board().options["blockr.test"]?.shade).toBe("deep");
    });
    expect(isOpen(el)).toBe(true);

    // A press outside the sidebar and outside its overlays closes it, as it
    // closes the list.
    act(() => {
      field.focus();
    });
    pressFocused("ArrowDown");
    await drawn();
    expect(listFromField(field)).not.toBeNull();
    act(() => {
      find(el, ".blockr-dock").dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
    });
    await drawn();
    expect(isOpen(el)).toBe(false);
  });

  test("leaves Escape to the list of a select in a board option's UI, which closes before the sidebar", async () => {
    const { el } = await startSidebar({ overlays: true });
    await open(el);
    await expand(el, "Overlay options", SHADE);
    const field = shadeField(el);

    act(() => {
      field.focus();
    });
    pressFocused("ArrowDown");
    await drawn();
    expect(listFromField(field)).not.toBeNull();
    pressFocused("Escape");
    await drawn();
    expect(listFromField(field)).toBeNull();
    expect(isOpen(el)).toBe(true);

    pressFocused("Escape");
    await drawn();
    expect(isOpen(el)).toBe(false);
  });

  test("stays open on a press on what a menu in a board option's UI lays over the page, which closes the menu, and on Escape in the menu", async () => {
    const { el, core } = await startSidebar({ overlays: true });
    await open(el);
    click(summary(el, "Overlay options"));
    const trigger = await waitFor(() => button(sidebarIn(el), "Layout"));

    act(() => {
      trigger.click();
    });
    await drawn();
    const menu = openMenu("Layouts");
    expect(sidebarIn(el).contains(menu)).toBe(false);
    const underlay = find(document, '[data-testid="underlay"]');
    expect(el.contains(underlay)).toBe(false);
    act(() => {
      underlay.dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
    });
    act(() => {
      underlay.dispatchEvent(new MouseEvent("click", { bubbles: true, detail: 1 }));
    });
    await drawn();
    expect(() => openMenu("Layouts")).toThrow();
    expect(isOpen(el)).toBe(true);

    act(() => {
      trigger.click();
    });
    await drawn();
    openMenu("Layouts");
    pressFocused("Escape");
    await drawn();
    expect(() => openMenu("Layouts")).toThrow();
    expect(isOpen(el)).toBe(true);

    act(() => {
      trigger.click();
    });
    await drawn();
    const item = menuItem(openMenu("Layouts"), "List");
    act(() => {
      item.dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
    });
    act(() => {
      item.click();
    });
    await waitFor(() => {
      expect(core.store.board().options["blockr.test"]?.layout).toBe("list");
    });
    expect(isOpen(el)).toBe(true);
  });

  test("stays open on a press on the options button, which toggles it, and on a toast or a tooltip, which lie over it", async () => {
    const { el, core } = await startSidebar();
    await open(el);
    act(() => {
      optionsButton(el).dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
    });
    await drawn();
    expect(isOpen(el)).toBe(true);
    act(() => {
      optionsButton(el).dispatchEvent(new MouseEvent("click", { bubbles: true, detail: 1 }));
    });
    await drawn();
    expect(isOpen(el)).toBe(false);

    await open(el);
    act(() => {
      core.notifications.notify(VIEWER, { severity: "message", code: "zoomed", message: "Zoomed in." });
    });
    await drawn();
    // The toasts are blockr.ui's, at the end of the page's body.
    act(() => {
      find(document, ".blockr-dock-toasts [data-severity]").dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
    });
    await drawn();
    expect(isOpen(el)).toBe(true);

    expect(await tipOnFocus(button(sidebarIn(el), "Pin sidebar"))).toBe("Pin");
    act(() => {
      find(document, '[role="tooltip"]').dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
    });
    await drawn();
    expect(isOpen(el)).toBe(true);
  });

  test("stays open while pinned, on Escape and on a press outside it, while the bar and the dock make room for it, until its close button closes it", async () => {
    const { el } = await startSidebar();
    const bar = find(el, ".blockr-dock-bar");
    const root = find(el, ".blockr-dock");
    await open(el);
    expect(bar.hasAttribute("data-pushed")).toBe(false);

    // The pin is the ToggleButton of blockr.ui.
    const pin = button(sidebarIn(el), "Pin sidebar");
    expect(pin.hasAttribute("data-rac")).toBe(true);
    expect(pin.getAttribute("aria-pressed")).toBe("false");
    expect(shownIcon(pin)).toEqual(Pin);
    click(pin);
    await drawn();
    expect(pin.getAttribute("aria-pressed")).toBe("true");
    expect(bar.hasAttribute("data-pushed")).toBe(true);
    expect(root.hasAttribute("data-pushed")).toBe(true);

    act(() => {
      summary(el, "Board options").focus();
    });
    expect(pressFocused("Escape")).toBe(false);
    act(() => {
      root.dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
    });
    await drawn();
    expect(isOpen(el)).toBe(true);

    expect(shownIcon(button(sidebarIn(el), "Close sidebar"))).toEqual(X);
    click(button(sidebarIn(el), "Close sidebar"));
    await drawn();
    expect(isOpen(el)).toBe(false);
    expect(bar.hasAttribute("data-pushed")).toBe(false);
    expect(root.hasAttribute("data-pushed")).toBe(false);
  });

  test("keeps the focus inside it on Tab and Shift+Tab, pinned or not", async () => {
    const { el } = await startSidebar();
    await open(el);
    const first = button(sidebarIn(el), "Expand all");
    const last = summaries(el).at(-1);
    if (last === undefined) throw new Error("The sidebar lists no category.");

    act(() => {
      last.focus();
    });
    expect(pressFocused("Tab")).toBe(true);
    expect(document.activeElement).toBe(first);
    expect(pressFocused("Tab", { shiftKey: true })).toBe(true);
    expect(document.activeElement).toBe(last);

    click(button(sidebarIn(el), "Pin sidebar"));
    await drawn();
    act(() => {
      summary(el, "Board options").focus();
    });
    expect(pressFocused("Tab")).toBe(false);
    act(() => {
      first.focus();
    });
    expect(pressFocused("Tab", { shiftKey: true })).toBe(true);
    expect(document.activeElement).toBe(last);
  });

  test("shows a board option that comes onto the board later", async () => {
    const { el, core } = await startSidebar();
    await open(el);
    // Nothing puts grain on the board.
    expect(ownNames(el)).toEqual(["Board options", "Theme options", "View options"]);

    await act(() => core.commands.run(id("blockr.core", "set_option"), { id: GRAIN, value: 5 }));
    await drawn();
    expect(ownNames(el)).toEqual(["Board options", "Extra options", "Theme options", "View options"]);
  });

  test("drops a category whose board options leave the board, though the user expanded it", async () => {
    // The UI of grain asks for its default once grain leaves the board, and
    // the default fails, which core logs, so that grain stays off the board.
    const taken = expectedErrors(/The default of the board option "grain of blockr.test"/);
    const { el, core } = await startSidebar({ options: { "blockr.test": { grain: { value: 5, version: 1 } } } });
    await open(el);
    await expand(el, "Extra options", GRAIN);

    act(() => {
      core.store.apply({ options: { unset: [GRAIN] } });
    });
    await waitFor(() => {
      expect(names(el)).not.toContain("Extra options");
    });
    expect(core.store.board().options["blockr.test"]?.grain).toBeUndefined();
    expect(taken).toHaveLength(1);
  });

  test("shows the board options on a locked board too, where a change goes onto the board", async () => {
    const { el, core } = await startSidebar({ locked: true });
    await open(el);
    expect(ownNames(el)).toEqual(["Board options", "Theme options", "View options"]);

    await expand(el, "View options", ZOOM);
    typeInto(inputOf(el, ZOOM), "4");
    await waitFor(() => {
      expect(core.store.board().options["blockr.test"]?.zoom).toBe(4);
    });
  });
});

