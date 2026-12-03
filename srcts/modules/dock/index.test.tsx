// The dock's frontend on blockr.core's CoreApi for tests, which starts core
// as the page of an app that runs the dock would, with R played from the
// fixtures of core's wire protocol, so that the tests need neither R nor a
// browser (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#testing).

import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import type { CoreApi, JsonBoard, PluginModule } from "@blockr/core";
import { idText } from "@blockr/core/ids";
import { HELLO, id, stubCore } from "@blockr/core/stubs";
import { themeVariables } from "@blockr/ui/build";
import { CirclePlus, Lock, Plus } from "@blockr/ui/icons";
import { expectedErrors, pointTo, shownIcon } from "@blockr/ui/stubs";
import { themeLightSpaced } from "dockview-react";
import { act } from "react";
import { describe, expect, onTestFinished, test, vi } from "vitest";
import { defaultState } from "../../state/index.ts";
import type { DockState, Grid, Panel } from "../../state/index.ts";
import * as dock from "./index.tsx";
import { DOCK, click, drawn, hello, modules, offered, pressFocused, startDock, typeInto, waitFor } from "./testing.ts";
import { SHOWN_FOR } from "./toasts.tsx";
// The fixture of a board that R writes for a dock app script is a file of the
// R package, which R's suite checks too.
// eslint-disable-next-line no-restricted-imports
import dockFixture from "../../../inst/board/fixtures/dock.json" with { type: "json" };

describe("the dock's frontend", () => {
  test("is the frontend of the dock plugin's class", async () => {
    const { core, stop } = await startDock();

    const cls = core.plugins.pluginClass(DOCK);
    expect(cls.frontend).toBe(dock.default.frontend);
    stop();
  });

  test("gives a board that opens without their values the defaults of the board options that its class requires", async () => {
    const { core, settled, stop } = await startDock(document.createElement("div"));
    await settled();

    // The fixture's board holds a value for none of the dock's board options.
    expect(core.store.board().options).toMatchObject({ "blockr.dock": { compact: false, view_tabs: false, sync_rails: true } });
    stop();
  });

  test("takes those defaults from the blockr options of their names, which R holds", async () => {
    const blockrOptions = { compact: "TRUE", view_tabs: true, sync_rails: "F" };
    const { core, settled, stop } = await startDock(document.createElement("div"), blockrOptions);
    await settled();

    expect(core.store.board().options).toMatchObject({ "blockr.dock": { compact: true, view_tabs: true, sync_rails: false } });
    stop();
  });

  test("keeps the values that the board holds, which no default replaces", async () => {
    const el = document.createElement("div");
    const { core, settled, stop } = await startDock(el);
    await settled();

    await act(() => core.commands.run(id("blockr.core", "set_option"), { id: id("blockr.dock", "sync_rails"), value: false }));
    await act(() => core.commands.run(id("blockr.core", "set_option"), { id: id("blockr.dock", "compact"), value: true }));
    await settled();

    expect(core.store.board().options).toMatchObject({ "blockr.dock": { compact: true, view_tabs: false, sync_rails: false } });
    stop();
  });

  test("draws the active view with dockview, in the page's element, on dockview's light-spaced theme", async () => {
    const el = document.createElement("div");
    const { settled, stop } = await startDock(el);
    await settled();

    const shell = el.querySelector(".blockr-dock .dv-shell");
    expect(shell?.classList).toContain("dockview-theme-light-spaced");
    // The rail on the left edge comes first.
    expect(tabs(el)).toEqual(["Edit board", "Iris", "Head", "Merge", "Wide sepals", "Bind", "Scatter"]);
    expect(el.querySelectorAll(".blockr-dock-panel[data-block]")).not.toHaveLength(0);
    stop();
  });

  test("keeps dockview's light-spaced theme while dark_mode is dark, as the stylesheet's bridge follows the mode", async () => {
    const el = document.createElement("div");
    const { core, settled, stop } = await startDock(el);
    await settled();

    await act(() => core.commands.run(id("blockr.core", "set_option"), { id: id("blockr.core", "dark_mode"), value: "dark" }));
    await settled();
    expect(el.querySelector(".blockr-dock .dv-shell")?.classList).toContain("dockview-theme-light-spaced");
    expect(document.documentElement.getAttribute("data-bk-mode")).toBe("dark");
    stop();
  });

  test("removes what it drew in its cleanup", async () => {
    const s = await startDock();
    const el = document.createElement("div");
    const cleanup = await act(() => dock.default.frontend.render({
      el,
      core: s.core,
      plugin: DOCK,
      signal: new AbortController().signal,
      args: {},
    }));
    expect(el.querySelector(".blockr-dock")).not.toBeNull();

    act(() => {
      cleanup?.();
    });
    expect(el.childElementCount).toBe(0);
    s.stop();
  });

  test("draws nothing where its signal aborts while it reads the blockr options", async () => {
    const s = await startDock();
    const el = document.createElement("div");
    const controller = new AbortController();
    const rendering = dock.default.frontend.render({ el, core: s.core, plugin: DOCK, signal: controller.signal, args: {} });
    controller.abort();

    expect(await rendering).toBeUndefined();
    expect(el.childElementCount).toBe(0);
    s.stop();
  });

  test("fails to draw, naming the value, where R holds a blockr option that the dock does not take", async () => {
    // Core logs that the frontend failed.
    const taken = expectedErrors(/failed in render\(\)/);
    const el = document.createElement("div");
    const { settled, stop } = await startDock(el, { narrow_breakpoint: "wide" });
    await settled();

    expect(el.textContent).toContain('The blockr option narrow_breakpoint is "wide"');
    expect(el.querySelector(".blockr-dock")).toBeNull();
    stop();
    expect(taken).toHaveLength(1);
  });

  test("shows no close button on a tab under the board lock", async () => {
    const el = document.createElement("div");
    const { settled, stop } = await stubCore({ hello: { ...hello, lock: { board: true, load: false } }, modules, offered, el });
    await settled();

    expect(tabs(el)).not.toHaveLength(0);
    expect(el.querySelectorAll(".dv-default-tab-action")).toHaveLength(0);
    stop();
  });

  test("shows a close button on each tab of a board without the board lock", async () => {
    const el = document.createElement("div");
    const { settled, stop } = await startDock(el);
    await settled();

    expect(el.querySelectorAll(".dv-default-tab-action")).toHaveLength(tabs(el).length);
    stop();
  });

  test("draws the page again as another board opens", async () => {
    const el = document.createElement("div");
    const s = await startDock(el);
    await s.settled();
    const before = el.querySelector(".blockr-dock");

    await act(() => s.core.store.open(JSON.stringify(HELLO.board)));
    await s.settled();

    const after = el.querySelector(".blockr-dock");
    expect(after).not.toBeNull();
    expect(after).not.toBe(before);
    expect(before?.isConnected).toBe(false);
    s.stop();
  });
});

// The titles of the tabs that the dock draws in the element, in the order of
// the page.
function tabs(el: HTMLElement): string[] {
  return [...el.querySelectorAll(".dv-tab")].map((tab) => tab.textContent.trim());
}

// A board with two blocks, a stack, and the dock's state at version 1, given.
function boardWith(dockState: DockState): JsonBoard {
  return {
    format: 1,
    packages: { "blockr.core": "0.2.0", "blockr.dock": "0.2.1" },
    board: {
      id: "curious_otter",
      name: "Curious otter",
      blocks: {
        a: {
          registry_id: { package: "blockr.core", id: "dataset_block" },
          version: 1,
          state: { dataset: "iris", package: "datasets" },
          name: "Dataset",
          locked: null,
        },
        b: { registry_id: { package: "blockr.core", id: "head_block" }, version: 1, state: { n: 3, direction: "head" }, name: "Head", locked: null },
      },
      links: { ab: { from: "a", to: "b", input: "data" } },
      stacks: { s1: { name: "Input", blocks: ["a", "b"], color: "#ffcc88" } },
      options: {
        "blockr.dock": {
          compact: { value: false, version: 1 },
          view_tabs: { value: false, version: 1 },
          sync_rails: { value: true, version: 1 },
        },
      },
      plugins: { [DOCK.package]: { [DOCK.id]: { state: dockState, version: 1 } } },
    },
  };
}

// The dock's state with two views: the first shows the blocks side by side,
// with the panel of a plugin that the app does not run on a rail at its right
// edge, collapsed, and the second, which is active, shows `b` alone, whose
// card shows its output alone.
const twoViews: DockState = {
  views: {
    main: {
      name: "Main",
      folder: null,
      index: "a0",
      grid: {
        orientation: "horizontal",
        children: [
          {
            children: [
              { panels: [{ block: "a" }], active: { block: "a" } },
              { panels: [{ block: "b" }], active: { block: "b" } },
            ],
            sizes: [0.5, 0.5],
          },
        ],
        sizes: [1],
        rails: {
          right: {
            panels: [{ plugin: { package: "blockr.gone", id: "gone_plugin" } }],
            active: { plugin: { package: "blockr.gone", id: "gone_plugin" } },
            collapsed: true,
            size: 300,
          },
        },
      },
    },
    side: {
      name: "Side",
      folder: null,
      index: "a1",
      grid: { orientation: "horizontal", children: [{ panels: [{ block: "b" }], active: { block: "b" } }], sizes: [1] },
    },
  },
  folders: {},
  active: "side",
  visible: { b: ["outputs"] },
};

// The fixture in inst/board/fixtures/dock.json, without its description: the
// JSON board that R writes for a board that a dock app script builds.
// R's suite checks that blockr_ser() writes it as the file holds it
// (tests/testthat/helper-board-fixtures.R).
function rBoard(): JsonBoard {
  const { description, ...board } = dockFixture as unknown as JsonBoard & { description: string };
  expect(description).not.toBe("");
  return board;
}

describe("the dock plugin's state", () => {
  test("is what R writes for a board that an app script builds, which opens as R writes it", async () => {
    const board = rBoard();
    const { core, settled, stop } = await startDock(undefined, {}, board);
    await settled();

    expect(core.store.board().plugins[DOCK.package]?.[DOCK.id]).toEqual(board.board.plugins[DOCK.package]?.[DOCK.id]?.state);
    expect(core.store.jsonBoard().board.plugins[DOCK.package]?.[DOCK.id]?.version).toBe(1);
    stop();
  });

  test("is the class's default, which holds no view, on a board that holds none for the dock", async () => {
    const { core, settled, stop } = await startDock();
    await settled();

    expect(core.plugins.pluginClass(DOCK).state?.default).toEqual(defaultState);
    expect(core.store.board().plugins[DOCK.package]?.[DOCK.id]).toEqual(defaultState);
    stop();
  });

  test("is what a board holds at version 1, as the board opens", async () => {
    const { core, settled, stop } = await startDock(undefined, {}, boardWith(twoViews));
    await settled();

    expect(core.store.board().plugins[DOCK.package]?.[DOCK.id]).toEqual(twoViews);
    expect(core.store.jsonBoard().board.plugins[DOCK.package]?.[DOCK.id]?.version).toBe(1);
    stop();
  });

  test("loses a removed block's panel from every view and its entry in visible, which one undo takes back", async () => {
    const { core, settled, stop } = await startDock(undefined, {}, boardWith(twoViews));
    await settled();

    await act(() => core.commands.run(id("blockr.core", "remove_block"), { id: "b" }));
    expect(core.store.board().plugins[DOCK.package]?.[DOCK.id]).toMatchObject({
      views: {
        main: { grid: { children: [{ children: [{ panels: [{ block: "a" }] }], sizes: [1] }] } },
        side: { grid: { children: [], sizes: [] } },
      },
      visible: {},
    });

    act(() => {
      core.store.undo();
    });
    expect(core.store.board().plugins[DOCK.package]?.[DOCK.id]).toEqual(twoViews);
    stop();
  });

  test("gains an added block's panel in the active view, at the default place", async () => {
    const { core, settled, stop } = await startDock(undefined, {}, boardWith(twoViews));
    await settled();

    await act(() => core.commands.run(id("blockr.core", "add_block"), { registry_id: { package: "blockr.core", id: "head_block" }, id: "c" }));
    expect(core.store.board().plugins[DOCK.package]?.[DOCK.id]).toMatchObject({
      views: { side: { grid: { children: [{ panels: [{ block: "b" }, { block: "c" }], active: { block: "c" } }] } } },
    });
    stop();
  });

  test("makes the first view of the navigation active where core's command removes the active view", async () => {
    const { core, settled, stop } = await startDock(undefined, {}, boardWith(twoViews));
    await settled();

    const patches = [{ op: "remove", path: "/views/side" }];
    await act(() => core.commands.run(id("blockr.core", "set_plugin_state"), { plugin: { package: DOCK.package, id: DOCK.id }, patches }));
    expect(core.store.board().plugins[DOCK.package]?.[DOCK.id]).toMatchObject({ active: "main" });
    stop();
  });

  test("refuses a state that its schema refuses, as a share of 0", async () => {
    const { core, settled, stop } = await startDock(undefined, {}, boardWith(twoViews));
    await settled();

    const run = core.commands.run(id("blockr.core", "set_plugin_state"), {
      plugin: { package: DOCK.package, id: DOCK.id },
      patches: [{ op: "replace", path: "/views/main/grid/children/0/sizes", value: [0, 1] }],
    });
    await expect(run).rejects.toThrow();
    expect(core.store.board().plugins[DOCK.package]?.[DOCK.id]).toEqual(twoViews);
    stop();
  });
});

describe("the step on starting", () => {
  test("adds the view Page to a board that holds no view, with the plugins on its left rail, which undo does not take back", async () => {
    const { core, settled, stop } = await startDock(document.createElement("div"));
    await settled();

    const blocks = ["a", "b", "c", "d", "e", "f"].map((block) => ({ block }));
    expect(core.store.board().plugins[DOCK.package]?.[DOCK.id]).toEqual({
      views: {
        page: {
          name: "Page",
          folder: null,
          index: "a0",
          grid: {
            orientation: "horizontal",
            children: [{ panels: blocks, active: blocks[0] }],
            sizes: [1],
            rails: {
              left: {
                panels: [{ plugin: { package: "blockr.core", id: "edit_board_plugin" } }],
                active: { plugin: { package: "blockr.core", id: "edit_board_plugin" } },
                collapsed: false,
                size: 500,
              },
            },
          },
        },
      },
      folders: {},
      active: "page",
      visible: {},
    });
    expect(core.store.canUndo()).toBe(false);
    stop();
  });

  test("removes the panels of plugins that the app does not run, as one step that undo does not take back", async () => {
    const { core, settled, stop } = await startDock(document.createElement("div"), {}, boardWith(twoViews));
    await settled();

    const state = core.store.board().plugins[DOCK.package]?.[DOCK.id] as DockState;
    expect(state.views.main?.grid).toEqual({ ...twoViews.views.main?.grid, rails: undefined });
    expect(state.views.main?.grid.rails).toBeUndefined();
    expect(state.views.side).toEqual(twoViews.views.side);
    expect(core.store.canUndo()).toBe(false);
    stop();
  });

  test("makes active the view that the URL's query parameter view names", async () => {
    window.history.replaceState(null, "", "/?view=main");
    onTestFinished(() => {
      window.history.replaceState(null, "", "/");
    });
    const { core, settled, stop } = await startDock(document.createElement("div"), {}, boardWith(twoViews));
    await settled();

    expect(core.store.board().plugins[DOCK.package]?.[DOCK.id]).toMatchObject({ active: "main" });
    stop();
  });

  test("changes nothing for a URL that names no view", async () => {
    window.history.replaceState(null, "", "/?view=gone");
    onTestFinished(() => {
      window.history.replaceState(null, "", "/");
    });
    const { core, settled, stop } = await startDock(document.createElement("div"), {}, boardWith(twoViews));
    await settled();

    expect(core.store.board().plugins[DOCK.package]?.[DOCK.id]).toMatchObject({ active: "side" });
    stop();
  });
});

describe("the demand", () => {
  // A board whose view shows b in front of c, beside nothing else, while a
  // is upstream of b.
  const board: JsonBoard = {
    ...boardWith({
      views: {
        main: {
          name: "Main",
          folder: null,
          index: "a0",
          grid: { orientation: "horizontal", children: [{ panels: [{ block: "b" }, { block: "c" }], active: { block: "b" } }], sizes: [1] },
        },
      },
      folders: {},
      active: "main",
      visible: {},
    }),
  };
  const withC: JsonBoard = {
    ...board,
    board: {
      ...board.board,
      blocks: {
        ...board.board.blocks,
        c: {
          registry_id: { package: "blockr.core", id: "dataset_block" },
          version: 1,
          state: { dataset: "mtcars", package: "datasets" },
          name: "Cars",
          locked: null,
        },
      },
    },
  };

  // The blocks that core sent R to evaluate, in order.
  function evaluated(sent: readonly { readonly kind: string }[]): string[] {
    return sent.flatMap((request) => (request.kind === "evaluate" ? [(request as unknown as { block: string }).block] : []));
  }

  test("has the blocks whose cards are on screen evaluated, with what is upstream of them, and no other block", async () => {
    const { sent, settled, stop } = await startDock(document.createElement("div"), {}, withC);
    await settled();

    expect(evaluated(sent).sort()).toEqual(["a", "b"]);
    stop();
  });

  test("follows the panel that a tab group shows", async () => {
    const { core, sent, settled, stop } = await startDock(document.createElement("div"), {}, withC);
    await settled();

    await act(() => core.commands.run(id("blockr.dock", "activate_panel"), { view: "main", panel: { block: "c" } }));
    await settled();

    expect(evaluated(sent).sort()).toEqual(["a", "b", "c"]);
    stop();
  });
});

// Core's Edit board plugin, which the app of the fixture hello runs, and the
// notes plugin, of a class that a test gives core, each by the Id that core
// makes of its class.
const EDIT = id("blockr.core", "edit_board_plugin");
const NOTES = id("blockr.test", "notes_plugin");

// Their panels, as the dock's state names them: by a plain object of the
// package and the id of each one's class, as JSON holds it, not by core's Id.
const EDIT_PANEL: Panel = { plugin: { package: "blockr.core", id: "edit_board_plugin" } };
const NOTES_PANEL: Panel = { plugin: { package: "blockr.test", id: "notes_plugin" } };

// The class of the notes plugin, whose `ui` writes "Notes" in its element and
// keeps what each render() gets and how many of its cleanups ran.
function notesClass() {
  const renders: { readonly el: HTMLElement; readonly signal: AbortSignal }[] = [];
  let cleanups = 0;
  const ui: PluginModule = {
    render({ el, signal }) {
      renders.push({ el, signal });
      el.textContent = "Notes";
      return () => {
        cleanups += 1;
      };
    },
  };
  return { renders, cleanups: () => cleanups, module: { api: 1, default: { ui } } };
}

// Starts core with the dock's modules, where the app runs the notes plugin
// after core's plugins, on the board given, under the board lock where
// `locked` says so.
// R serves the module of the notes plugin's class, which the test gives by the
// package and the id of the class, and core registers the class as it opens
// the board.
async function startWithNotes(el: HTMLElement, board: JsonBoard, locked = false) {
  const notes = notesClass();
  const s = await stubCore({
    hello: {
      ...hello,
      board,
      plugins: [...hello.plugins, { package: NOTES.package, id: NOTES.id, name: "Notes", version: 1, module: "blockr.test/js/notes.js" }],
      ...(locked ? { lock: { board: true, load: false } } : {}),
    },
    modules,
    offered: { ...offered, [NOTES.package]: { [NOTES.id]: notes.module } },
    el,
  });
  await s.settled();
  return { ...s, notes };
}

// The dock's state with the view main alone, which is active, of the grid
// given, beside the view side where `side` gives its grid.
function dockStateWith(grid: Grid, side?: Grid): DockState {
  return {
    views: {
      main: { name: "Main", folder: null, index: "a0", grid },
      ...(side === undefined ? {} : { side: { name: "Side", folder: null, index: "a1", grid: side } }),
    },
    folders: {},
    active: "main",
    visible: {},
  };
}

// A grid of the tab groups given, side by side.
function gridWith(...groups: (readonly Panel[])[]): Grid {
  return {
    orientation: "horizontal",
    children: groups.map((panels) => ({ panels, active: panels[panels.length - 1] ?? { block: "a" } })),
    sizes: groups.map(() => 1 / groups.length),
  };
}

const EMPTY_GRID: Grid = { orientation: "horizontal", children: [], sizes: [] };

// A grid with a's panel in one tab group and the notes plugin's on the left
// rail, collapsed or open.
function notesOnRail(collapsed: boolean): Grid {
  return { ...gridWith([{ block: "a" }]), rails: { left: { panels: [NOTES_PANEL], active: NOTES_PANEL, collapsed, size: 260 } } };
}

// An element in the document, which the focus can reach, until the test ends.
function attached(): HTMLElement {
  const el = document.body.appendChild(document.createElement("div"));
  onTestFinished(() => {
    el.remove();
  });
  return el;
}

// The frame of a plugin's panel, which the dock draws in the element, and
// whose `data-plugin` names the plugin's class as core's messages name an id.
function panelFrame(el: HTMLElement, plugin: { readonly package: string; readonly id: string }): HTMLElement | null {
  return el.querySelector<HTMLElement>(`.blockr-dock-panel[data-plugin="${idText(plugin)}"]`);
}

describe("a plugin's panel", () => {
  test("holds the plugin's UI, which the dock mounts in the panel's frame with mountPlugin(), and its tab shows the plugin's name", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([EDIT_PANEL, NOTES_PANEL], [{ block: "a" }]))));

    expect(tabs(el)).toEqual(["Edit board", "Notes", "Dataset"]);
    expect(panelFrame(el, EDIT)?.querySelector('section[aria-label="Links"]')).not.toBeNull();
    expect(s.notes.renders).toHaveLength(1);
    expect(s.notes.renders[0]?.el).toBe(panelFrame(el, NOTES));
    expect(panelFrame(el, NOTES)?.textContent).toBe("Notes");
    s.stop();
  });

  test("stays mounted behind another tab, which dockview hides", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([EDIT_PANEL, NOTES_PANEL]))));

    await act(() => s.core.commands.run(id("blockr.dock", "activate_panel"), { view: "main", panel: EDIT_PANEL }));
    await s.settled();

    const frame = panelFrame(el, NOTES);
    expect(s.notes.renders).toHaveLength(1);
    expect(s.notes.cleanups()).toBe(0);
    expect(frame?.textContent).toBe("Notes");
    expect(frame?.closest<HTMLElement>(".dv-render-overlay")?.style.visibility).toBe("hidden");
    s.stop();
  });

  test("stays mounted on a collapsed rail, which dockview hides rather than squeezes", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(notesOnRail(true))));

    const frame = panelFrame(el, NOTES);
    expect(s.notes.renders).toHaveLength(1);
    expect(frame?.textContent).toBe("Notes");
    expect(frame?.closest<HTMLElement>(".dv-render-overlay")?.style.visibility).toBe("hidden");

    await act(() => s.core.commands.run(id("blockr.dock", "collapse_rail"), { view: "main", edge: "left", collapsed: false }));
    await s.settled();
    expect(s.notes.renders).toHaveLength(1);
    expect(s.notes.cleanups()).toBe(0);
    s.stop();
  });

  test("runs the cleanup of the plugin's UI once the panel goes, as its tab closes, as the view changes and as another board opens", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([EDIT_PANEL, NOTES_PANEL]), gridWith([{ block: "b" }]))));

    await act(() => s.core.commands.run(id("blockr.dock", "remove_panel"), { view: "main", panel: NOTES_PANEL }));
    await s.settled();
    expect(s.notes.cleanups()).toBe(1);
    expect(s.notes.renders[0]?.signal.aborted).toBe(true);
    expect(panelFrame(el, NOTES)).toBeNull();

    await act(() => s.core.commands.run(id("blockr.dock", "add_panel"), { view: "main", panel: NOTES_PANEL }));
    await s.settled();
    expect(s.notes.renders).toHaveLength(2);

    await act(() => s.core.commands.run(id("blockr.dock", "activate_view"), { view: "side" }));
    await s.settled();
    expect(s.notes.cleanups()).toBe(2);
    expect(panelFrame(el, EDIT)).toBeNull();

    await act(() => s.core.commands.run(id("blockr.dock", "activate_view"), { view: "main" }));
    await s.settled();
    expect(s.notes.renders).toHaveLength(3);

    await act(() => s.core.store.open(JSON.stringify(HELLO.board)));
    await s.settled();
    expect(s.notes.cleanups()).toBe(3);
    s.stop();
  });

  test("ends a UI that draws in a React root of its own, as the Edit board plugin's does, without an error, as its tab closes", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "a" }, EDIT_PANEL]))));
    const frame = panelFrame(el, EDIT);
    expect(frame?.querySelector('section[aria-label="Links"]')).not.toBeNull();

    // React reports an error of its commit as an error event of the window,
    // and logs what went wrong as an error.
    const reported: unknown[] = [];
    const report = (event: ErrorEvent) => {
      reported.push(event.error);
      event.preventDefault();
    };
    window.addEventListener("error", report);
    const logged = vi.spyOn(console, "error").mockImplementation(() => undefined);
    onTestFinished(() => {
      window.removeEventListener("error", report);
      logged.mockRestore();
    });
    await act(() => s.core.commands.run(id("blockr.dock", "remove_panel"), { view: "main", panel: EDIT_PANEL }));
    await s.settled();

    expect(panelFrame(el, EDIT)).toBeNull();
    expect(frame?.childElementCount).toBe(0);
    expect(reported).toEqual([]);
    expect(logged).not.toHaveBeenCalled();
    s.stop();
  });
});

// The tab that dockview draws for the panel of the name given.
function tabNamed(el: HTMLElement, name: string): HTMLElement {
  const tab = [...el.querySelectorAll<HTMLElement>(".dv-tab")].find(
    (each) => each.querySelector(".dv-default-tab-content")?.textContent === name,
  );
  if (tab === undefined) throw new Error(`No tab shows ${name}.`);
  return tab;
}

// The severity of the dot on the tab of the name given, or null for none.
function dotOn(el: HTMLElement, name: string): string | null {
  return tabNamed(el, name).querySelector(".blockr-dock-tab-frame")?.getAttribute("data-notified") ?? null;
}

// The lines of the tooltip that shows, which blockr.ui draws at the end of the
// page's body, or null where none shows.
function tooltipLines(): string[] | null {
  const tooltip = document.querySelector('[role="tooltip"]');
  return tooltip === null ? null : [...tooltip.querySelectorAll(".blockr-dock-tip-line")].map((line) => line.textContent);
}

// What the notes plugin raises about itself.
const lost = { severity: "error", code: "lost", message: "Lost the draft." } as const;
const slow = { severity: "warning", code: "slow", message: "Saving is slow." } as const;
const saved = { severity: "message", code: "saved", message: "Saved." } as const;

describe("the tab of a plugin's panel", () => {
  test("shows a dot while a warning or an error about the plugin holds, the error's while both hold, and none for a message", async () => {
    const el = document.createElement("div");
    // The tab group shows a's panel, with the notes plugin's behind it.
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([NOTES_PANEL, { block: "a" }]))));
    expect(dotOn(el, "Notes")).toBeNull();

    let withdrawLost: () => void = () => undefined;
    let withdrawSlow: () => void = () => undefined;
    act(() => {
      withdrawSlow = s.core.notifications.notify(NOTES, slow);
    });
    expect(dotOn(el, "Notes")).toBe("warning");
    act(() => {
      withdrawLost = s.core.notifications.notify(NOTES, lost);
    });
    expect(dotOn(el, "Notes")).toBe("error");
    act(() => {
      withdrawLost();
    });
    expect(dotOn(el, "Notes")).toBe("warning");
    act(() => {
      withdrawSlow();
      s.core.notifications.notify(NOTES, saved);
    });
    expect(dotOn(el, "Notes")).toBeNull();
    // A block's tab shows none, nor does another plugin's.
    act(() => {
      s.core.notifications.notify(EDIT, { ...lost, about: { block: "a" } });
    });
    expect(el.querySelectorAll(".blockr-dock-tab-frame[data-notified]")).toHaveLength(0);
    s.stop();
  });

  test("shows the dot on the tab of a collapsed rail, which shows its tabs alone", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(notesOnRail(true))));

    act(() => {
      s.core.notifications.notify(NOTES, lost);
    });
    expect(dotOn(el, "Notes")).toBe("error");
    expect(toasts(el)).toEqual([]);
    s.stop();
  });

  test("holds their messages, the errors first, in its tooltip, as the keyboard's focus moves onto it or the pointer rests on it, and as its description", async () => {
    const el = attached();
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "a" }, NOTES_PANEL]))));
    const tab = tabNamed(el, "Notes");
    expect(tab.hasAttribute("aria-description")).toBe(false);

    let withdraw: () => void = () => undefined;
    act(() => {
      s.core.notifications.notify(NOTES, slow);
      withdraw = s.core.notifications.notify(NOTES, { ...lost, message: "Lost the draft:\n- intro" });
    });
    expect(tab.getAttribute("aria-description")).toBe("Lost the draft:\n- intro\nSaving is slow.");

    // The dock hears these events on dockview's element, outside React, so
    // React draws what they change at a time of its own, after the event.
    act(() => {
      tab.focus();
    });
    await waitFor(() => {
      expect(tooltipLines()).toEqual(["Lost the draft:", "- intro", "Saving is slow."]);
    });
    act(() => {
      tab.blur();
    });
    await waitFor(() => {
      expect(tooltipLines()).toBeNull();
    });

    act(() => {
      tab.dispatchEvent(new PointerEvent("pointerenter", { pointerType: "mouse" }));
    });
    await waitFor(() => {
      expect(tooltipLines()).toEqual(["Lost the draft:", "- intro", "Saving is slow."]);
    });
    act(() => {
      tab.dispatchEvent(new PointerEvent("pointerleave", { pointerType: "mouse" }));
    });
    await waitFor(() => {
      expect(tooltipLines()).toBeNull();
    });

    act(() => {
      withdraw();
    });
    expect(tab.getAttribute("aria-description")).toBe("Saving is slow.");
    s.stop();
  });

  test("has no tooltip while no warning or error about the plugin holds", async () => {
    const el = attached();
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "a" }, NOTES_PANEL]))));
    act(() => {
      s.core.notifications.notify(NOTES, saved);
    });

    act(() => {
      tabNamed(el, "Notes").focus();
    });
    await drawn();
    expect(tooltipLines()).toBeNull();
    expect(tabNamed(el, "Notes").hasAttribute("aria-description")).toBe(false);
    s.stop();
  });
});




// The panel picker that is open, which blockr.ui draws in a portal at the
// end of the page's body.
function picker(): HTMLElement | null {
  return document.querySelector<HTMLElement>(".blockr-dock-picker");
}

// The entries that the picker lists, each by its name, with the name of the
// block's class where it has one.
function entries(): string[][] {
  return [...document.querySelectorAll(".blockr-dock-picker-row")].map((item) =>
    [...item.querySelectorAll(".blockr-dock-picker-label, .blockr-dock-picker-detail")].map((part) => part.textContent),
  );
}

// The entry of the picker of the name given.
function entry(name: string): Element | undefined {
  return [...document.querySelectorAll(".blockr-dock-picker-row")].find(
    (item) => item.querySelector(".blockr-dock-picker-label")?.textContent === name,
  );
}

// The picker's search field.
function searchField(): HTMLInputElement | null {
  return document.querySelector<HTMLInputElement>(".blockr-dock-picker input");
}

// Opens the picker as the keyboard does, by a click without a pointer, as on
// Enter on the button, and waits for the search to take the focus, which React
// Aria moves after a frame.
// On happy-dom, `document instanceof window.Document` is false, so that React
// Aria finds the focus within no element, and the picker takes the focus from
// its search where the pointer opens it.
// A browser leaves the focus in the search either way.
async function openByKeyboard(button: HTMLElement | null): Promise<HTMLInputElement> {
  if (button === null) throw new Error("No button opens the picker.");
  act(() => {
    button.focus();
  });
  act(() => {
    button.click();
  });
  return await waitFor(() => {
    const search = searchField();
    if (search === null || document.activeElement !== search) throw new Error("The search has not taken the focus.");
    return search;
  });
}

// The view main's grid in the dock's state.
function mainGrid(core: CoreApi): Grid | undefined {
  return (core.store.board().plugins[DOCK.package]?.[DOCK.id] as DockState).views.main?.grid;
}

describe("the panel picker", () => {
  test('opens from a "+" in the header of each tab group, and from none on a rail', async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith({ ...notesOnRail(false), ...gridWith([{ block: "a" }], [{ block: "b" }]) })));

    const buttons = [...el.querySelectorAll(".blockr-dock-add")];
    expect(buttons).toHaveLength(2);
    expect(buttons.map((button) => button.getAttribute("aria-label"))).toEqual(["Add panel", "Add panel"]);
    // The buttons are blockr.ui's, React Aria's, and each shows a plus.
    expect(buttons.every((button) => button.hasAttribute("data-rac"))).toBe(true);
    expect(buttons.map((button) => shownIcon(button))).toEqual([Plus, Plus]);
    expect(el.querySelector(".dv-groupview-edge .blockr-dock-add")).toBeNull();
    expect(picker()).toBeNull();

    click(buttons[0]);
    await drawn();
    expect(buttons[0]?.getAttribute("aria-expanded")).toBe("true");
    expect(buttons[1]?.getAttribute("aria-expanded")).toBe("false");
    const shown = picker();
    // The picker is a dialog at the end of the page's body, outside the
    // browser's top layer, which its caption names.
    expect(el.contains(shown)).toBe(false);
    expect(shown?.hasAttribute("popover")).toBe(false);
    expect(shown?.getAttribute("role")).toBe("dialog");
    expect(document.getElementById(shown?.getAttribute("aria-labelledby") ?? "")?.textContent).toBe("Show in this view");
    expect(shown?.querySelector("[role='menu']")?.getAttribute("aria-label")).toBe("Panels");
    s.stop();
  });

  test("lists the blocks that the active view does not show, by name with their class, then under Plugins each plugin with a ui that it does not show", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "b" }]))));

    click(el.querySelector(".blockr-dock-add"));
    await drawn();

    // Core's file storage plugin, whose class has no ui, has no panel.
    expect(entries()).toEqual([["Dataset", "dataset block"], ["Edit board"], ["Notes"]]);
    expect(entry("Dataset")?.getAttribute("aria-label")).toBe("Dataset, dataset block");
    const groups = [...document.querySelectorAll(".blockr-dock-picker [role='menu'] [role='group']")];
    expect(groups).toHaveLength(2);
    const heading = document.getElementById(groups[1]?.getAttribute("aria-labelledby") ?? "");
    expect(heading?.textContent).toBe("Plugins");
    expect([...(groups[1]?.querySelectorAll(".blockr-dock-picker-label") ?? [])].map((item) => item.textContent)).toEqual(["Edit board", "Notes"]);
    expect(searchField()).not.toBeNull();
    s.stop();
  });

  test('adds a pick from the "+" of a tab group as a new tab of that group, which the group shows', async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "b" }], [NOTES_PANEL]))));

    click(el.querySelectorAll(".blockr-dock-add")[0]);
    await drawn();
    click(entry("Edit board"));
    await s.settled();

    expect(mainGrid(s.core)?.children).toEqual([
      { panels: [{ block: "b" }, EDIT_PANEL], active: EDIT_PANEL },
      { panels: [NOTES_PANEL], active: NOTES_PANEL },
    ]);
    expect(panelFrame(el, EDIT)?.querySelector('section[aria-label="Links"]')).not.toBeNull();
    expect(picker()).toBeNull();
    s.stop();
  });

  test("leaves it to core to say why the board refuses a pick", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "a" }], [{ block: "b" }]))));

    // The picker opens from the "+" of a's tab group.
    // A command then takes a's panel out of the view, and the picker stays
    // open.
    // So the pick goes near a panel that the view no longer shows, and the
    // board refuses it.
    click(el.querySelectorAll(".blockr-dock-add")[0]);
    await drawn();
    await act(() => s.core.commands.run(id("blockr.dock", "remove_panel"), { view: "main", panel: { block: "a" } }));
    await s.settled();
    await drawn();
    click(entry("Notes"));
    await s.settled();

    expect(mainGrid(s.core)?.children).toEqual([{ panels: [{ block: "b" }], active: { block: "b" } }]);
    expect(s.core.notifications.get()).toMatchObject([{ severity: "error", source: { kind: "core", code: "board_edit_failed" } }]);
    expect(toasts(el)).toEqual([["error", "Board", expect.stringContaining("which near names")]]);
    s.stop();
  });

  test("says why where the active view shows every block and plugin already", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "a" }, { block: "b" }, EDIT_PANEL, NOTES_PANEL]))));

    click(el.querySelector(".blockr-dock-add"));
    await drawn();

    expect(picker()?.querySelector("[role='menu']")).toBeNull();
    expect(searchField()).toBeNull();
    expect(picker()?.querySelector(".blockr-dock-picker-note")?.textContent).toBe(
      "All blocks and plugins are already in this view. Add a new block to the board first.",
    );
    // The picker holds the focus, where Escape closes it.
    expect(document.activeElement).toBe(picker());
    pressFocused("Escape");
    await drawn();
    expect(picker()).toBeNull();
    s.stop();
  });

  test("filters its entries by every word typed into the search field, which has the focus as it opens, and Enter picks the first", async () => {
    const el = attached();
    const s = await startWithNotes(el, boardWith(dockStateWith(EMPTY_GRID)));

    // The search has the focus once the picker has opened.
    const search = await openByKeyboard(el.querySelector(".blockr-dock-empty-add"));
    expect(entries()).toHaveLength(4);

    // The search finds an entry by its name, its block class or its id, a
    // plugin's by the id of its class and the package, and by every word
    // typed.
    typeInto(search, "set");
    await drawn();
    expect(entries()).toEqual([["Dataset", "dataset block"]]);
    typeInto(search, "tail");
    await drawn();
    expect(entries()).toEqual([["Head", "head/tail block"]]);
    typeInto(search, "notes_plugin blockr.test");
    await drawn();
    expect(entries()).toEqual([["Notes"]]);
    typeInto(search, "BLOCK head");
    await drawn();
    expect(entries()).toEqual([["Head", "head/tail block"]]);

    typeInto(search, "zzz");
    await drawn();
    expect(entries()).toEqual([]);
    expect(picker()?.querySelector(".blockr-dock-picker-note")?.textContent).toBe("No panel matches.");

    typeInto(search, "hea");
    await drawn();
    pressFocused("Enter");
    await s.settled();
    expect(mainGrid(s.core)?.children).toEqual([{ panels: [{ block: "b" }], active: { block: "b" } }]);
    expect(picker()).toBeNull();
    s.stop();
  });

  test("keeps the focus in its search, where the arrows move the active entry round the list and Enter picks it", async () => {
    const el = attached();
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "b" }]))));

    const search = await openByKeyboard(el.querySelector(".blockr-dock-add"));

    // The entry that the search names as its active descendant.
    const active = () =>
      document.getElementById(search.getAttribute("aria-activedescendant") ?? "")?.querySelector(".blockr-dock-picker-label")
        ?.textContent;
    for (const [key, name] of [
      ["ArrowDown", "Dataset"],
      ["ArrowDown", "Edit board"],
      ["ArrowDown", "Notes"],
      ["ArrowDown", "Dataset"],
      ["ArrowUp", "Notes"],
    ] as const) {
      pressFocused(key);
      await drawn();
      expect(active()).toBe(name);
    }
    expect(document.activeElement).toBe(search);

    pressFocused("Enter");
    await s.settled();
    expect(mainGrid(s.core)?.children).toEqual([{ panels: [{ block: "b" }, NOTES_PANEL], active: NOTES_PANEL }]);
    s.stop();
  });

  test("clears its search on Escape, closes on a second, and gives the focus back to the button that opened it", async () => {
    const el = attached();
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "b" }]))));

    const button = el.querySelector<HTMLElement>(".blockr-dock-add");
    const search = await openByKeyboard(button);
    typeInto(search, "notes");
    await drawn();
    expect(entries()).toEqual([["Notes"]]);

    pressFocused("Escape");
    await drawn();
    expect(search.value).toBe("");
    expect(entries()).toHaveLength(3);

    pressFocused("Escape");
    await drawn();
    expect(picker()).toBeNull();
    await new Promise((resolve) => requestAnimationFrame(resolve));
    expect(document.activeElement).toBe(button);
    expect(button?.getAttribute("aria-expanded")).toBe("false");
    s.stop();
  });
});

describe("an empty view", () => {
  test("says to start by adding a panel, with a button that opens the panel picker, whose pick goes to the default place", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([NOTES_PANEL]))));
    expect(el.querySelector(".blockr-dock-empty")).toBeNull();

    await act(() => s.core.commands.run(id("blockr.dock", "remove_panel"), { view: "main", panel: NOTES_PANEL }));
    await s.settled();
    const prompt = el.querySelector(".blockr-dock-empty");
    expect(prompt?.querySelector("p")?.textContent).toBe("Start by adding a panel");
    expect(shownIcon(prompt)).toEqual(CirclePlus);

    click(prompt?.querySelector("button"));
    await drawn();
    expect(entries()).toEqual([["Dataset", "dataset block"], ["Head", "head/tail block"], ["Edit board"], ["Notes"]]);

    click(entry("Head"));
    await s.settled();
    expect(mainGrid(s.core)).toEqual({ orientation: "horizontal", children: [{ panels: [{ block: "b" }], active: { block: "b" } }], sizes: [1] });
    expect(el.querySelector(".blockr-dock-empty")).toBeNull();
    s.stop();
  });

  test('says it is empty under the board lock, where the dock draws no "+" and no picker', async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(EMPTY_GRID)), true);

    expect(el.querySelector(".blockr-dock-empty p")?.textContent).toBe("This view is empty");
    expect(shownIcon(el.querySelector(".blockr-dock-empty"))).toEqual(Lock);
    expect(el.querySelector(".blockr-dock-empty button")).toBeNull();
    expect(picker()).toBeNull();
    s.stop();

    const shown = document.createElement("div");
    const t = await startWithNotes(shown, boardWith(dockStateWith(gridWith([{ block: "a" }]))), true);
    expect(tabs(shown)).toEqual(["Dataset"]);
    expect(shown.querySelector(".blockr-dock-add")).toBeNull();
    expect(shown.querySelector(".blockr-dock-empty")).toBeNull();
    t.stop();
  });
});

// Whether dockview shows the frame of the block's panel or the plugin's,
// which it hides behind another tab and on a collapsed rail.
function showsFrame(el: HTMLElement, panel: Panel): boolean {
  const frame = el.querySelector<HTMLElement>(
    "block" in panel ? `.blockr-dock-panel[data-block="${panel.block}"]` : `.blockr-dock-panel[data-plugin="${idText(panel.plugin)}"]`,
  );
  return frame !== null && frame.closest<HTMLElement>(".dv-render-overlay")?.style.visibility !== "hidden";
}

describe("showing a block or a plugin", () => {
  test("brings forward the panel of a block that the active view holds, which takes focus, without an undo step", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "a" }, { block: "b" }]))));
    expect(showsFrame(el, { block: "a" })).toBe(false);

    await act(() => s.core.show({ block: "a" }));
    expect(mainGrid(s.core)?.children).toEqual([{ panels: [{ block: "a" }, { block: "b" }], active: { block: "a" } }]);
    await s.settled();
    expect(showsFrame(el, { block: "a" })).toBe(true);
    expect(s.core.focus.get()).toBe("a");
    expect(s.core.store.canUndo()).toBe(false);
    s.stop();
  });

  test("adds the panel of a plugin that the active view lacks at the default place, and switches no view", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "a" }]), gridWith([NOTES_PANEL]))));

    await act(() => s.core.show({ plugin: NOTES }));
    expect(mainGrid(s.core)?.children).toEqual([{ panels: [{ block: "a" }, NOTES_PANEL], active: NOTES_PANEL }]);
    expect((s.core.store.board().plugins[DOCK.package]?.[DOCK.id] as DockState).active).toBe("main");
    await s.settled();
    expect(showsFrame(el, NOTES_PANEL)).toBe(true);
    expect(s.notes.renders).toHaveLength(1);
    expect(s.core.store.canUndo()).toBe(false);
    s.stop();
  });

  test("opens a collapsed rail that holds the panel", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(notesOnRail(true))));
    expect(showsFrame(el, NOTES_PANEL)).toBe(false);

    await act(() => s.core.show({ plugin: NOTES }));
    expect(mainGrid(s.core)?.rails?.left?.collapsed).toBe(false);
    await s.settled();
    expect(showsFrame(el, NOTES_PANEL)).toBe(true);
    s.stop();
  });

  test("on a locked board, adds no panel, while the block still takes focus", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "a" }]))), true);

    await act(() => s.core.show({ block: "b" }));
    await act(() => s.core.show({ plugin: NOTES }));
    expect(mainGrid(s.core)).toEqual(gridWith([{ block: "a" }]));
    expect(s.core.focus.get()).toBe("b");
    expect(s.core.notifications.get()).toEqual([]);
    s.stop();
  });

  test("leaves the keyboard's focus where it is", async () => {
    const el = attached();
    const s = await startWithNotes(el, boardWith(dockStateWith({ ...notesOnRail(true), ...gridWith([{ block: "a" }, { block: "b" }]) })));
    const input = attached().appendChild(document.createElement("input"));
    act(() => {
      input.focus();
    });

    await act(() => s.core.show({ block: "a" }));
    await act(() => s.core.show({ plugin: NOTES }));
    await act(() => s.core.show({ plugin: EDIT }));
    expect(mainGrid(s.core)).toMatchObject({ children: [{ active: EDIT_PANEL }], rails: { left: { collapsed: false } } });
    expect(document.activeElement).toBe(input);
    s.stop();
  });
});

// Resizes happy-dom's window, which tells its listeners as a browser does.
function setWindowWidth(width: number): void {
  act(() => {
    (window as unknown as { readonly happyDOM: { setInnerWidth(width: number): void } }).happyDOM.setInnerWidth(width);
  });
}

describe("what is on screen", () => {
  test("is the blocks and the plugins whose panels the active view shows, as the dock draws and as the view or its grid changes", async () => {
    const el = document.createElement("div");
    const main = { ...notesOnRail(false), ...gridWith([{ block: "a" }, { block: "b" }]) };
    const s = await startWithNotes(el, boardWith(dockStateWith(main, gridWith([{ block: "a" }, EDIT_PANEL]))));
    expect(s.core.onScreen.get()).toEqual({ blocks: ["b"], plugins: [NOTES] });

    await act(() => s.core.commands.run(id("blockr.dock", "activate_panel"), { view: "main", panel: { block: "a" } }));
    expect(s.core.onScreen.get()).toEqual({ blocks: ["a"], plugins: [NOTES] });

    await act(() => s.core.commands.run(id("blockr.dock", "collapse_rail"), { view: "main", edge: "left", collapsed: true }));
    expect(s.core.onScreen.get()).toEqual({ blocks: ["a"], plugins: [] });

    await act(() => s.core.commands.run(id("blockr.dock", "activate_view"), { view: "side" }));
    expect(s.core.onScreen.get()).toEqual({ blocks: [], plugins: [EDIT] });
    s.stop();
  });

  test("holds the panel of a collapsed rail too while the window is narrower than narrow_breakpoint", async () => {
    const width = window.innerWidth;
    onTestFinished(() => {
      setWindowWidth(width);
    });
    const grid: Grid = { ...gridWith([{ block: "a" }]), rails: { left: { panels: [EDIT_PANEL], active: EDIT_PANEL, collapsed: true, size: 260 } } };
    const s = await startDock(document.createElement("div"), { narrow_breakpoint: width - 100 }, boardWith(dockStateWith(grid)));
    await s.settled();
    expect(s.core.onScreen.get()).toEqual({ blocks: ["a"], plugins: [] });

    setWindowWidth(width - 200);
    expect(s.core.onScreen.get()).toEqual({ blocks: ["a"], plugins: [EDIT] });

    setWindowWidth(width);
    expect(s.core.onScreen.get()).toEqual({ blocks: ["a"], plugins: [] });
    s.stop();
  });
});

// A stylesheet without its comments, by its path from this file.
// Vite rewrites `new URL()` of a string literal into the URL that its server
// serves the file at, so the path comes in as an argument.
const read = (path: string) => readFileSync(fileURLToPath(new URL(path, import.meta.url)), "utf8").replace(/\/\*[\s\S]*?\*\//g, "");

// The declarations of the dock's stylesheet and of the card's, which it
// imports, each with the selector of its rule on one line, its property and
// its value.
const OWN = [read("./index.css"), read("./card/card.css")]
  .flatMap((css) => [...css.matchAll(/([^{}]+)\{([^{}]*)\}/g)])
  .flatMap(([, selector = "", body = ""]) =>
    [...declarations(body)].map(([property, value]) => ({ selector: selector.trim().replace(/\s+/g, " "), property, value })),
  );

// The variables that the stylesheet reads beside the theme variables: the
// card's own, and those that the dock sets on an element as it draws it, as a
// row's depth.
const OWN_VARIABLES = ["--blockr-card-inset", "--blockr-card-focus-ring", "--depth", "--drop-depth", "--i"];

// The properties whose values are colours, or hold one, as a border does.
const COLOURED =
  /^(?:color|fill|stroke|background(?:-color|-image)?|border(?:-(?:top|right|bottom|left))?(?:-color)?|outline(?:-color)?|box-shadow|--blockr-card-focus-ring|--dv-[\w-]*(?:color|border))$/;

// The dock draws its own pieces with the theme variables of blockr.ui, and
// keeps every default of them
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.2#the-frontends-own-parts).
describe("the dock's stylesheet", () => {
  test("reads the theme variables of blockr.ui's list, and no variable of core's, whose block icon and status dot draw in their own colours", () => {
    const listed = new Set<string>(themeVariables.variables);
    const reads = new Set(OWN.flatMap(({ value }) => [...value.matchAll(/var\(\s*(--[\w-]+)/g)].map(([, name = ""]) => name)));
    expect(reads).toContain("--bk-color-card");
    expect([...reads].filter((name) => !listed.has(name) && !OWN_VARIABLES.includes(name))).toEqual([]);
  });

  test("places core's status dot on the lower right corner of core's block icon, and leaves drawing both to core", () => {
    const rules = (name: string) =>
      OWN.filter(({ selector }) => selector.includes(name)).map(({ selector, property, value }) => `${selector} { ${property}: ${value} }`);
    expect(rules(".blockr-card-block-icon-frame")).toEqual([
      ".blockr-card-block-icon-frame { position: relative }",
      ".blockr-card-block-icon-frame { display: inline-flex }",
      ".blockr-card-block-icon-frame { flex-shrink: 0 }",
    ]);
    expect(rules(".blockr-card-dot")).toEqual([
      ".blockr-card-dot { position: absolute }",
      ".blockr-card-dot { right: -2px }",
      ".blockr-card-dot { bottom: -2px }",
    ]);
  });

  test("sets no theme variable, and of the others only dockview's and the card's own", () => {
    const sets = new Set(OWN.map(({ property }) => property).filter((name) => name.startsWith("--")));
    expect([...sets].filter((name) => !name.startsWith("--dv-") && !OWN_VARIABLES.includes(name))).toEqual([]);
  });

  test("holds no colour of its own, so that each colour is a theme variable or a mix of them", () => {
    // What a value may hold besides those colours: their mixes, lengths,
    // percentages and the keywords of the properties.
    const allowed =
      /var\(--[\w-]+\)|color-mix\(\s*in oklab,|linear-gradient\(|-?[\d.]+(?:px|%|em|rem)?|\b(?:transparent|currentColor|inherit|none|solid|inset|no-repeat)\b|[\s(),/]/g;
    const coloured = OWN.filter(({ property }) => COLOURED.test(property));
    expect(coloured.length).toBeGreaterThan(0);
    for (const { selector, property, value } of coloured) {
      expect(value.replace(allowed, ""), `${selector} { ${property}: ${value} }`).toBe("");
    }
  });

  test("keys what it draws beyond the jobs on data-bk-mode, the mode that dark_mode sets on the page's root", () => {
    const modes = new Set(OWN.flatMap(({ selector }) => [...selector.matchAll(/\[data-b[ck]-(?:mode|theme)[^\]]*\]/g)].map(([key]) => key)));
    expect([...modes]).toEqual(['[data-bk-mode="dark"]']);
    expect(read("./index.css") + read("./card/card.css")).not.toMatch(/prefers-color-scheme/);
    // The card's focus ring, which is fainter in light mode.
    const ring = (selector: string) => OWN.find((rule) => rule.selector === selector && rule.property === "--blockr-card-focus-ring")?.value;
    expect(ring(".blockr-card")).toBe("0 0 0 3px color-mix(in oklab, var(--bk-color-ring) 12%, transparent)");
    expect(ring('[data-bk-mode="dark"] .blockr-card')).toBe("0 0 0 3px color-mix(in oklab, var(--bk-color-ring) 28%, transparent)");
  });

  test("takes each face, size of text and radius from the theme variables", () => {
    for (const { selector, property, value } of OWN) {
      const at = `${selector} { ${property}: ${value} }`;
      if (property === "font-family") expect(value, at).toMatch(/^var\(--bk-font-(?:sans|mono)\)$/);
      if (property === "font") expect(value, at).toBe("inherit");
      if (property === "font-size") expect(value, at).toMatch(/^var\(--bk-text-(?:xs|sm|base|lg)\)$/);
      // A pill and a dot keep their round ends under any radius, and a square
      // corner, as of the header of a category in the options sidebar, has
      // none.
      if (property.endsWith("radius") && !["0", "50%", "999px"].includes(value)) expect(value, at).toMatch(/var\(--bk-radius\)/);
    }
  });

  // The multiples of the unit, --bk-spacing, that the stylesheet takes: those
  // of its paddings, margins, gaps and offsets, those of the heights of its
  // controls and rows, and the heights of the bar, of the line of tabs under
  // it and of both, which the dock's root, the narrow column and the sidebar's
  // header make room for or match.
  const SPACING = [0.5, 1, 1.5, 2, 2.5, 3, 4, 8];
  const HEIGHTS = [5, 6, 7.5, 8];
  const FRAME = [10, 12, 22];

  test("puts each padding, margin, gap and offset on a listed multiple of --bk-spacing, and each height of a control or a row on a listed height", () => {
    const sizes = /^(?:min-)?(?:height|width)$|^line-height$/;
    const reads = OWN.flatMap(({ selector, property, value }) => {
      const at = `${selector} { ${property}: ${value} }`;
      // Each read of the unit multiplies it, so that the test sees each multiple.
      expect(value.match(/var\(--bk-spacing\)/g)?.length ?? 0, at).toBe(value.match(/var\(--bk-spacing\) \* -?[\d.]+/g)?.length ?? 0);
      return [...value.matchAll(/var\(--bk-spacing\) \* (-?[\d.]+)/g)].map(([, n = ""]) => ({ at, property, n: Math.abs(Number(n)) }));
    });
    expect(reads.length).toBeGreaterThan(100);
    for (const { at, property, n } of reads) {
      expect(sizes.test(property) ? [...HEIGHTS, ...FRAME] : [...SPACING, ...FRAME], at).toContain(n);
    }
  });

  test("keeps pixels in no padding, margin, gap or height but those of the drawings, the hairlines and the offsets that blockr.ui and dockview take in pixels", () => {
    const spacing = /^(?:padding|margin|gap|row-gap|column-gap)(?:-[\w-]+)?$/;
    const heights = /^(?:min-)?height$/;
    // Where pixels stay: the margin of what only a screen reader hears, the
    // offsets of a menu from its button, as blockr.ui's popovers take theirs
    // in script, the room that the narrow column makes for the pinned
    // sidebar, whose width stays in pixels, and dockview's margin between a
    // tab's name and its close button, which a rail's tab moves.
    const offsets = [
      ".blockr-dock-visually-hidden",
      ".blockr-dock-menu",
      '.blockr-dock-menu:not([data-depth="0"])',
      '.blockr-dock[data-layout="narrow"][data-pushed]',
      ".blockr-dock .dv-tabs-container-vertical .dv-default-tab-content",
    ];
    // The drawings, whose heights stay in pixels: the dots, the line where a
    // drag would land, a rule, and the output, at whose height a plot is
    // drawn.
    const drawings = /::before|::after|\.blockr-dock-visually-hidden|\.blockr-dock-menu-divider|^\.blockr-card-output$/;
    for (const { selector, property, value } of OWN) {
      const at = `${selector} { ${property}: ${value} }`;
      // A hairline: the 1px edge of a field, which the margin of its frame
      // pulls back with its padding, or the 1px rule between a card's
      // sections, which the outputs' padding makes room for.
      const pixels = value.replace(/ [+-] 1px\)/g, ")").match(/-?[\d.]+(?:px|rem)\b/g) ?? [];
      if (spacing.test(property) && !offsets.includes(selector)) expect(pixels, at).toEqual([]);
      if (heights.test(property) && !drawings.test(selector)) expect(pixels, at).toEqual([]);
    }
  });

  test("draws each shadow from a theme variable, and its rings and lines without a blur", () => {
    const shadows = OWN.filter(({ property }) => property === "box-shadow" || property === "--blockr-card-focus-ring");
    expect(shadows.map(({ value }) => value)).toContain("var(--bk-shadow-md)");
    for (const { selector, property, value } of shadows) {
      if (/^var\(--(?:bk-shadow-(?:sm|md|lg)|blockr-card-focus-ring)\)$/.test(value)) continue;
      // Each layer of the shadow, outside the commas of its colour's mix: its
      // offsets, then its blur.
      for (const layer of value.split(/,(?![^(]*\))/)) {
        const lengths = [...layer.matchAll(/(?<![\w-])-?[\d.]+(?:px)?(?![\w%.])/g)].map(([length]) => parseFloat(length));
        expect(lengths[2] ?? 0, `${selector} { ${property}: ${value} }`).toBe(0);
      }
    }
  });
});

// The colour variables that dockview's light-spaced theme sets otherwise than
// its dark abyss-spaced theme, which would show a light value in dark mode
// unless the bridge sets them, as blockr.dock#502 asks a test to catch.
describe("the bridge from the theme variables to dockview's theme", () => {
  const dockview = read("../../../node_modules/dockview-react/dist/styles/dockview.css");

  // The custom properties that the rules of a selector set, each with its
  // last value, as the cascade gives it for rules of equal specificity.
  function properties(css: string, selector: string): Map<string, string> {
    const found = new Map<string, string>();
    for (const [, selectors = "", body = ""] of css.matchAll(/([^{}]+)\{([^{}]*)\}/g)) {
      const names = selectors.split(",").map((name) => name.trim());
      if (!names.includes(selector)) continue;
      for (const [, name = "", value = ""] of body.matchAll(/(--[\w-]+)\s*:\s*([^;]+);/g)) found.set(name, value.replace(/\s+/g, " ").trim());
    }
    return found;
  }

  const light = properties(dockview, ".dockview-theme-light-spaced");
  const dark = properties(dockview, ".dockview-theme-abyss-spaced");
  const bridged = properties(read("./index.css"), ".blockr-dock .dv-shell");

  // What the dock does not use: floating groups, which it does not offer,
  // and the palette of the abyss themes, which no variable of the
  // light-spaced theme reads.
  const unused = (name: string) => name.startsWith("--dv-floating-") || name.startsWith("--dv-color-abyss");

  test("sets each colour of the light-spaced theme that the dark theme sets otherwise, in both modes at once", () => {
    const differing = [...new Set([...light.keys(), ...dark.keys()])].filter((name) => light.get(name) !== dark.get(name) && !unused(name));
    expect(differing.length).toBeGreaterThan(0);
    expect(differing.filter((name) => !bridged.has(name))).toEqual([]);
    // The theme variables carry both modes, so no rule sets the bridge again
    // for dark mode.
    expect(OWN.filter(({ selector }) => selector.includes(".dv-shell") && selector.includes("data-bk-mode"))).toEqual([]);
  });

  test("draws the page behind the panels in the background, a group's header as a card, and the frame in the larger radius of the panels", () => {
    expect(bridged.get("--dv-group-view-background-color")).toBe("var(--bk-color-background)");
    expect(bridged.get("--dv-tabs-and-actions-container-background-color")).toBe("var(--bk-color-card)");
    expect(bridged.get("--dv-border-radius")).toBe("calc(var(--bk-radius) * 1.4)");
  });

  test("sizes the text of the tabs and the headers from the theme variables, and leaves the spacing to dockview, whose script sizes the gaps between groups and a collapsed rail in pixels", () => {
    // Dockview's sizes of text, 12px and 13px, are those of the two steps at
    // the defaults.
    expect(light.get("--dv-tab-font-size")).toBe("12px");
    expect(bridged.get("--dv-tab-font-size")).toBe("var(--bk-text-xs)");
    expect(light.get("--dv-tabs-and-actions-container-font-size")).toBe("13px");
    expect(bridged.get("--dv-tabs-and-actions-container-font-size")).toBe("var(--bk-text-sm)");
    // The theme object hands dockview's script the gap between groups and the
    // size of a collapsed rail, which match the room around the groups and the
    // height of a group's header in its stylesheet.
    expect(`${String(themeLightSpaced.gap)}px`).toBe(light.get("--dv-spacing-padding"));
    expect(`${String(themeLightSpaced.edgeGroupCollapsedSize)}px`).toBe(light.get("--dv-tabs-and-actions-container-height"));
    const spacing = ["--dv-spacing-padding", "--dv-tabs-and-actions-container-height", "--dv-tab-margin", "--dv-tab-margin-block", "--dv-tab-margin-inline"];
    expect(spacing.filter((name) => bridged.has(name))).toEqual([]);
  });
});

// The toasts that the page of the element shows, top to bottom, in the
// region of blockr.ui's toasts at the end of the page's body, which holds the
// latest first and lays it out lowest.
function toastsIn(el: ParentNode): HTMLElement[] {
  const doc = el instanceof Document ? el : (el.ownerDocument ?? document);
  return [...doc.querySelectorAll<HTMLElement>('.blockr-dock-toasts [role="alertdialog"][data-severity]')].reverse();
}

// The role of what a toast says, which a screen reader reads out: "status"
// or "alert".
const said = (toast: HTMLElement): string | null => toast.querySelector('[aria-atomic="true"]')?.getAttribute("role") ?? null;

// The link of a toast that shows a plugin's panel, or null where it has none.
const panelLink = (toast: HTMLElement): HTMLElement | null => toast.querySelector<HTMLElement>('[role="link"].blockr-dock-toast-link');

// The severity, the first line and the message of each toast that the page
// shows, in order.
function toasts(el: ParentNode): [string | null, string, string][] {
  return toastsIn(el).map((toast) => {
    const [title, message] = [...toast.querySelectorAll("p")].map((p) => p.textContent);
    return [toast.getAttribute("data-severity"), title ?? "", message ?? ""];
  });
}

// The messages of the toasts that the page shows, in order.
const messages = (el: ParentNode): string[] => toasts(el).map(([, , message]) => message);

// The toast whose message is the one given.
function toastWithMessage(el: ParentNode, message: string): HTMLElement {
  const found = toastsIn(el).find((toast) => toast.querySelectorAll("p")[1]?.textContent === message);
  if (found === undefined) throw new Error(`Found no toast "${message}".`);
  return found;
}

// The button that closes the toast.
function closeButton(toast: HTMLElement): HTMLButtonElement {
  const button = toast.querySelector<HTMLButtonElement>('button[aria-label="Close"]');
  if (button === null) throw new Error("The toast has no button that closes it.");
  return button;
}

describe("the toasts", () => {
  test("show each notification that no card shows, whoever raised it, until core withdraws it or the user closes it", async () => {
    const el = document.createElement("div");
    // R raises a warning in each block's evaluation, which the block's card
    // shows.
    const warned = () => ({
      conditions: [{ severity: "warning" as const, class: ["warning", "condition"], phase: "block_eval" as const, message: "Few rows." }],
    });
    const { core, settled, stop } = await stubCore({ hello, modules, offered, el, evaluate: warned });
    await settled();
    expect(core.notifications.get().some((n) => n.source.kind === "r" && n.message === "Few rows.")).toBe(true);

    let crowded: () => void = () => undefined;
    act(() => {
      core.notifications.notify(DOCK, { severity: "message", code: "saved", message: "Saved." });
      // What a plugin raises about a block shows on the block's card.
      core.notifications.notify(DOCK, { severity: "error", code: "not_placed", message: "Not placed.", about: { block: "b" } });
      crowded = core.notifications.notify(DOCK, { severity: "warning", code: "crowded", message: "The view is crowded.", about: null });
      core.notifications.notify(DOCK, { severity: "error", code: "not_shared", message: "Not shared.", about: null });
    });
    expect(toasts(el)).toEqual([
      ["message", 'Plugin "Dock" · blockr.dock', "Saved."],
      ["warning", "Board · blockr.dock", "The view is crowded."],
      ["error", "Board · blockr.dock", "Not shared."],
    ]);
    expect(toastsIn(el).map(said)).toEqual(["status", "alert", "alert"]);
    // The toasts sit at the end of the page's body, outside the dock's element.
    expect(el.querySelector(".blockr-dock-toasts")).toBeNull();
    expect(toastsIn(el)[0]?.closest(".blockr-dock-toasts")?.parentElement).toBe(document.body);

    act(() => {
      closeButton(toastWithMessage(el, "Not shared.")).click();
    });
    expect(messages(el)).toEqual(["Saved.", "The view is crowded."]);
    expect(core.notifications.get().some((n) => n.message === "Not shared.")).toBe(true);
    act(() => {
      crowded();
    });
    expect(messages(el)).toEqual(["Saved."]);
    stop();
  });

  test("show a notification about a plugin whose panel the active view does not hold, whose link makes the first view that holds the panel the active one", async () => {
    const el = document.createElement("div");
    // The view side holds the notes plugin's panel, behind b's, and main,
    // which is active, holds none.
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "a" }]), gridWith([NOTES_PANEL, { block: "b" }]))));

    act(() => {
      s.core.notifications.notify(NOTES, lost);
      s.core.notifications.notify(NOTES, saved);
    });
    expect(toasts(el)).toEqual([
      ["error", 'Plugin "Notes" · blockr.test', "Lost the draft."],
      ["message", 'Plugin "Notes" · blockr.test', "Saved."],
    ]);
    const link = panelLink(toastWithMessage(el, "Lost the draft."));
    expect(link?.textContent).toBe("Show panel");
    expect(s.core.store.canUndo()).toBe(false);

    click(link);
    await s.settled();
    const state = s.core.store.board().plugins[DOCK.package]?.[DOCK.id] as DockState;
    expect(state.active).toBe("side");
    expect(state.views.side?.grid.children[0]).toMatchObject({ active: NOTES_PANEL });
    expect(s.core.store.canUndo()).toBe(false);
    // The toasts go, and the dot on the panel's tab tells of the error.
    expect(toasts(el)).toEqual([]);
    expect(dotOn(el, "Notes")).toBe("error");

    // Back on main, the toasts come back.
    await act(() => s.core.commands.run(id("blockr.dock", "activate_view"), { view: "main" }));
    await s.settled();
    expect(messages(el)).toEqual(["Lost the draft.", "Saved."]);
    s.stop();
  });

  test("show the panel in the active view where no view holds it, at the default place, through the link", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "a" }]), gridWith([{ block: "b" }]))));

    act(() => {
      s.core.notifications.notify(NOTES, lost);
    });
    click(panelLink(toastWithMessage(el, "Lost the draft.")));
    await s.settled();

    expect(mainGrid(s.core)).toMatchObject({ children: [{ panels: [{ block: "a" }, NOTES_PANEL], active: NOTES_PANEL }] });
    expect(toasts(el)).toEqual([]);
    expect(dotOn(el, "Notes")).toBe("error");
    s.stop();
  });

  test("give no link on a locked board where no view holds the panel, since a locked dock adds none, and one where a view holds it", async () => {
    const el = document.createElement("div");
    const s = await startWithNotes(el, boardWith(dockStateWith(gridWith([{ block: "a" }]))), true);
    act(() => {
      s.core.notifications.notify(NOTES, lost);
    });
    expect(messages(el)).toEqual(["Lost the draft."]);
    expect(panelLink(toastWithMessage(el, "Lost the draft."))).toBeNull();
    s.stop();

    const other = document.createElement("div");
    const t = await startWithNotes(other, boardWith(dockStateWith(gridWith([{ block: "a" }]), gridWith([NOTES_PANEL]))), true);
    act(() => {
      t.core.notifications.notify(NOTES, lost);
    });
    click(panelLink(toastWithMessage(other, "Lost the draft.")));
    await t.settled();
    expect((t.core.store.board().plugins[DOCK.package]?.[DOCK.id] as DockState).active).toBe("side");
    expect(toasts(other)).toEqual([]);
    t.stop();
  });

  test("show what the store dropped as the board opened, which core raised before the dock drew", async () => {
    const board = rBoard();
    const gone = { registry_id: { package: "blockr.gone", id: "gone_block" }, version: 1, state: {}, name: "Gone", locked: null };
    const el = document.createElement("div");
    const { settled, stop } = await startDock(el, {}, { ...board, board: { ...board.board, blocks: { ...board.board.blocks, x: gone } } });
    await settled();

    expect(toasts(el)).toEqual([["warning", "Board", expect.stringMatching(/opened without[\s\S]*gone_block of blockr\.gone/)]]);
    stop();
  });

  test("show a message as text, never as HTML", async () => {
    const el = document.createElement("div");
    const { core, settled, stop } = await startDock(el);
    await settled();

    act(() => {
      core.notifications.notify(DOCK, { severity: "error", code: "failed", message: "<b>Not</b> saved." });
    });
    expect(messages(el)).toEqual(["<b>Not</b> saved."]);
    expect(toastWithMessage(el, "<b>Not</b> saved.").querySelector("b")).toBeNull();
    stop();
  });

  test("take a message's toast away after five seconds, but not while the pointer rests on the toasts, and keep an error's", async () => {
    const el = attached();
    const { core, settled, stop } = await startDock(el);
    await settled();
    vi.useFakeTimers();
    try {
      act(() => {
        core.notifications.notify(DOCK, { severity: "message", code: "saved", message: "Saved." });
        core.notifications.notify(DOCK, { severity: "error", code: "share_failed", message: "Not shared." });
      });
      const region = toastWithMessage(el, "Saved.").closest<HTMLElement>(".blockr-dock-toasts");
      if (region === null) throw new Error("The toasts sit in no region.");
      act(() => {
        pointTo(region);
        vi.advanceTimersByTime(60_000);
      });
      expect(messages(el)).toEqual(["Saved.", "Not shared."]);

      act(() => {
        region.dispatchEvent(new PointerEvent("pointerout", { bubbles: true, pointerType: "mouse", relatedTarget: document.body }));
        vi.advanceTimersByTime(SHOWN_FOR - 1);
      });
      expect(messages(el)).toEqual(["Saved.", "Not shared."]);
      act(() => {
        vi.advanceTimersByTime(1);
      });
      expect(messages(el)).toEqual(["Not shared."]);
      act(() => {
        vi.advanceTimersByTime(60_000);
      });
      expect(messages(el)).toEqual(["Not shared."]);
    } finally {
      vi.useRealTimers();
      stop();
    }
  });

  test("go with what the frontend drew in its cleanup, which leaves the notifications unfollowed", async () => {
    const s = await startDock();
    const el = document.createElement("div");
    const cleanup = await act(() => dock.default.frontend.render({
      el,
      core: s.core,
      plugin: DOCK,
      signal: new AbortController().signal,
      args: {},
    }));
    act(() => {
      s.core.notifications.notify(DOCK, { severity: "error", code: "failed", message: "Failed." });
    });
    expect(messages(el)).toEqual(["Failed."]);

    act(() => {
      cleanup?.();
    });
    expect(el.childElementCount).toBe(0);
    expect(messages(el)).toEqual([]);
    act(() => {
      s.core.notifications.notify(DOCK, { severity: "error", code: "failed", message: "Failed again." });
    });
    expect(el.childElementCount).toBe(0);
    expect(messages(el)).toEqual([]);
    s.stop();
  });
});

describe("the stylesheet of the toasts", () => {
  // The declarations of the rules of the toasts, by the rules' selector, as
  // the cascade gives them where two rules share a selector.
  const rules = new Map<string, Map<string, string>>();
  for (const [, selector = "", body = ""] of read("./index.css").matchAll(/([^{}]+)\{([^{}]*)\}/g)) {
    const key = selector.trim();
    if (key.includes(".blockr-dock-toast")) rules.set(key, new Map([...(rules.get(key) ?? []), ...declarations(body)]));
  }

  test("leaves a message's toast to blockr.ui, a popover, and draws an error's and a warning's in the colours of destructive and warning, tinted over the popover", () => {
    expect(rules.has(".blockr-dock-toast")).toBe(false);
    const error = rules.get('.blockr-dock-toast[data-severity="error"]');
    expect(error?.get("color")).toBe("var(--bk-color-destructive-text)");
    expect(error?.get("background-image")).toMatch(/^linear-gradient\(\s*color-mix\(in oklab, var\(--bk-color-destructive\) 10%, transparent\)/);
    const warning = rules.get('.blockr-dock-toast[data-severity="warning"]');
    expect(warning?.get("color")).toBe("var(--bk-color-warning-text)");
    expect(warning?.get("background-image")).toMatch(/^linear-gradient\(\s*color-mix\(in oklab, var\(--bk-color-warning\) 10%, transparent\)/);
  });
});

describe("the stylesheet of the dot on a plugin's tab", () => {
  // The declarations of each rule, by the rule's selector, on one line.
  const rules = new Map(
    [...read("./index.css").matchAll(/([^{}]+)\{([^{}]*)\}/g)].map(
      ([, selector = "", body = ""]) => [selector.trim().replace(/\s+/g, " "), declarations(body)] as const,
    ),
  );
  const dot = ".dv-default-tab-content::before";

  test("puts the dot before the plugin's name, 1.5 units of the spacing from it, so that the name keeps it apart from the close button", () => {
    expect(rules.get(`.blockr-dock-tab-frame[data-notified] ${dot}`)?.get("margin-inline-end")).toBe("calc(var(--bk-spacing) * 1.5)");
    expect(rules.get(`.blockr-dock-tab-frame[data-notified] ${dot}`)?.get("margin-inline-start")).toBeUndefined();
  });

  test("draws the dot in destructive for an error and in warning for a warning", () => {
    expect(rules.get(`.blockr-dock-tab-frame[data-notified] ${dot}`)?.get("background-color")).toBe("var(--bk-color-destructive)");
    expect(rules.get(`.blockr-dock-tab-frame[data-notified="warning"] ${dot}`)?.get("background-color")).toBe("var(--bk-color-warning)");
  });
});

describe("the stylesheet of a rail's tabs", () => {
  // The declarations of each rule of a stylesheet, by the rule's selector, on
  // one line.
  const rules = (css: string) =>
    new Map(
      [...css.matchAll(/([^{}]+)\{([^{}]*)\}/g)].map(
        ([, selector = "", body = ""]) => [selector.trim().replace(/\s+/g, " "), declarations(body)] as const,
      ),
    );
  const dockview = rules(read("../../../node_modules/dockview-react/dist/styles/dockview.css"));
  const own = rules(read("./index.css"));

  test("puts the space between a tab's name and its close button at the end of the name's line, where dockview puts it on the name's right", () => {
    expect(dockview.get(".dv-tab .dv-default-tab .dv-default-tab-content")?.get("margin-right")).toBe("4px");
    const rail = own.get(".blockr-dock .dv-tabs-container-vertical .dv-default-tab-content");
    expect(rail?.get("margin-right")).toBe("0");
    expect(rail?.get("margin-inline-end")).toBe("4px");
  });
});

// The declarations of a rule's body, each by its property, with its value.
function declarations(body: string): Map<string, string> {
  return new Map(
    [...body.matchAll(/([\w-]+)\s*:\s*([^;]+);/g)].map(([, name = "", value = ""]) => [name, value.replace(/\s+/g, " ").trim()]),
  );
}
