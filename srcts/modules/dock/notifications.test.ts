// Where the dock shows each notification of CoreApi, by what it concerns and
// by the active view.

import type { Board, BoardObject, Notification, NotificationSource, PluginClassId } from "@blockr/core";
import { id } from "@blockr/core/stubs";
import { describe, expect, test } from "vitest";
import { DOCK } from "../../commands/index.ts";
import type { DockState, Grid, Panel } from "../../state/index.ts";
import { asToast, inActiveView, onCard, panelPlugin, tabNotifications } from "./notifications.ts";

// Core's Edit board plugin, whose panel the dock draws, and the storage
// plugin, which has no `ui`, so that the dock draws no panel for it, by the
// ids of their classes as core gives them.
const EDIT = id("blockr.core", "edit_board_plugin");
const STORAGE = id("blockr.core", "file_storage_plugin");
const drawn: ReadonlyMap<PluginClassId, string> = new Map([[EDIT, "Edit board"]]);

// The Edit board plugin's panel as the dock's state names it, by a plain
// object of the package and the id of its class, which is not core's Id.
const EDIT_PANEL: Panel = { plugin: { package: "blockr.core", id: "edit_board_plugin" } };

// A notification from the source given, about the board object given, or
// about the board.
function from(source: NotificationSource, about?: BoardObject): Notification {
  return { id: "n", severity: "error", message: "Failed.", source, ...(about === undefined ? {} : { about }) };
}

// Who raises notifications: R in a condition of a block's evaluation and of
// its reply to a plugin's request, core where it fails at something, a
// block's renderer, a board option's module and a plugin.
const sources = {
  evaluation: { kind: "r", class: ["simpleError", "error", "condition"], request: { type: "evaluate", phase: "block_eval" } },
  request: {
    kind: "r",
    class: ["simpleError", "error", "condition"],
    request: { type: "plugin", name: "layout" },
    module: { object: { plugin: EDIT }, package: "blockr.core" },
  },
  core: { kind: "core", code: "module_failed", module: { object: { block: "a" }, package: "blockr.core" } },
  renderer: {
    kind: "module",
    module: { object: { block: "a" }, renderer: id("blockr.core", "basic_table"), package: "blockr.core" },
    code: "render_failed",
  },
  option: { kind: "module", module: { object: { option: id("blockr.core", "n_rows") }, package: "blockr.core" }, code: "rows_capped" },
  plugin: { kind: "module", module: { object: { plugin: EDIT }, package: "blockr.core" }, code: "link_refused" },
} satisfies Record<string, NotificationSource>;

// A grid of one tab group that shows a's panel, with the Edit board plugin's
// panel beside it where `edit` says where: in the tab group, behind a's
// panel, or on a collapsed rail.
function gridWith(edit?: "group" | "rail"): Grid {
  const panels: Panel[] = edit === "group" ? [{ block: "a" }, EDIT_PANEL] : [{ block: "a" }];
  return {
    orientation: "horizontal",
    children: [{ panels, active: { block: "a" } }],
    sizes: [1],
    ...(edit === "rail" ? { rails: { left: { panels: [EDIT_PANEL], active: EDIT_PANEL, collapsed: true, size: 260 } } } : {}),
  };
}

// A board whose dock state holds the views main and side, of the grids
// given, with the view given active.
function boardWith(main: Grid, side: Grid, active: "main" | "side" | null = "main"): Board {
  const state: DockState = {
    views: {
      main: { name: "Main", folder: null, index: "a0", grid: main },
      side: { name: "Side", folder: null, index: "a1", grid: side },
    },
    folders: {},
    active,
    visible: {},
  };
  return { id: "board", name: "Board", blocks: {}, links: {}, stacks: {}, options: {}, plugins: { [DOCK.package]: { [DOCK.id]: state } } };
}

describe("where the dock shows a notification", () => {
  test("is the card of the block that it concerns, whoever raised it, a plugin included", () => {
    for (const source of Object.values(sources)) {
      expect(onCard(from(source, { block: "a" }))).toBe(true);
      expect(asToast(from(source, { block: "a" }), boardWith(gridWith(), gridWith()), drawn)).toBe(false);
    }
  });

  test("is a toast where it concerns no block and no plugin whose panel the dock draws, whoever raised it", () => {
    const abouts: (BoardObject | undefined)[] = [undefined, { link: "ab" }, { stack: "s" }, { option: id("blockr.core", "n_rows") }, { plugin: STORAGE }];
    // The active view holds the Edit board plugin's panel, which changes
    // nothing for them.
    const board = boardWith(gridWith("group"), gridWith());
    for (const source of Object.values(sources)) {
      expect(abouts.map((about) => onCard(from(source, about)))).toEqual([false, false, false, false, false]);
      expect(abouts.map((about) => asToast(from(source, about), board, drawn))).toEqual([true, true, true, true, true]);
    }
  });

  test("is the panel of the plugin that it concerns while the active view holds the panel, behind another tab or on a collapsed rail too, and a toast otherwise", () => {
    const { request, core, plugin } = sources;
    const about = { plugin: EDIT };
    for (const source of [request, core, plugin]) {
      const notification = from(source, about);
      expect(panelPlugin(notification, drawn)).toBe(EDIT);
      expect(asToast(notification, boardWith(gridWith("group"), gridWith()), drawn)).toBe(false);
      expect(asToast(notification, boardWith(gridWith("rail"), gridWith()), drawn)).toBe(false);
      // The view side holds the panel, but main is active.
      expect(asToast(notification, boardWith(gridWith(), gridWith("group")), drawn)).toBe(true);
      expect(asToast(notification, boardWith(gridWith("group"), gridWith(), "side"), drawn)).toBe(true);
      // A state without an active view holds no panel there.
      expect(asToast(notification, boardWith(gridWith("group"), gridWith(), null), drawn)).toBe(true);
    }
    expect(panelPlugin(from(plugin, { plugin: STORAGE }), drawn)).toBeUndefined();
    expect(panelPlugin(from(plugin, { block: "a" }), drawn)).toBeUndefined();
  });

  test("holds a plugin's panel in the active view where its grid places the panel, in a tab group or on a rail", () => {
    expect(inActiveView(boardWith(gridWith("group"), gridWith()), EDIT)).toBe(true);
    expect(inActiveView(boardWith(gridWith("rail"), gridWith()), EDIT)).toBe(true);
    expect(inActiveView(boardWith(gridWith(), gridWith("rail")), EDIT)).toBe(false);
    // A board that holds no state of the dock's holds no view.
    expect(inActiveView({ ...boardWith(gridWith("group"), gridWith()), plugins: {} }, EDIT)).toBe(false);
  });
});

describe("what the tab of a plugin's panel tells of", () => {
  // A notification about the Edit board plugin, of the severity given, under
  // the id given.
  const about = (id: string, severity: Notification["severity"]): Notification => ({
    ...from(sources.plugin, { plugin: EDIT }),
    id,
    severity,
  });

  test("is the errors about the plugin, then its warnings, each in the order they came, and none of its messages", () => {
    // The notifications about the plugin, which useNotified() gives the tab.
    const notified = [about("w1", "warning"), about("e1", "error"), about("m1", "message"), about("w2", "warning"), about("e2", "error")];
    expect(tabNotifications(notified).map((notification) => notification.id)).toEqual(["e1", "e2", "w1", "w2"]);
    expect(tabNotifications([about("m1", "message")])).toEqual([]);
  });
});
