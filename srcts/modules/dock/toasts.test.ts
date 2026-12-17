// The toasts of the dock: core's toasts with the dock's rule for which
// notifications show as toasts.
// The tests set the notifications and the board, as CoreApi would hold them,
// and the toasts follow them.
// React Aria's queue holds the toasts, and its region, which the page tests
// draw, times them (./index.test.tsx).
// Core's tests cover what the toasts of every frontend share, such as how long
// a toast shows and what its first line names.

import type { Board, BoardObject, CoreApi, Notification, NotificationSource, PluginClassId } from "@blockr/core";
import type { Toasts } from "@blockr/core/components";
import { id } from "@blockr/core/stubs";
import { afterEach, describe, expect, test } from "vitest";
import { DOCK } from "../../commands/index.ts";
import type { DockState, Grid, Panel } from "../../state/index.ts";
import { panelShowing, startToasts } from "./toasts.tsx";

// Notifications that hold what the test sets, the same array until it sets
// another, as CoreApi's are.
function holding(initial: readonly Notification[] = []) {
  let all = initial;
  const listeners = new Set<(all: readonly Notification[]) => void>();
  return {
    notifications: {
      get: () => all,
      subscribe(fn: (all: readonly Notification[]) => void) {
        listeners.add(fn);
        return () => {
          listeners.delete(fn);
        };
      },
    } satisfies Pick<CoreApi["notifications"], "get" | "subscribe">,
    set(next: readonly Notification[]): void {
      all = next;
      for (const fn of [...listeners]) fn(all);
    },
    listening: () => listeners.size,
  };
}

// A store that holds the board that the test sets, as CoreApi's does, and
// announces each board that the test sets.
function storing(initial: Board) {
  let board = initial;
  const listeners = new Set<(change: { opened: Board; dropped: [] }, board: Board) => void>();
  return {
    store: {
      board: () => board,
      subscribe(fn: (change: { opened: Board; dropped: [] }, board: Board) => void) {
        listeners.add(fn);
        return () => {
          listeners.delete(fn);
        };
      },
    } satisfies Pick<CoreApi["store"], "board" | "subscribe">,
    set(next: Board): void {
      board = next;
      for (const fn of [...listeners]) fn({ opened: next, dropped: [] }, next);
    },
    listening: () => listeners.size,
  };
}

// The id of the class of core's Edit board plugin, whose panel the dock draws,
// as core gives it, and the panel as the dock's state names it, by a plain
// object of the same package and id, which is not core's Id.
const EDIT_PLUGIN = id("blockr.core", "edit_board_plugin");
const EDIT_PANEL: Panel = { plugin: { package: "blockr.core", id: "edit_board_plugin" } };
const drawn: ReadonlyMap<PluginClassId, string> = new Map([[EDIT_PLUGIN, "Edit board"]]);

// Core's Edit board plugin, as the source of what it raises.
const EDIT: NotificationSource = {
  kind: "module",
  module: { object: { plugin: EDIT_PLUGIN }, package: "blockr.core" },
  code: "link_refused",
};

// A grid of one tab group that shows a's panel, with the panels given behind
// it.
function groupGrid(...panels: Panel[]): Grid {
  return { orientation: "horizontal", children: [{ panels: [{ block: "a" }, ...panels], active: { block: "a" } }], sizes: [1] };
}

// A board whose dock state holds the views given, by id, at the top of the
// navigation in the order given, each with its grid, with the view given
// active.
function boardWith(views: Readonly<Record<string, Grid>>, active: string | null): Board {
  const state: DockState = {
    views: Object.fromEntries(Object.entries(views).map(([id, grid], i) => [id, { name: id, folder: null, index: `a${String(i)}`, grid }])),
    folders: {},
    active,
    visible: {},
  };
  return dockBoard(state);
}

// A board that holds the dock state given.
function dockBoard(state: DockState): Board {
  return { id: "board", name: "Board", blocks: {}, links: {}, stacks: {}, options: {}, plugins: { [DOCK.package]: { [DOCK.id]: state } } };
}

// A board whose one view, main, shows a's panel alone.
const plainBoard = boardWith({ main: groupGrid() }, "main");

// A notification of the severity given, which the Edit board plugin raised
// unless another source is given, about the board unless a board object is
// given.
function raised(
  id: string,
  severity: Notification["severity"],
  about?: BoardObject,
  source: NotificationSource = EDIT,
): Notification {
  return { id, severity, message: `${severity} ${id}`, source, ...(about === undefined ? {} : { about }) };
}

// The ids of the notifications whose toasts show, top to bottom, as the
// region lays out the queue, whose latest toast comes first.
const ids = (toasts: Toasts): string[] => toasts.queue.visibleToasts.map((toast) => toast.content.id).reverse();

// The toast of the notification, which throws where none shows.
function toastOf(toasts: Toasts, id: string) {
  const toast = toasts.queue.visibleToasts.find((shown) => shown.content.id === id);
  if (toast === undefined) throw new Error(`Found no toast of ${id}.`);
  return toast;
}

// Closes the toast of the notification, as the user or its five seconds do.
function close(toasts: Toasts, id: string): void {
  toasts.queue.close(toastOf(toasts, id).key);
}

const made: Toasts[] = [];
function createTestToasts(
  notifications: Pick<CoreApi["notifications"], "get" | "subscribe">,
  store: Pick<CoreApi["store"], "board" | "subscribe"> = storing(plainBoard).store,
): Toasts {
  const toasts = startToasts({ notifications, store }, drawn);
  made.push(toasts);
  return toasts;
}

afterEach(() => {
  for (const toasts of made.splice(0)) toasts.stop();
});

describe("the toasts", () => {
  test("show each notification that no card and no panel of the active view shows, whatever its severity, in the order they came", () => {
    const evaluation: NotificationSource = {
      kind: "r",
      class: ["simpleWarning", "warning", "condition"],
      request: { type: "evaluate", phase: "block_eval" },
    };
    const renderer: NotificationSource = {
      kind: "module",
      module: { object: { block: "b" }, renderer: id("blockr.core", "basic_table"), package: "blockr.core" },
      code: "render_failed",
    };
    const given = holding([
      raised("board", "error"),
      // R's condition, what the block's renderer raised and what the Edit board
      // plugin raised about b show on b's card.
      raised("condition", "warning", { block: "b" }, evaluation),
      raised("renderer", "error", { block: "b" }, renderer),
      raised("plugin", "message", { block: "b" }),
      raised("stack", "warning", { stack: "s" }),
      // The active view holds no panel of the Edit board plugin.
      raised("edit", "error", { plugin: EDIT_PLUGIN }),
    ]);
    const toasts = createTestToasts(given.notifications);

    expect(ids(toasts)).toEqual(["board", "stack", "edit"]);
    given.set([...given.notifications.get(), raised("option", "message", { option: id("blockr.core", "n_rows") })]);
    expect(ids(toasts)).toEqual(["board", "stack", "edit", "option"]);
  });

  test("stop following the notifications and the board once stopped", () => {
    const given = holding([raised("m", "message")]);
    const board = storing(plainBoard);
    const toasts = createTestToasts(given.notifications, board.store);

    toasts.stop();
    expect(given.listening()).toBe(0);
    expect(board.listening()).toBe(0);
    given.set([]);
    expect(ids(toasts)).toEqual(["m"]);
  });
});

describe("the toast of a notification about a plugin whose panel the dock draws", () => {
  const edit = { plugin: EDIT_PLUGIN };

  test("shows while the active view holds no panel of the plugin, goes once it holds one, and comes back once it holds none again, as the latest toast", () => {
    const given = holding([raised("e", "error", edit), raised("board", "error"), raised("m", "message", edit)]);
    const board = storing(boardWith({ main: groupGrid(), side: groupGrid(EDIT_PANEL) }, "main"));
    const toasts = createTestToasts(given.notifications, board.store);
    expect(ids(toasts)).toEqual(["e", "board", "m"]);
    const before = toastOf(toasts, "m");

    board.set(boardWith({ main: groupGrid(), side: groupGrid(EDIT_PANEL) }, "side"));
    expect(ids(toasts)).toEqual(["board"]);

    // The toasts come back after the board's, and the message's with its five
    // seconds anew, in a toast of its own.
    board.set(boardWith({ main: groupGrid(), side: groupGrid(EDIT_PANEL) }, "main"));
    expect(ids(toasts)).toEqual(["board", "e", "m"]);
    expect(toastOf(toasts, "m")).not.toBe(before);
    expect(toastOf(toasts, "m").timeout).toBe(before.timeout);
  });

  test("goes as the active view comes to hold the panel, which a command adds", () => {
    const given = holding([raised("e", "error", edit)]);
    const board = storing(boardWith({ main: groupGrid() }, "main"));
    const toasts = createTestToasts(given.notifications, board.store);
    expect(ids(toasts)).toEqual(["e"]);

    board.set(boardWith({ main: groupGrid(EDIT_PANEL) }, "main"));
    expect(ids(toasts)).toEqual([]);
  });

  test("does not come back once the user closed it or it faded, while its notification holds", () => {
    const given = holding([raised("e", "error", edit), raised("m", "message", edit)]);
    const board = storing(boardWith({ main: groupGrid(), side: groupGrid(EDIT_PANEL) }, "main"));
    const toasts = createTestToasts(given.notifications, board.store);

    close(toasts, "e");
    close(toasts, "m");
    expect(ids(toasts)).toEqual([]);
    board.set(boardWith({ main: groupGrid(), side: groupGrid(EDIT_PANEL) }, "side"));
    board.set(boardWith({ main: groupGrid(), side: groupGrid(EDIT_PANEL) }, "main"));
    expect(ids(toasts)).toEqual([]);
  });

  test("shows whatever the active view holds where the plugin's class has no `ui`, so that the dock draws no panel for it", () => {
    const storage = { plugin: id("blockr.core", "file_storage_plugin") };
    const given = holding([raised("e", "error", storage)]);
    const board = storing(boardWith({ main: groupGrid({ plugin: { package: "blockr.core", id: "file_storage_plugin" } }) }, "main"));
    const toasts = createTestToasts(given.notifications, board.store);
    expect(ids(toasts)).toEqual(["e"]);
  });
});

describe("the link of a toast that shows a plugin's panel", () => {
  const show = { id: id("blockr.dock", "show_panel"), args: { panel: { plugin: EDIT_PLUGIN } } };
  const passes = { id, commands: { preflight: () => true } };
  const fails = { id, commands: { preflight: () => false } };

  test("makes the first view of the navigation that holds the panel the active one, and shows the panel there", () => {
    // The navigation lists main, then the folder f, which holds the view
    // inner, then the view last, and both inner and last hold the panel.
    const board = dockBoard({
      views: {
        last: { name: "Last", folder: null, index: "a2", grid: groupGrid(EDIT_PANEL) },
        inner: { name: "Inner", folder: "f", index: "a0", grid: groupGrid(EDIT_PANEL) },
        main: { name: "Main", folder: null, index: "a0", grid: groupGrid() },
      },
      folders: { f: { name: "F", folder: null, index: "a1" } },
      active: "main",
      visible: {},
    });
    expect(panelShowing(board, EDIT_PLUGIN, fails)).toEqual([{ id: id("blockr.dock", "activate_view"), args: { view: "inner" } }, show]);
  });

  test("only shows the panel where the active view is the first that holds it", () => {
    const board = boardWith({ main: groupGrid(EDIT_PANEL), side: groupGrid(EDIT_PANEL) }, "main");
    expect(panelShowing(board, EDIT_PLUGIN, fails)).toEqual([show]);
  });

  test("shows the panel in the active view where no view holds it, where show_panel passes its preflight, and is none otherwise", () => {
    const board = boardWith({ main: groupGrid(), side: groupGrid() }, "side");
    expect(panelShowing(board, EDIT_PLUGIN, passes)).toEqual([show]);
    // As on a locked board, which adds no panel.
    expect(panelShowing(board, EDIT_PLUGIN, fails)).toBeUndefined();
  });

  test("is none on a board that holds no state of the dock's", () => {
    expect(panelShowing({ ...plainBoard, plugins: {} }, EDIT_PLUGIN, passes)).toBeUndefined();
  });
});
