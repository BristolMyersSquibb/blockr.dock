/**
 * The module of the dock plugin's class, dock_plugin of blockr.dock, which
 * blockr.dock lists in R with the class's id.
 * Its default export is the class without its id, whose `frontend` core calls
 * with the page's element
 * (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.12#the-frontend).
 * The frontend draws the page as a React app on the one copy of React that
 * core puts on the page, with the layout drawn by dockview, which the module's
 * bundle holds.
 * The dock reads four board options: its own compact, view_tabs and
 * sync_rails, and core's dark_mode.
 * The guide to the client of blockr.dock follows how the frontend starts on a
 * board, how it draws the active view and how it writes into the dock's state
 * what the user changes with a gesture
 * (https://bristolmyerssquibb.github.io/blockr.dock/dev/articles/client.html).
 * @module
 */

// The module ../../options defines the dock's own board options.
// The method of R's plugin_options() for the class names the four.
// R sends their ids in the class's entry of its reply to hello.
// So core gives each board that lacks a value for one of them its default as
// the board opens, before the dock draws it.
// The class keeps the dock's state, which ../../state defines.
// The class's `state` gives core the schema of the state, the default of the
// state and the `update` of ../../state.
// The build generates the schema from the state's types, and the default
// holds no view.
// The class also gives core the dock's commands, which ../../commands defines
// and core registers with the class, under its package.
//
// The frontend's render() takes these steps, which core awaits before it
// starts the scheduler
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#starting-the-page):
// 1. It reads the navbar items from what the method of R's frontend_args()
//    for the class returned (./navbar-items.ts).
// 2. It reads the blockr options that the dock reads as it draws
//    (./settings.ts).
// 3. It takes the step on starting, as one delta of the dock plugin's class
//    that undo does not take back (./start.ts).
// 4. It demands the blocks whose cards are on screen, so that the scheduler
//    evaluates the blocks of the opening view first, and sets CoreApi's
//    onScreen to those blocks and to the plugins whose panels are on screen
//    (./demand.ts).
// 5. It starts to follow whether the logo turns (./busy.ts), and holds
//    whether the options sidebar is open, which categories it has expanded
//    and what it shows (./sidebar.ts), and which folders are open in the
//    views menu (./open-folders.ts).
//    It makes the sidebar the place in which the frontend shows advanced
//    actions (./advanced.ts).
// 6. It starts the toasts of the opening with createToasts() of
//    `@blockr/core/components`.
//    The toasts follow the notifications of CoreApi and the active view
//    (./toasts.tsx).
// 7. It binds the shortcuts of the bar on the page's document, with
//    bindShortcuts() of core's React SDK: undo, redo and the buttons among the
//    storage controls that the bar's items place (./storage.ts).
// 8. It draws the page: the bar across the top, with the navbar items
//    (./navbar.tsx), below it the active view, with dockview (./dock.tsx,
//    ./drawing.ts), and beside them the options sidebar
//    (./options-sidebar.tsx) and the toasts of the notifications that no card
//    and no panel of the active view shows.
//    The active view starts lower while the views menu draws its line of tabs
//    under the bar.
// The cleanup that render() returns undoes all of them but the step on
// starting, which is the board's.
//
// As a plugin asks to show a block or a plugin through core's show(), the
// frontend's show() runs the dock's command show_panel with the board object,
// which names the panel as a grid names it
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.4#showing-a-panel).
// The board object names a plugin by the Id of its class, which the command's
// args hold as JSON holds an id: a plain object of the package and the id.
// The command has the active view show the panel, and takes no undo step.
// Where the command fails its preflight, as on a locked board whose active
// view lacks the panel, show() shows nothing, while core has given the block
// focus.
//
// The frontend's advanced() shows each advanced action that a menu or a
// trigger opens in the options sidebar, in place of core's dialog, unless the
// caller of menu() or trigger() shows it in a place of its own
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.4#places-besides-the-panel).
// Core calls it only for the board that the frontend draws now, and the
// frontend hands the advanced action to the place of that board
// (./advanced.ts).

import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import type { FrontendModule, JsonSchema, PluginClass } from "@blockr/core";
import { bindShortcuts } from "@blockr/core/react";
import { onMac } from "@blockr/core/util";
// The schema of the class's state is the file that the build writes for R,
// beside the bundle.
// eslint-disable-next-line no-restricted-imports
import schema from "../../../inst/js/dock.schema.json" with { type: "json" };
import { dockCommands } from "../../commands/index.ts";
import { defaultState, update } from "../../state/index.ts";
import type { Panel } from "../../state/index.ts";
import { createPlace, showAdvanced } from "./advanced.ts";
import { API } from "./api.ts";
import { trackBusy } from "./busy.ts";
import { DockContext } from "./context.ts";
import { demandShown } from "./demand.ts";
import { Dock } from "./dock.tsx";
import { Navbar } from "./navbar.tsx";
import { holdsPart, readNavbar } from "./navbar-items.ts";
import { trackNarrow } from "./narrow.ts";
import { createOpenFolders } from "./open-folders.ts";
import { OptionsSidebar } from "./options-sidebar.tsx";
import { readSettings } from "./settings.ts";
import { createSidebar } from "./sidebar.ts";
import { barButtons } from "./storage.ts";
import { drawnPlugins, startOnBoard, urlView } from "./start.ts";
import { startToasts, ToastList } from "./toasts.tsx";

/**
 * The major of core's JS API that the module was built against, which core
 * checks as it loads the module.
 */
export const api = API;

const frontend = {
  /**
   * Draws the bar, the active view, the options sidebar and the toasts in the
   * page's element, and returns the cleanup that undoes what it set up.
   */
  async render({ el, core, plugin, signal, args }) {
    const items = readNavbar(args);
    const settings = await readSettings(core);
    if (signal.aborted) return undefined;

    const win = el.ownerDocument.defaultView ?? window;
    const drawn = drawnPlugins(core);
    startOnBoard(core, plugin, [...drawn.keys()], urlView(win.location));

    const narrow = trackNarrow(win, settings.breakpoint);
    const release = demandShown(core, drawn, narrow);
    const busy = trackBusy(core, drawn, narrow, settings.spinnerDelay);
    const sidebar = createSidebar();
    const place = createPlace(sidebar);
    const openFolders = createOpenFolders();
    const toasts = startToasts(core, drawn);
    const unbind = bindShortcuts(el.ownerDocument, core, () => barButtons(core, items));

    const root = createRoot(el);
    const shared = { core, drawn };
    // React draws the page before render() returns.
    flushSync(() => {
      root.render(
        <>
          <DockContext value={shared}>
            <Navbar items={items} busy={busy} sidebar={sidebar} mac={onMac(win)} openFolders={openFolders} />
          </DockContext>
          <Dock
            core={core}
            plugin={plugin}
            settings={settings}
            narrow={narrow}
            drawn={drawn}
            viewsMenu={holdsPart(items, "views")}
          />
          <DockContext value={shared}>
            <OptionsSidebar sidebar={sidebar} />
          </DockContext>
          <ToastList core={core} toasts={toasts} drawn={drawn} />
        </>,
      );
    });
    return () => {
      place.stop();
      root.unmount();
      unbind();
      toasts.stop();
      busy.stop();
      release();
      narrow.stop();
    };
  },
  /**
   * Has the active view show the panel of a block or of a plugin, through the
   * dock's command show_panel.
   */
  async show({ object, core }) {
    const panel: Panel = object;
    const show = core.id("blockr.dock", "show_panel");
    if (!core.commands.preflight(show, { panel })) return;
    await core.commands.run(show, { panel });
  },
  /** Shows an advanced action in the options sidebar, in place of core's dialog. */
  advanced: showAdvanced,
} satisfies FrontendModule;

/** The plugin class without its id, with its `state`, its `commands` and its `frontend`. */
export default {
  /** The dock's state, with its schema, its default and its `update`. */
  state: {
    // TypeScript gives the objects in the JSON's arrays properties that may be
    // undefined, which no Json has, so it does not take the schema for a Json,
    // though it is one.
    /** The schema of the dock's state, which the build generates from the state's types. */
    schema: schema as unknown as JsonSchema,
    /** The state of a board that holds none for the dock, with no view. */
    default: defaultState,
    /**
     * Returns the patches that keep the dock's state in step with each change
     * that the store applies, as when a block leaves the board.
     */
    update,
  },
  /** The dock's commands, which core registers under the package of the class. */
  commands: dockCommands,
  /** The frontend, which draws the page. */
  frontend,
} satisfies Omit<PluginClass, "id">;
