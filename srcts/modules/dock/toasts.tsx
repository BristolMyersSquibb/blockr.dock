// The toasts of the dock, which show every notification of CoreApi that no
// card and no panel of the active view shows, as ./notifications.ts sorts
// them, the way core's basic frontend shows its toasts
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2#proposal,
// https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#cores-basic-frontend).
// The toasts are core's: createToasts() of `@blockr/core/components` makes
// them for the opening, in a queue of blockr.ui's.
// They take the dock's rule for which notifications show as toasts, asToast()
// of ./notifications.ts, and apply it on the board as it is.
// The dock has them apply the rule again as the board changes, since the
// active view decides whether a notification about a plugin shows as a toast.
// Core's toasts time each toast.
// A toast that faded or that the user closed does not come back while its
// notification holds.
// The dock draws the toasts with blockr.ui's ToastRegion, React Aria's:
// - The toasts sit in the window's bottom right corner, one above the other,
//   the latest lowest.
// - The first line of a toast names what its notification concerns, as
//   concerned() of `@blockr/core/components` names it.
//   The line also names the package that the notification's source names.
//   Below it, the toast shows the message as text.
// - The toast of a notification about a plugin whose panel the dock draws
//   shows while the active view holds no panel of the plugin
//   (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.4#places-besides-the-panel).
//   Its link "Show panel" makes the first view of the navigation that holds
//   the panel the active one and shows the panel there. Where no view holds
//   the panel, the link shows it in the active view, which adds it at the
//   default place, as the dock's command show_panel does.
//   The toast goes once the active view holds the panel, since the panel's
//   tab then shows a dot (./dock.tsx). It comes back, as the latest toast and
//   with its five seconds anew for a message, where the active view changes
//   to one that holds no panel of the plugin, unless it faded or the user
//   closed it before.
//   On a locked board, where no view holds the panel, the toast has no link,
//   since a locked dock adds no panel.
// - The toast of core's request to reload the page offers a button that
//   reloads the page.
//   The dock tells that request apart with isReload() of
//   `@blockr/core/components`.
// - A message's toast is a status, and a warning's or an error's is an alert,
//   which a screen reader reads out at once.
// - The region of the toasts sits one above the overlays of blockr.ui, so
//   that a modal that a plugin opens covers no toast. React Aria leaves the
//   region within reach while a modal makes the rest of the page inert, so
//   the user can still close a toast, and F6 moves the focus to the toasts.
// - The stylesheet draws an error's toast and a warning's in the message style
//   of blockr.ui's design system (./index.css). The design system gives a
//   message no colour, since blue means "on" there, so a message's toast is
//   neutral.

import type { Board, CommandCall, CoreApi, Notification, PluginClassId } from "@blockr/core";
import { concerned, createToasts, isReload } from "@blockr/core/components";
import type { Toasts } from "@blockr/core/components";
import { runCommand, useBoard } from "@blockr/core/react";
import { Button, Icon, Link, Text, Toast, ToastContent, ToastRegion } from "@blockr/ui";
import type { QueuedToast } from "@blockr/ui";
import type { ReactElement } from "react";
import { dockState } from "../../commands/index.ts";
import { X } from "../../icons/index.ts";
import { places, viewOrder } from "../../state/index.ts";
import type { Panel } from "../../state/index.ts";
import { asToast, panelPlugin } from "./notifications.ts";

// Starts the toasts of one opening, given the plugins whose panels the dock
// draws.
// They are core's toasts of the notifications that show as toasts on the
// board as it is, and they apply the dock's rule again as the board changes.
// Their stop() stops following the board as well.
export function startToasts(
  core: {
    readonly notifications: Pick<CoreApi["notifications"], "get" | "subscribe">;
    readonly store: Pick<CoreApi["store"], "board" | "subscribe">;
  },
  drawn: ReadonlyMap<PluginClassId, string>,
): Toasts {
  const toasts = createToasts(core.notifications, (notification) => asToast(notification, core.store.board(), drawn));
  const off = core.store.subscribe(() => {
    toasts.update();
  });
  return {
    ...toasts,
    stop() {
      off();
      toasts.stop();
    },
  };
}

// The commands that show the plugin's panel, which the link of a toast runs as
// one step: they make the first view of the navigation that holds the panel
// the active one, where it is not, and show the panel there, or, where no view
// holds the panel, show it in the active view, which adds it at the default
// place.
// They are the dock's commands activate_view and show_panel, neither of which
// takes an undo step, so the step takes none.
// Where no view holds the panel and show_panel fails its preflight, as on a
// locked board, the dock cannot show the panel, so the toast has no link.
export function panelShowing(
  board: Board,
  plugin: PluginClassId,
  core: { readonly id: CoreApi["id"]; readonly commands: Pick<CoreApi["commands"], "preflight"> },
): readonly CommandCall[] | undefined {
  const state = dockState(board);
  if (state === undefined) return undefined;
  // The args hold the plugin's Id as JSON holds an id: a plain object of the
  // package and the id.
  const panel: Panel = { plugin };
  const showPanel = core.id("blockr.dock", "show_panel");
  const show = { id: showPanel, args: { panel } };
  const view = viewOrder(state).find((id) => {
    const held = state.views[id];
    return held !== undefined && places(held.grid, panel);
  });
  if (view === undefined) return core.commands.preflight(showPanel, { panel }) ? [show] : undefined;
  return view === state.active ? [show] : [{ id: core.id("blockr.dock", "activate_view"), args: { view } }, show];
}

export interface ToastListProps {
  readonly core: CoreApi;
  readonly toasts: Toasts;
  // The app's plugins whose class has a `ui`, each with its name, whose panels
  // the dock draws.
  readonly drawn: ReadonlyMap<PluginClassId, string>;
}

// The toasts, in blockr.ui's ToastRegion, which draws them one above the other
// in the window's bottom right corner, the latest lowest, and nothing while
// none shows.
// The toasts follow the board, so that a block renamed while its toast shows
// goes by its new name there.
export function ToastList({ core, toasts, drawn }: ToastListProps): ReactElement {
  const board = useBoard(core);
  return (
    <ToastRegion queue={toasts.queue} className="blockr-dock-toasts">
      {({ toast }) => {
        const plugin = panelPlugin(toast.content, drawn);
        const showing = plugin === undefined ? undefined : panelShowing(board, plugin, core);
        return (
          <ToastItem
            toast={toast}
            title={concerned(toast.content.about, core, board)}
            show={
              showing === undefined
                ? undefined
                : () => {
                    void runCommand(core, showing);
                  }
            }
          />
        );
      }}
    </ToastRegion>
  );
}

interface ToastItemProps {
  readonly toast: QueuedToast<Notification>;
  readonly title: string;
  // Shows the panel of the plugin that the notification concerns, where the
  // toast has a link that shows it.
  readonly show: (() => void) | undefined;
}

// A toast, blockr.ui's Toast: what its notification concerns, with the package
// that its source names, its message, the link that shows the panel of the
// plugin that it concerns, where it has one, the button that reloads the page,
// where core asks for that, and a button that closes it, which shows Lucide's
// cross.
function ToastItem({ toast, title, show }: ToastItemProps): ReactElement {
  const notification = toast.content;
  const { severity } = notification;
  const pkg = notification.source.module?.package;
  return (
    <Toast toast={toast} className="blockr-dock-toast" data-severity={severity}>
      <ToastContent role={severity === "message" ? "status" : undefined} className="blockr-dock-toast-text">
        <Text slot="title" elementType="p" className="blockr-dock-toast-title">
          {title}
          {pkg === undefined ? null : <span className="blockr-dock-toast-package"> · {pkg}</span>}
        </Text>
        <Text slot="description" elementType="p" className="blockr-dock-toast-message">
          {notification.message}
        </Text>
        {show === undefined ? null : (
          <Link variant="secondary" className="blockr-dock-toast-link" onPress={show}>
            Show panel
          </Link>
        )}
        {isReload(notification) ? (
          <Button
            variant="secondary"
            className="blockr-dock-toast-reload"
            onPress={() => {
              window.location.reload();
            }}
          >
            Reload
          </Button>
        ) : null}
      </ToastContent>
      <Button slot="close" variant="quiet" className="blockr-dock-toast-close">
        <Icon icon={X} size={14} />
      </Button>
    </Toast>
  );
}
