// The toasts of the dock, which show every notification of CoreApi that no
// card and no panel of the active view shows, as ./notifications.ts sorts
// them, the way core's basic frontend shows its toasts
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2#proposal,
// https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.14#cores-basic-frontend).
// The toasts are those of blockr.ui, React Aria's, in a queue of the opening,
// as core's basic frontend has them:
// - The toasts sit in the window's bottom right corner, one above the other,
//   the latest lowest.
// - The first line of a toast names what its notification concerns, with the
//   package that the notification's source names. Below it, the toast shows
//   the message as text.
// - A message's toast fades after five seconds, while a warning's or an
//   error's toast stays until the user closes it. React Aria pauses the five
//   seconds of every message's toast while the pointer rests on the toasts or
//   the keyboard's focus is in them.
// - A toast goes as soon as core withdraws its notification. A toast that
//   faded or that the user closed does not come back while its notification
//   holds. The dock keeps the ids of those notifications for the opening, and
//   forgets each id once core withdraws its notification.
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

import type { Board, BoardObject, CoreApi, Notification, PluginClassId } from "@blockr/core";
import { idText } from "@blockr/core/ids";
import { useBoard } from "@blockr/core/react";
import { Button, Icon, Link, Text, Toast, ToastContent, ToastQueue, ToastRegion } from "@blockr/ui";
import type { QueuedToast } from "@blockr/ui";
import type { ReactElement } from "react";
import { dockState } from "../../commands/index.ts";
import { X } from "../../icons/index.ts";
import { places, viewOrder } from "../../state/index.ts";
import type { Panel } from "../../state/index.ts";
import { runEdit } from "./context.ts";
import type { Batch } from "./context.ts";
import { asToast, panelPlugin } from "./notifications.ts";

// How long a message's toast shows before it goes, in milliseconds, its fade
// included.
export const SHOWN_FOR = 5000;

// The toasts of one opening.
export interface Toasts {
  // The queue of the toasts, which blockr.ui's ToastRegion draws, each holding
  // its notification.
  readonly queue: ToastQueue<Notification>;
  // Stops following the notifications.
  readonly stop: () => void;
}

// Follows the notifications of CoreApi, and the board, on which the active
// view decides whether a notification about a plugin shows as a toast, given
// the plugins whose panels the dock draws.
export function createToasts(
  core: {
    readonly notifications: Pick<CoreApi["notifications"], "get" | "subscribe">;
    readonly store: Pick<CoreApi["store"], "board" | "subscribe">;
  },
  drawn: ReadonlyMap<PluginClassId, string>,
): Toasts {
  const { notifications, store } = core;
  const queue = new ToastQueue<Notification>();
  // The key of the toast of each notification that shows, by the
  // notification's id.
  const keys = new Map<string, string>();
  // The ids of the notifications whose toasts faded or that the user closed,
  // while the notifications hold.
  const gone = new Set<string>();
  let heard = notifications.get();

  // Follows the notifications that hold, on the board as it is: drops the
  // toasts of those that core withdrew and of those that a panel of the
  // active view now shows, and shows each new one that no card and no panel
  // of the active view shows.
  function update(): void {
    const board = store.board();
    const toasted = new Set(heard.filter((notification) => asToast(notification, board, drawn)).map((notification) => notification.id));
    for (const [id, key] of keys) {
      if (toasted.has(id)) continue;
      keys.delete(id);
      queue.close(key);
    }
    const holding = new Set(heard.map((notification) => notification.id));
    for (const id of gone) {
      if (!holding.has(id)) gone.delete(id);
    }
    for (const notification of heard) {
      const { id } = notification;
      if (!toasted.has(id) || gone.has(id) || keys.has(id)) continue;
      const key = queue.add(notification, {
        timeout: notification.severity === "message" ? SHOWN_FOR : undefined,
        // A toast that faded or that the user closed, rather than one that
        // the dock dropped, which no longer has its key.
        onClose: () => {
          if (keys.get(id) !== key) return;
          keys.delete(id);
          gone.add(id);
        },
      });
      keys.set(id, key);
    }
  }

  const offNotifications = notifications.subscribe((all) => {
    heard = all;
    update();
  });
  const offBoard = store.subscribe(() => {
    update();
  });
  update();

  return {
    queue,
    stop() {
      offNotifications();
      offBoard();
    },
  };
}

// What the first line of a toast names: the board object that its
// notification concerns, by the name that the page shows for it, or the board
// for none. A board object that core no longer knows goes by its id, a
// plugin's by the id of its class, as core's messages name an id.
export function concerned(
  about: BoardObject | undefined,
  core: {
    readonly options: Pick<CoreApi["options"], "registered">;
    readonly plugins: Pick<CoreApi["plugins"], "appPlugins">;
  },
  board: Board,
): string {
  if (about === undefined) return "Board";
  if ("option" in about) return `Board option "${core.options.registered().get(about.option)?.label ?? idText(about.option)}"`;
  if ("plugin" in about) return `Plugin "${core.plugins.appPlugins().get(about.plugin)?.name ?? idText(about.plugin)}"`;
  if ("stack" in about) return `Stack "${own(board.stacks, about.stack)?.name ?? about.stack}"`;
  const block = (id: string): string => `"${own(board.blocks, id)?.name ?? id}"`;
  if ("block" in about) return `Block ${block(about.block)}`;
  const link = own(board.links, about.link);
  return link === undefined ? `Link "${about.link}"` : `Link from ${block(link.from)} to ${block(link.to)}`;
}

// The package that the notification's source names, if any: the package of
// the module behind it, which made the request that R replied to, whose code
// failed, or which raised the notification.
export function sourcePackage(notification: Notification): string | undefined {
  return notification.source.module?.package;
}

// The entry of the record under the key, where the record holds one of its
// own.
function own<T>(record: Readonly<Record<string, T>>, key: string): T | undefined {
  return Object.hasOwn(record, key) ? record[key] : undefined;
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
): Batch | undefined {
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
                    runEdit(core, showing);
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
// plugin that it concerns, where it has one, and a button that closes it,
// which shows Lucide's cross.
function ToastItem({ toast, title, show }: ToastItemProps): ReactElement {
  const notification = toast.content;
  const { severity } = notification;
  const pkg = sourcePackage(notification);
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
      </ToastContent>
      <Button slot="close" variant="quiet" className="blockr-dock-toast-close">
        <Icon icon={X} size={14} />
      </Button>
    </Toast>
  );
}
