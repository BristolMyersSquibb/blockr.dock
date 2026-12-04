// The views menu, the dock's own part `views` of the bar (./navbar.tsx)
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.5#the-docks-own-parts).
// Its button opens a popover of blockr.ui below it, which React Aria draws in
// a portal at the end of the page's body.
// The popover holds a tree of blockr.ui that lists the views and folders of
// the navigation, each in the order that its `index` gives within its folder,
// with what a folder holds as the items below the folder's item
// (./views-list.ts).
// A folder opens and closes in place, by its chevron, by a press on its item,
// and by the arrow keys.
// Which folders are open stays on the screen, outside the board
// (./open-folders.ts).
// As the menu opens, the folders that hold the active view open, and the
// keyboard's focus goes to the active view's item, which shows in weight 600.
// A press on a view's item closes the menu, and then runs the dock's command
// activate_view, under every lock.
// The bar shows the active view's name on the menu's button, and a short rule
// after it sets the menu apart from the parts after it.
//
// Without the board lock, the menu also adds, renames, moves and removes views
// and folders, through the dock's commands, in its manage mode, as today's
// views menu adds, renames, reorders and removes views (view_nav_ui() in
// R/dock-view.R and inst/assets/js/view-binding.js, at 655e323):
// - The button "Manage views", below the tree, turns the menu to manage mode,
//   a dialog in the same popover, and Done turns it back.
//   Closing the popover leaves manage mode too, so that the menu opens on the
//   tree.
// - Manage mode lists the views and folders in a tree of blockr.ui as well,
//   whose items the user moves by the button that drags each, through
//   blockr.ui's useDragAndDrop, with the pointer or the keyboard
//   (./views-list.ts).
//   The tree refuses a drop of a folder into itself.
// - Each item of manage mode holds the name of its view or folder, and a
//   cross, which asks in the item before it removes the view or folder.
//   The last view has no cross, since the dock refuses to remove it.
// - A press on a name turns it into a field, which renames the view or folder
//   as the board's name on the bar renames the board (./name-field.tsx).
//   While the field shows, the tree leaves every key to the field, rather than
//   moving the focus by the arrow keys and to the item whose name starts with
//   what the user types.
// - "New view" adds a view last at the top and makes it the active view, and
//   "New folder" adds a folder last at the top.
//   Each opens its new name in a field.
// - The button "Show views as tabs" turns the board option view_tabs on and
//   off, through core's command set_option, as today's row does, closes the
//   menu, and ends on a check while the option is on.
// Escape closes the popover, but in a field or an item that asks, where it
// gives up the edit or the question alone.
//
// While the board option view_tabs is on, the views menu leaves the bar's row
// for a line of tabs under it, followed by the menu as a chevron alone, as
// today.
// The line holds a tab for each view and folder at the top of the navigation.
// A view's tab runs activate_view, and a folder's tab opens a popover with a
// tree of what the folder holds, in which a folder opens and closes as in the
// views menu, so that the line stays one row however deep the folders go.
// The line marks the active view's tab, or the tab of the folder that holds
// the active view.
// Where the tabs outgrow the line, it scrolls sideways, and it brings the
// marked tab into view as the active view changes.
// The line is the Toolbar of blockr.ui: Tab moves the focus into the line and
// out of it again, and the arrow keys move it between the tabs.
// React Aria's Toolbar leaves alone the keys that reach it from the popover of
// a folder's tab, which sits outside the line on the page.
//
// The button of the views menu has blockr.ui's tooltip, which follows the
// pointer and the focus on the button (./tip.tsx): "Views" for the chevron
// alone, or the active view's name in full, where the bar cuts the name short.
// It shows nothing while the menu is open.
// The name and the cross of an item in manage mode have blockr.ui's tooltips
// too.

import type { CommandId, CoreApi, Json } from "@blockr/core";
import { useBoard } from "@blockr/core/react";
import {
  Button,
  Dialog,
  DialogTrigger,
  Icon,
  Popover,
  Separator,
  Toolbar,
  Tooltip,
  TooltipTrigger,
  Tree,
  TreeItem,
  TreeItemContent,
  useDragAndDrop,
} from "@blockr/ui";
import { useCallback, useEffect, useLayoutEffect, useRef, useState, useSyncExternalStore } from "react";
import type { ReactElement, ReactNode, RefObject } from "react";
import { ToolbarContext, TreeContext } from "react-aria-components";
import type { DropTarget, Key } from "react-aria-components";
import { dockState } from "../../commands/index.ts";
import { Check, ChevronDown, Plus, SlidersHorizontal, X } from "../../icons/index.ts";
import { foldersHolding, inFolder } from "../../state/index.ts";
import type { DockState, Entry, FolderId, ViewId } from "../../state/index.ts";
import { runEdit, useDock } from "./context.ts";
import { NameField } from "./name-field.tsx";
import type { OpenFolders } from "./open-folders.ts";
import { ElementTooltip } from "./tip.tsx";
import { cutText } from "./tips.ts";
import { dropOn, entryOf, itemsOf, keyOf } from "./views-list.ts";
import type { Drop, Item } from "./views-list.ts";

// Whether the board option view_tabs is on, which the component that reads it
// draws again as it changes.
export function useViewTabs(core: CoreApi): boolean {
  const subscribe = useCallback(
    (changed: () => void) =>
      core.store.subscribe(() => {
        changed();
      }),
    [core],
  );
  return useSyncExternalStore(subscribe, () => core.store.board().options["blockr.dock"]?.view_tabs === true);
}

export function Views({ openFolders }: { readonly openFolders: OpenFolders }): ReactElement | null {
  const { core } = useDock();
  const board = useBoard(core);
  const state = dockState(board);
  if (state === undefined) return null;
  const tabs = board.options["blockr.dock"]?.view_tabs === true;
  // The menu keeps its place among the children as the line of tabs comes and
  // goes, so that its button keeps the focus.
  return (
    <div className="blockr-dock-bar-views" data-tabs={tabs ? "" : undefined}>
      {tabs ? <TabLine state={state} openFolders={openFolders} /> : null}
      <ViewsMenu state={state} openFolders={openFolders} tabs={tabs} />
      {tabs ? null : <span className="blockr-dock-bar-rule" aria-hidden="true" />}
    </div>
  );
}

interface ViewsMenuProps {
  readonly state: DockState;
  readonly openFolders: OpenFolders;
  // Whether the views show as a line of tabs, beside which the menu's button
  // is a chevron alone.
  readonly tabs: boolean;
}

function ViewsMenu({ state, openFolders, tabs }: ViewsMenuProps): ReactElement {
  const { core } = useDock();
  const [open, setOpen] = useState(false);
  const [managing, setManaging] = useState(false);
  const [button, setButton] = useState<HTMLButtonElement | null>(null);
  const active = state.active === null ? undefined : state.views[state.active];
  const name = active?.name ?? "Views";
  const close = () => {
    setOpen(false);
  };

  return (
    <>
      <DialogTrigger
        isOpen={open}
        onOpenChange={(next) => {
          if (next) openFolders.open(activeHolders(state));
          setManaging(false);
          setOpen(next);
        }}
      >
        <Button
          ref={setButton}
          variant="quiet"
          className={tabs ? "blockr-dock-bar-button blockr-dock-views-chevron" : "blockr-dock-bar-button blockr-dock-views-button"}
          aria-label={tabs ? "Views" : `Views: ${name}`}
        >
          {tabs ? null : <span className="blockr-dock-bar-label">{name}</span>}
          <span className="blockr-dock-chevron">
            <Icon icon={ChevronDown} size={12} />
          </span>
        </Button>
        <Popover placement="bottom end" maxHeight={MAX_HEIGHT} className="blockr-dock-views-popover">
          {managing ? (
            <Manage
              state={state}
              openFolders={openFolders}
              onDone={() => {
                setManaging(false);
              }}
            />
          ) : (
            <Listing state={state} openFolders={openFolders} root={null} label="Views" onPick={close}>
              {core.lock.board ? null : (
                <>
                  <Separator className="blockr-dock-views-divider" />
                  <Button
                    variant="quiet"
                    className="blockr-dock-views-action"
                    onPress={() => {
                      setManaging(true);
                    }}
                  >
                    <Icon icon={SlidersHorizontal} />
                    <span className="blockr-dock-views-label">Manage views</span>
                  </Button>
                  <Button
                    variant="quiet"
                    className="blockr-dock-views-action"
                    aria-pressed={tabs}
                    onPress={() => {
                      close();
                      runEdit(core, core.id("blockr.core", "set_option"), { id: core.id("blockr.dock", "view_tabs"), value: !tabs });
                    }}
                  >
                    <span className="blockr-dock-views-label">Show views as tabs</span>
                    {tabs ? (
                      <span className="blockr-dock-check">
                        <Icon icon={Check} />
                      </span>
                    ) : null}
                  </Button>
                </>
              )}
            </Listing>
          )}
        </Popover>
      </DialogTrigger>
      <ElementTooltip
        element={button}
        tip={(el) => {
          if (open) return null;
          if (tabs) return "Views";
          return cutText(el) ? name : null;
        }}
        focus
      />
    </>
  );
}

// The height that the popover of the views menu, or of a folder's tab, takes
// at most, in pixels, where the window has room for it, as the dock's
// pickers take.
const MAX_HEIGHT = 320;

interface ListingProps {
  readonly state: DockState;
  readonly openFolders: OpenFolders;
  // The folder whose views and folders the tree lists, or null for the top.
  readonly root: FolderId | null;
  // The name of the dialog and of its tree.
  readonly label: string;
  // What the dialog holds below the tree.
  readonly children?: ReactNode;
  // Closes the popover, as a press on a view picks it.
  readonly onPick: () => void;
}

// The dialog of the views menu, or of a folder's tab, which holds a tree of
// the views and folders, a view's item of which makes the view the active
// one.
// The keyboard's focus starts on the active view's item, where the tree lists
// it, and on the first item where not.
function Listing({ state, openFolders, root, label, children, onPick }: ListingProps): ReactElement {
  const { core } = useDock();
  const open = useOpenFolders(openFolders);
  const tree = useRef<HTMLDivElement>(null);
  useFocusOnDraw(tree, startKey(state, root));

  const views = (items: readonly Item[]): ReactElement[] =>
    items.map(({ entry, items: held }) => {
      const key = keyOf(entry);
      const name = nameOf(state, entry);
      const content = (
        <TreeItemContent>
          <span className="blockr-dock-views-label">{name}</span>
        </TreeItemContent>
      );
      if ("view" in entry) {
        const active = entry.view === state.active;
        return (
          <TreeItem
            key={key}
            id={key}
            textValue={name}
            // React Aria's item takes no aria-current, so the active view's
            // name says that it is the active one, for a screen reader.
            aria-label={active ? `${name}, active view` : undefined}
            data-current={active ? "" : undefined}
            onAction={() => {
              onPick();
              activate(core, state, entry.view);
            }}
          >
            {content}
          </TreeItem>
        );
      }
      return (
        <TreeItem key={key} id={key} textValue={name} hasChildItems>
          {content}
          {views(held ?? [])}
        </TreeItem>
      );
    });

  return (
    <Dialog aria-label={label} className="blockr-dock-views-dialog">
      <TreeContext value={{ ref: tree }}>
        <Tree
          aria-label={label}
          className="blockr-dock-views-tree"
          expandedKeys={expandedKeys(open)}
          onExpandedChange={(keys) => {
            setOpenFolders(state, openFolders, open, keys);
          }}
          renderEmptyState={() => <p className="blockr-dock-views-note">This folder is empty.</p>}
        >
          {views(itemsOf(state, root))}
        </Tree>
      </TreeContext>
      {children}
    </Dialog>
  );
}

interface ManageProps {
  readonly state: DockState;
  readonly openFolders: OpenFolders;
  readonly onDone: () => void;
}

// The views menu in manage mode, a dialog in the menu's popover: a tree of
// every view and folder, each with its name and its cross, and below it the
// buttons that add a view or a folder, and Done.
// An item is renamed, or asks whether to remove its view or folder, one at a
// time.
function Manage({ state, openFolders, onDone }: ManageProps): ReactElement {
  const { core } = useDock();
  const open = useOpenFolders(openFolders);
  const tree = useRef<HTMLDivElement>(null);
  useFocusOnDraw(tree, startKey(state, null));
  const [renaming, setRenaming] = useState<string | undefined>(undefined);
  const [confirming, setConfirming] = useState<string | undefined>(undefined);
  // The view or folder that a drag moves, from the moment the drag starts
  // until it ends.
  const dragging = useRef<Entry | undefined>(undefined);

  // The drop of the view or folder that a drag moves, on the target given, by
  // the board as it is now, or undefined where it lands nowhere.
  const dropAt = (target: DropTarget, moving: Entry | undefined): Drop | undefined => {
    const now = dockState(core.store.board());
    if (now === undefined || moving === undefined || target.type !== "item") return undefined;
    const entry = entryOf(target.key);
    return entry === undefined ? undefined : dropOn(now, moving, { entry, position: target.dropPosition });
  };

  const { dragAndDropHooks } = useDragAndDrop({
    getItems: (keys) => [...keys].map((key) => ({ "text/plain": String(key) })),
    getAllowedDropOperations: () => ["move"],
    onDragStart: (event) => {
      const [key] = [...event.keys];
      dragging.current = key === undefined ? undefined : entryOf(key);
      setConfirming(undefined);
    },
    onDragEnd: () => {
      dragging.current = undefined;
    },
    getDropOperation: (target) => (dropAt(target, dragging.current) === undefined ? "cancel" : "move"),
    onMove: (event) => {
      const [key] = [...event.keys];
      const moving = key === undefined ? undefined : entryOf(key);
      const drop = dropAt(event.target, moving);
      if (moving !== undefined && drop !== undefined) move(core, openFolders, moving, drop);
    },
  });

  const addView = () => {
    void applied(core, core.id("blockr.dock", "add_view"), {}).then((done) => {
      const added = done ? dockState(core.store.board())?.active : null;
      if (added !== undefined && added !== null) setRenaming(keyOf({ view: added }));
    });
  };

  const addFolder = () => {
    const before = new Set(Object.keys(state.folders));
    void applied(core, core.id("blockr.dock", "add_folder"), {}).then((done) => {
      const after = done ? Object.keys(dockState(core.store.board())?.folders ?? {}) : [];
      const added = after.find((id) => !before.has(id));
      if (added !== undefined) setRenaming(keyOf({ folder: added }));
    });
  };

  const managed = (items: readonly Item[]): ReactElement[] =>
    items.map(({ entry, items: held }) => {
      const key = keyOf(entry);
      const name = nameOf(state, entry);
      return (
        <TreeItem key={key} id={key} textValue={name} hasChildItems={held !== undefined}>
          <TreeItemContent>
            {confirming === key ? (
              <Confirm
                name={name}
                onRemove={() => {
                  setConfirming(undefined);
                  // The dialog takes the focus from the item that goes, so
                  // that the popover keeps it.
                  tree.current?.closest<HTMLElement>('[role="dialog"]')?.focus();
                  remove(core, entry);
                }}
                onCancel={() => {
                  setConfirming(undefined);
                }}
              />
            ) : (
              <Managed
                tree={tree}
                itemKey={key}
                entry={entry}
                name={name}
                renaming={renaming === key}
                removable={removable(core, entry)}
                onRename={() => {
                  setConfirming(undefined);
                  setRenaming(key);
                }}
                onRenamed={(next) => {
                  rename(core, entry, next);
                }}
                onRenameDone={() => {
                  setRenaming(undefined);
                }}
                onConfirm={() => {
                  setRenaming(undefined);
                  setConfirming(key);
                }}
              />
            )}
          </TreeItemContent>
          {held === undefined ? null : managed(held)}
        </TreeItem>
      );
    });

  return (
    <Dialog aria-label="Manage views" className="blockr-dock-views-dialog blockr-dock-views-manage">
      <TreeContext value={{ ref: tree }}>
        <Tree
          aria-label="Views"
          className="blockr-dock-views-tree"
          keyboardNavigationBehavior={renaming === undefined ? "arrow" : "tab"}
          dragAndDropHooks={dragAndDropHooks}
          expandedKeys={expandedKeys(open)}
          onExpandedChange={(keys) => {
            setOpenFolders(state, openFolders, open, keys);
          }}
        >
          {managed(itemsOf(state, null))}
        </Tree>
      </TreeContext>
      <Separator className="blockr-dock-views-divider" />
      <div className="blockr-dock-views-foot">
        <Button variant="quiet" className="blockr-dock-views-add" onPress={addView}>
          <Icon icon={Plus} />
          New view
        </Button>
        <Button variant="quiet" className="blockr-dock-views-add" onPress={addFolder}>
          <Icon icon={Plus} />
          New folder
        </Button>
        <Button variant="secondary" className="blockr-dock-views-done" onPress={onDone}>
          Done
        </Button>
      </div>
    </Dialog>
  );
}

interface ManagedProps {
  readonly tree: RefObject<HTMLDivElement | null>;
  // The key of the item that holds it.
  readonly itemKey: string;
  readonly entry: Entry;
  readonly name: string;
  readonly renaming: boolean;
  readonly removable: boolean;
  readonly onRename: () => void;
  readonly onRenamed: (name: string) => void;
  readonly onRenameDone: () => void;
  readonly onConfirm: () => void;
}

// What an item of manage mode holds besides its drag button and its chevron:
// the name of its view or folder, or the field that renames it, and its
// cross.
// Where the keyboard ends a rename, with Enter or Escape, the item's name takes
// the focus back from the field, so that the keyboard stays on the item.
function Managed({ tree, itemKey, entry, name, renaming, removable, onRename, onRenamed, onRenameDone, onConfirm }: ManagedProps): ReactElement {
  const [nameButton, setNameButton] = useState<HTMLButtonElement | null>(null);
  const refocus = useRef(false);
  const isView = "view" in entry;

  useLayoutEffect(() => {
    if (renaming || !refocus.current || nameButton === null) return;
    refocus.current = false;
    nameButton.focus();
  }, [renaming, nameButton]);

  return (
    <>
      {renaming ? (
        <NameField
          name={name}
          label={isView ? "View name" : "Folder name"}
          className="blockr-dock-views-field"
          onSubmit={onRenamed}
          onDone={() => {
            const item = itemElement(tree, itemKey);
            refocus.current = item?.contains(item.ownerDocument.activeElement) === true;
            onRenameDone();
          }}
        />
      ) : (
        <>
          <Button ref={setNameButton} variant="quiet" className="blockr-dock-views-name" onPress={onRename}>
            <span className="blockr-dock-views-label">{name}</span>
          </Button>
          <ElementTooltip
            element={nameButton}
            tip={(el) => (cutText(el) ? [{ text: name }, { text: "Click to rename", muted: true }] : "Click to rename")}
            focus
          />
        </>
      )}
      {removable ? (
        <TooltipTrigger>
          <Button variant="quiet" className="blockr-dock-views-remove" aria-label={`Remove ${name}`} onPress={onConfirm}>
            <Icon icon={X} size={12} />
          </Button>
          <Tooltip>{isView ? "Remove view" : "Remove folder"}</Tooltip>
        </TooltipTrigger>
      ) : null}
    </>
  );
}

interface ConfirmProps {
  readonly name: string;
  readonly onRemove: () => void;
  readonly onCancel: () => void;
}

// What an item holds while it asks whether to remove its view or folder, in
// the place of its name and its cross, as today's views menu asks.
// Its Remove button takes the focus, and only that button removes.
// Escape, or the focus leaving the question, as a press elsewhere moves it,
// takes the question back.
function Confirm({ name, onRemove, onCancel }: ConfirmProps): ReactElement {
  const [removeButton, setRemoveButton] = useState<HTMLButtonElement | null>(null);
  useLayoutEffect(() => {
    removeButton?.focus();
  }, [removeButton]);
  return (
    <div
      className="blockr-dock-views-confirming"
      onBlur={(event) => {
        const next = event.relatedTarget;
        if (!(next instanceof Node) || !event.currentTarget.contains(next)) onCancel();
      }}
      onKeyDown={(event) => {
        if (event.key !== "Escape") return;
        event.preventDefault();
        event.stopPropagation();
        onCancel();
      }}
    >
      <span className="blockr-dock-views-label">{`Remove “${name}”?`}</span>
      <Button ref={setRemoveButton} variant="destructive" className="blockr-dock-views-confirm" onPress={onRemove}>
        Remove
      </Button>
    </div>
  );
}

interface TabLineProps {
  readonly state: DockState;
  readonly openFolders: OpenFolders;
}

// The line of tabs under the bar, while the board option view_tabs is on.
function TabLine({ state, openFolders }: TabLineProps): ReactElement {
  const { core } = useDock();
  const line = useRef<HTMLDivElement>(null);
  const { active } = state;
  // The folder at the top that holds the active view, whose tab the line
  // marks.
  const outer = activeHolders(state).at(-1);

  useLayoutEffect(() => {
    reveal(line.current);
  }, [active, outer]);

  // The Toolbar of blockr.ui takes no ref, so the line's element comes
  // through React Aria's context of the toolbar, whose props React Aria's
  // Toolbar merges with its own.
  return (
    <ToolbarContext value={{ ref: line }}>
      <Toolbar className="blockr-dock-tabs" aria-label="Views">
        {inFolder(state, null).map((entry) =>
          "view" in entry ? (
            <button
              key={keyOf(entry)}
              type="button"
              className="blockr-dock-tab"
              aria-current={entry.view === active ? "page" : undefined}
              onClick={() => {
                activate(core, state, entry.view);
              }}
            >
              {nameOf(state, entry)}
            </button>
          ) : (
            <FolderTab key={keyOf(entry)} state={state} folder={entry.folder} current={entry.folder === outer} openFolders={openFolders} />
          ),
        )}
      </Toolbar>
    </ToolbarContext>
  );
}

interface FolderTabProps {
  readonly state: DockState;
  readonly folder: FolderId;
  // Whether the folder holds the active view.
  readonly current: boolean;
  readonly openFolders: OpenFolders;
}

// The tab of a folder, which opens a popover with a tree of what the folder
// holds, as the comment at the top of this file says.
function FolderTab({ state, folder, current, openFolders }: FolderTabProps): ReactElement {
  const [open, setOpen] = useState(false);
  const name = nameOf(state, { folder });
  return (
    <DialogTrigger
      isOpen={open}
      onOpenChange={(next) => {
        if (next) openFolders.open(activeHolders(state));
        setOpen(next);
      }}
    >
      <Button variant="quiet" className="blockr-dock-tab" aria-current={current ? "true" : undefined}>
        {name}
        <span className="blockr-dock-chevron">
          <Icon icon={ChevronDown} size={12} />
        </span>
      </Button>
      <Popover placement="bottom start" maxHeight={MAX_HEIGHT} className="blockr-dock-views-popover">
        <Listing
          state={state}
          openFolders={openFolders}
          root={folder}
          label={name}
          onPick={() => {
            setOpen(false);
          }}
        />
      </Popover>
    </DialogTrigger>
  );
}

// The folders that are open, which the component draws again as one opens or
// closes.
function useOpenFolders(openFolders: OpenFolders): ReadonlySet<FolderId> {
  return useSyncExternalStore(openFolders.subscribe, openFolders.get);
}

// The keys of the items of the folders that are open, which a tree shows
// expanded.
function expandedKeys(open: ReadonlySet<FolderId>): Set<Key> {
  return new Set([...open].map((folder) => keyOf({ folder })));
}

// Opens and closes the folders whose items a tree expands or collapses, given
// the keys of the items that it now shows expanded.
function setOpenFolders(state: DockState, openFolders: OpenFolders, open: ReadonlySet<FolderId>, keys: ReadonlySet<Key>): void {
  for (const folder of Object.keys(state.folders)) {
    const on = keys.has(keyOf({ folder }));
    if (on !== open.has(folder)) openFolders.set(folder, on);
  }
}

// The element of a tree's item, by the item's key, where the tree draws it.
function itemElement(tree: RefObject<HTMLDivElement | null>, key: string): HTMLElement | null {
  return tree.current?.querySelector<HTMLElement>(`[data-key="${CSS.escape(key)}"]`) ?? null;
}

// Gives the keyboard's focus to a tree's item as the component that holds the
// tree mounts, by the item's key, once the tree draws the item, or to none for
// null.
// React Aria draws the items of a tree only after the tree's first render, so
// the item may not be there as the component mounts.
// The tree then has an item with the focus before the user presses a button in
// an item, such as its cross.
// Otherwise, where the keyboard or a screen reader presses that button, React
// Aria moves the focus to the tree's first item, as the tree takes the focus.
function useFocusOnDraw(tree: RefObject<HTMLDivElement | null>, given: string | null): void {
  const [key] = useState(given);
  useEffect(() => {
    const root = tree.current;
    if (key === null || root === null) return undefined;
    const focus = (): boolean => {
      const item = itemElement(tree, key);
      item?.focus();
      return item !== null;
    };
    if (focus()) return undefined;
    const observer = new MutationObserver(() => {
      if (focus()) observer.disconnect();
    });
    observer.observe(root, { childList: true, subtree: true });
    return () => {
      observer.disconnect();
    };
  }, [tree, key]);
}

// The key of the item that takes the keyboard's focus as a tree opens that
// lists a folder's views and folders, or those of the top for null: the active
// view's, where the tree lists it, and the first item's where not, or null for
// a tree without items.
function startKey(state: DockState, root: FolderId | null): string | null {
  if (state.active !== null && (root === null || activeHolders(state).includes(root))) return keyOf({ view: state.active });
  const [first] = itemsOf(state, root);
  return first === undefined ? null : keyOf(first.entry);
}

// The folders that hold the active view.
function activeHolders(state: DockState): FolderId[] {
  return state.active === null ? [] : foldersHolding(state, { view: state.active });
}

// Scrolls the line of tabs sideways, and only sideways, so that its marked
// tab shows, while the page stays where it is.
function reveal(line: HTMLElement | null): void {
  if (line === null) return;
  const tab = line.querySelector<HTMLElement>("[aria-current]");
  if (tab === null) return;
  const bounds = line.getBoundingClientRect();
  const at = tab.getBoundingClientRect();
  if (at.left < bounds.left) line.scrollLeft -= bounds.left - at.left;
  else if (at.right > bounds.right) line.scrollLeft += at.right - bounds.right;
}

// Runs one of the dock's commands as an edit, and gives whether the board
// took it, where core tells the user why it refused it.
async function applied(core: CoreApi, id: CommandId, args: Readonly<Record<string, Json>>): Promise<boolean> {
  return await core.commands.run(id, args).then(
    () => true,
    () => false,
  );
}

// Makes a view the active one, unless it is already.
function activate(core: CoreApi, state: DockState, view: ViewId): void {
  if (view !== state.active) runEdit(core, core.id("blockr.dock", "activate_view"), { view });
}

function rename(core: CoreApi, entry: Entry, name: string): void {
  if ("view" in entry) runEdit(core, core.id("blockr.dock", "rename_view"), { view: entry.view, name });
  else runEdit(core, core.id("blockr.dock", "rename_folder"), { folder: entry.folder, name });
}

function remove(core: CoreApi, entry: Entry): void {
  if ("view" in entry) runEdit(core, core.id("blockr.dock", "remove_view"), { view: entry.view });
  else runEdit(core, core.id("blockr.dock", "remove_folder"), { folder: entry.folder });
}

// Whether the dock removes a view or a folder: it refuses the last view.
function removable(core: CoreApi, entry: Entry): boolean {
  return "view" in entry
    ? core.commands.preflight(core.id("blockr.dock", "remove_view"), { view: entry.view })
    : core.commands.preflight(core.id("blockr.dock", "remove_folder"), { folder: entry.folder });
}

// Moves a view or a folder where a drop lands, and opens the folder that
// takes it, so that manage mode shows it there.
function move(core: CoreApi, openFolders: OpenFolders, entry: Entry, drop: Drop): void {
  const args: Record<string, Json> =
    "view" in entry ? { view: entry.view, folder: drop.folder } : { folder: entry.folder, into: drop.folder };
  if (drop.before !== undefined) args.before = drop.before;
  const id = core.id("blockr.dock", "view" in entry ? "move_view" : "move_folder");
  if (!core.commands.preflight(id, args)) return;
  if (drop.folder !== null) openFolders.open([drop.folder]);
  runEdit(core, id, args);
}

// The name of a view or a folder.
function nameOf(state: DockState, entry: Entry): string {
  return ("view" in entry ? state.views[entry.view]?.name : state.folders[entry.folder]?.name) ?? "";
}
