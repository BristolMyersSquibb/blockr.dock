// The bar across the top of the dock, which draws the navbar items in one row,
// in their order (./navbar-items.ts)
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.5#what-the-bar-holds).
// An item with nothing to show draws nothing, so it takes no room.
// The bar follows blockr.ui's design system: 48 pixels high on the surface, a
// rule under it, every control 30 pixels high, and tokens only (./index.css).
//
// The dock's own parts:
// - The logo, which turns while R evaluates a block that the dock demands
//   (./busy.ts). Its tooltip says "Computing" while it turns, and a screen
//   reader hears it from a status of its own.
// - The board's name. A click turns it into a field, which runs core's
//   command change_board with the name that the user gives. Enter
//   and leaving the field rename the board, unless the name is empty or
//   unchanged, and Escape gives up. Its tooltip names the gesture. Under the
//   board lock, the name only shows.
// - The storage plugin's controls, those that no storage item places apart
//   (./storage.ts).
// - Undo and Redo, two quiet buttons with their labels, as the storage
//   plugin's buttons beside them have, which run the store's undo() and
//   redo(), each greyed out while the store has nothing to take back or to
//   apply again. Their keys are bound on the document (./shortcuts.ts), and
//   each tooltip names its shortcut, while the button is not greyed out.
//   Both stay under the board lock, since what that lock leaves open still
//   takes undo steps.
// - The spacer, which takes the free space, so that what follows it sits at
//   the right end of the bar.
// - The views menu, with its line of tabs while the board option view_tabs is
//   on (./views-menu.tsx). The bar grows by the line, under its row.
// - The read-only pill, which shows while the board lock is on, with a
//   tooltip that says why.
// - The options button, a quiet button with its label as well, which opens the
//   options sidebar on the board options, shows them there in place of an
//   advanced action, and closes the sidebar where it shows them already
//   (./options-sidebar.tsx).
// The storage plugin's buttons, Undo, Redo and the options button are the
// Button of blockr.ui, in the bar's look (./index.css).
// Every tooltip on the bar is the Tooltip of blockr.ui, which React Aria draws
// in a portal at the end of the page's body.
// A control that takes the focus is the tooltip's trigger, so that the
// keyboard reaches the tooltip as well.
// The tooltip of a part that takes no focus, as the logo and the read-only
// pill, follows the pointer on the part itself (./tip.tsx), as does a tooltip
// whose text the bar works out as it shows, such as a label in full where the
// bar cuts it short.
// While the options sidebar is pinned, the bar makes room for it at its right
// end (./index.css).
// Core tells the user why the store refused a rename, an undo or a redo,
// through its notification board_edit_failed, which the dock shows as a toast.
//
// Besides the dock's own parts:
// - A storage item draws the storage plugin's control of its id, in its own
//   place, or nothing where the plugin gives no control of that id.
// - A link is the Link of blockr.ui, in the bar's look, which opens in a new
//   tab.
// - A menu is a quiet button with its label and the chevron, which opens a
//   menu of blockr.ui, its MenuTrigger and Menu, that holds links and further
//   menus.
//   Each link opens in a new tab, and each further menu opens beside its row,
//   through blockr.ui's SubmenuTrigger.
// - A module item loads the module that a package offers by its id, which it
//   makes with core.id() of the package and the id that the item holds, with
//   core's module(). The module meets the contract of a UI module, with
//   CoreApi in place of a host: it declares the major of core's JS API that it
//   was built against, as `export const api = 1`, and its default export has a
//   render(), which the dock calls with the item's element, CoreApi and a
//   signal. The dock aborts the signal and runs the cleanup that render()
//   returns as it takes the bar down. Where the module fails to load, declares
//   another major, or throws in render(), a warning takes its place, whose
//   tooltip names the module, and the rest of the bar works. The warning takes
//   the focus, so that the keyboard reaches its tooltip too, as the warning of
//   core's basic frontend does.
//
// On a narrow bar, the board's name and the storage plugin's controls give way
// first, by cutting their labels short, while the other items keep their
// width, so that the bar stays on one line. A label cut short shows in full as
// the tooltip, where the control has no tooltip of its own. A control reads
// whether its label is cut short as its tooltip shows, since the room that it
// has changes with the window.

import type { CoreApi, StorageControl } from "@blockr/core";
import { idText } from "@blockr/core/ids";
import { useBoard } from "@blockr/core/react";
import {
  Button,
  Focusable,
  Icon,
  Keyboard,
  Link as UiLink,
  Menu,
  MenuItem as UiMenuItem,
  MenuTrigger,
  SubmenuTrigger,
  Text,
  Tooltip,
  TooltipTrigger,
} from "@blockr/ui";
import { useCallback, useEffect, useId, useReducer, useRef, useState, useSyncExternalStore } from "react";
import type { CSSProperties, ReactElement, ReactNode } from "react";
import { ChevronDown, Lock, TriangleExclamationPoint } from "../../icons/index.ts";
import { isObject } from "../../state/index.ts";
import { API } from "./api.ts";
import type { Busy } from "./busy.ts";
import { useDock } from "./context.ts";
import { asError, errorMessage } from "./errors.ts";
import { NameField } from "./name-field.tsx";
import { holdsPart } from "./navbar-items.ts";
import type { LinkItem, MenuItem, ModuleItem, NavbarItem, PartId } from "./navbar-items.ts";
import type { OpenFolders } from "./open-folders.ts";
import { ariaShortcuts, shortcutLabel } from "./shortcuts.ts";
import type { Sidebar } from "./sidebar.ts";
import { drawnControls, runButton } from "./storage.ts";
import type { Drawn } from "./storage.ts";
import { ElementTooltip } from "./tip.tsx";
import type { Tip } from "./tip.tsx";
import { cutText } from "./tips.ts";
import { useViewTabs, Views } from "./views-menu.tsx";


export interface NavbarProps {
  readonly items: readonly NavbarItem[];
  readonly busy: Busy;
  readonly sidebar: Sidebar;
  // Whether the page runs on a Mac, where the tooltips name Mod as Command.
  readonly mac: boolean;
  readonly openFolders: OpenFolders;
}

export function Navbar({ items, busy, sidebar, mac, openFolders }: NavbarProps): ReactElement {
  const { core } = useDock();
  const storage = useStorage(core);
  const { pinned } = useSyncExternalStore(sidebar.subscribe, sidebar.state);
  // The ids of the controls that storage items place apart.
  const apart = new Set(items.flatMap((item) => (item.kind === "storage" ? [item.id] : [])));
  // Whether the views menu draws its line of tabs, under the bar's row.
  const tabs = useViewTabs(core) && holdsPart(items, "views");
  return (
    <header className="blockr-dock-bar" data-tabs={tabs ? "" : undefined} data-pushed={pinned ? "" : undefined}>
      {items.map((item) => (
        <Item
          key={item.id}
          item={item}
          storage={storage}
          apart={apart}
          busy={busy}
          sidebar={sidebar}
          mac={mac}
          openFolders={openFolders}
        />
      ))}
    </header>
  );
}

interface ItemProps {
  readonly item: NavbarItem;
  readonly storage: Drawn | undefined;
  readonly apart: ReadonlySet<string>;
  readonly busy: Busy;
  readonly sidebar: Sidebar;
  readonly mac: boolean;
  readonly openFolders: OpenFolders;
}

function Item({ item, storage, apart, busy, sidebar, mac, openFolders }: ItemProps): ReactElement | null {
  switch (item.kind) {
    case "part":
      return (
        <Part id={item.id} storage={storage} apart={apart} busy={busy} sidebar={sidebar} mac={mac} openFolders={openFolders} />
      );
    case "storage": {
      const control = storage?.failed === undefined ? storage?.controls.find((c) => c.id === item.id) : undefined;
      return control === undefined ? null : <StorageControlView control={control} mac={mac} />;
    }
    case "link":
      return <Link item={item} />;
    case "menu":
      return <LinksMenu item={item} />;
    case "module":
      return <ModuleSlot item={item} />;
  }
}

function Part({ id, storage, apart, busy, sidebar, mac, openFolders }: Omit<ItemProps, "item"> & { readonly id: PartId }): ReactElement | null {
  const { core } = useDock();
  switch (id) {
    case "logo":
      return <Logo busy={busy} />;
    case "name":
      return <BoardName />;
    case "storage":
      return <StorageControls storage={storage} apart={apart} mac={mac} />;
    case "undo_redo":
      return <UndoRedo mac={mac} />;
    case "spacer":
      return <span className="blockr-dock-bar-spacer" aria-hidden="true" />;
    case "views":
      return <Views openFolders={openFolders} />;
    case "read_only":
      return core.lock.board ? <ReadOnlyPill /> : null;
    case "options":
      return <OptionsButton sidebar={sidebar} />;
  }
}

// The squares of the logo, a 3 by 3 grid with two left out, which draw an R,
// as (column, row), in the order in which one stroke draws the R: up the
// stem, across the top, back to the middle, out the leg.
// The busy animation fades and fills them in that order, by each square's
// place, --i (./index.css).
const CELLS: readonly (readonly [number, number])[] = [
  [0, 2],
  [0, 1],
  [0, 0],
  [1, 0],
  [2, 0],
  [1, 1],
  [2, 2],
];

function Logo({ busy }: { readonly busy: Busy }): ReactElement {
  const turning = useSyncExternalStore(busy.subscribe, busy.get);
  const [logo, setLogo] = useState<HTMLSpanElement | null>(null);
  return (
    <span ref={setLogo} className={turning ? "blockr-dock-logo is-computing" : "blockr-dock-logo"}>
      <svg className="blockr-dock-logo-mark" width="20" height="20" viewBox="0 0 224 224" aria-hidden="true" focusable="false">
        {CELLS.map(([x, y], i) => (
          <rect key={i} style={{ "--i": i } as CSSProperties} x={x * 80} y={y * 80} width="64" height="64" rx="7" />
        ))}
      </svg>
      <span className="blockr-dock-visually-hidden" role="status">
        {turning ? "Computing" : ""}
      </span>
      <ElementTooltip element={logo} tip={() => (busy.get() ? "Computing" : null)} />
    </span>
  );
}

function BoardName(): ReactElement {
  const { core } = useDock();
  const board = useBoard(core);
  const [renaming, setRenaming] = useState(false);
  const locked = core.lock.board;

  if (renaming) {
    return (
      <NameField
        name={board.name}
        label="Board name"
        className="blockr-dock-bar-field"
        onSubmit={(name) => {
          // Core tells the user why the store refused the name.
          core.commands.run(core.id("blockr.core", "change_board"), { name }).catch(() => undefined);
        }}
        onDone={() => {
          setRenaming(false);
        }}
      />
    );
  }
  return (
    <ShownName
      name={board.name}
      locked={locked}
      onRename={() => {
        setRenaming(true);
      }}
    />
  );
}

// The board's name, which a click renames, or which only shows under the
// board lock.
// Its tooltip names the gesture, after the name in full where the bar cuts it
// short, as blockr.ui's design system has it.
// Under the board lock, the tooltip shows only the name in full, where the
// bar cuts it short.
function ShownName({ name, locked, onRename }: { readonly name: string; readonly locked: boolean; readonly onRename: () => void }): ReactElement {
  const [el, setEl] = useState<HTMLElement | null>(null);
  const tip = (shown: HTMLElement): Tip | null => {
    const cut = cutText(shown);
    if (locked) return cut ? name : null;
    return cut ? [{ text: name }, { text: "Click to rename", muted: true }] : "Click to rename";
  };
  if (locked) {
    return (
      <span ref={setEl} className="blockr-dock-bar-name blockr-dock-bar-shrinks">
        <span className="blockr-dock-bar-label">{name}</span>
        <ElementTooltip element={el} tip={tip} />
      </span>
    );
  }
  return (
    <>
      <button
        ref={setEl}
        type="button"
        className="blockr-dock-bar-name blockr-dock-bar-shrinks"
        aria-label={`Board name: ${name}. Rename`}
        onClick={onRename}
      >
        <span className="blockr-dock-bar-label">{name}</span>
      </button>
      <ElementTooltip element={el} tip={tip} focus />
    </>
  );
}

// The storage controls that no storage item places apart, in the storage
// plugin's order, or a warning in their place where controls() threw.
function StorageControls({
  storage,
  apart,
  mac,
}: {
  readonly storage: Drawn | undefined;
  readonly apart: ReadonlySet<string>;
  readonly mac: boolean;
}): ReactElement | null {
  if (storage === undefined) return null;
  if (storage.failed !== undefined) {
    return <Warning message={`The storage controls of ${storage.package} failed: ${storage.failed}`} />;
  }
  const shown = storage.controls.filter((control) => !apart.has(control.id));
  if (shown.length === 0) return null;
  return (
    <div className="blockr-dock-bar-storage blockr-dock-bar-shrinks">
      {shown.map((control) => (
        <StorageControlView key={control.id} control={control} mac={mac} />
      ))}
    </div>
  );
}

// A storage control, in the look of the bar:
// - A button is a quiet button with its label, greyed out while it is
//   disabled, which runs the control within the click, since the file picker
//   of core's Open opens only within the user's click.
// - A menu is a quiet button with its label and the chevron, which opens a
//   menu of blockr.ui that holds its items (StorageMenu below).
// - A status is text in the muted colour.
// The tooltip of a button and of a status is its own, where it has one, and
// otherwise its label in full, where the bar cuts the label short, as that of
// a menu is.
function StorageControlView({ control, mac }: { readonly control: StorageControl; readonly mac: boolean }): ReactElement {
  switch (control.kind) {
    case "button":
      return <StorageButton control={control} />;
    case "menu":
      return <StorageMenu control={control} mac={mac} />;
    case "status":
      return <StorageStatus control={control} />;
  }
}

// What the tooltip of a control shows: its own tooltip, or its label in full
// where the bar cuts the label short.
function controlTip(label: string, tooltip: string | undefined): (el: HTMLElement) => Tip | null {
  return (el) => tooltip ?? (cutText(el) ? label : null);
}

// A button of the storage plugin.
// A button with a tooltip of its own is the tooltip's trigger, and a button
// without one shows its label in full, where the bar cuts it short.
// React Aria shows no tooltip for a disabled button, which takes neither the
// pointer nor the focus, so the tooltip of a disabled button follows the
// pointer on a box around it (./tip.tsx), and its own tooltip describes the
// button to assistive technology.
function StorageButton({ control }: { readonly control: Extract<StorageControl, { readonly kind: "button" }> }): ReactElement {
  const { core } = useDock();
  const [button, setButton] = useState<HTMLButtonElement | null>(null);
  const [box, setBox] = useState<HTMLSpanElement | null>(null);
  const reason = useId();
  const off = control.disabled === true;
  const tip = controlTip(control.label, control.tooltip);
  const drawn = (
    <Button
      ref={setButton}
      variant="quiet"
      className="blockr-dock-bar-button blockr-dock-bar-shrinks"
      isDisabled={off}
      aria-describedby={off && control.tooltip !== undefined ? reason : undefined}
      aria-keyshortcuts={ariaShortcuts(control.shortcut)}
      onPress={() => {
        void runButton(core, control);
      }}
    >
      <span className="blockr-dock-bar-label">{control.label}</span>
    </Button>
  );
  if (!off && control.tooltip !== undefined) {
    return (
      <TooltipTrigger>
        {drawn}
        <Tooltip>{control.tooltip}</Tooltip>
      </TooltipTrigger>
    );
  }
  if (!off) {
    return (
      <>
        {drawn}
        <ElementTooltip element={button} tip={tip} focus />
      </>
    );
  }
  return (
    <span ref={setBox} className="blockr-dock-bar-disabled blockr-dock-bar-shrinks">
      {drawn}
      {control.tooltip === undefined ? null : (
        <span id={reason} hidden>
          {control.tooltip}
        </span>
      )}
      <ElementTooltip element={box} tip={tip} />
    </span>
  );
}

// A menu of the storage plugin, as a quiet button with its label and the
// chevron, which opens a menu of blockr.ui that holds its items, as the
// toolbar of core's basic frontend draws one.
// The tooltip of the button is its label in full, where the bar cuts the
// label short.
function StorageMenu({ control, mac }: { readonly control: Extract<StorageControl, { readonly kind: "menu" }>; readonly mac: boolean }): ReactElement {
  const { core } = useDock();
  const [button, setButton] = useState<HTMLButtonElement | null>(null);
  const tip = <ElementTooltip element={button} tip={controlTip(control.label, undefined)} focus />;
  return (
    <BarMenu label={control.label} className="blockr-dock-bar-shrinks" onButton={setButton} tip={tip}>
      {storageItems(core, control.items, mac)}
    </BarMenu>
  );
}

// A status of the storage plugin, text in the muted colour, which runs
// nothing.
// A status with a tooltip of its own takes the focus as the tooltip's trigger,
// with the role "button", which React Aria asks of the trigger that its
// Focusable makes, as the toolbar of core's basic frontend draws a status.
// A screen reader then names the tooltip with it.
// The tooltip of a status without one is its text in full, where the bar cuts
// the text short.
function StorageStatus({ control }: { readonly control: Extract<StorageControl, { readonly kind: "status" }> }): ReactElement {
  const [el, setEl] = useState<HTMLSpanElement | null>(null);
  if (control.tooltip !== undefined) {
    return (
      <TooltipTrigger>
        <Focusable>
          <span role="button" className="blockr-dock-bar-status blockr-dock-bar-shrinks">
            <span className="blockr-dock-bar-label">{control.text}</span>
          </span>
        </Focusable>
        <Tooltip>{control.tooltip}</Tooltip>
      </TooltipTrigger>
    );
  }
  return (
    <span ref={setEl} className="blockr-dock-bar-status blockr-dock-bar-shrinks">
      <span className="blockr-dock-bar-label">{control.text}</span>
      <ElementTooltip element={el} tip={controlTip(control.text, undefined)} />
    </span>
  );
}

// What a storage menu holds, as the items of blockr.ui's menu, as the toolbar
// of core's basic frontend lists them:
// - A button is an item that runs it, greyed out while it is disabled, with
//   its tooltip, such as why it is disabled, as the item's description, a
//   muted line below it, since React Aria's menu items take no tooltip, and
//   its shortcut at the item's right, in React Aria's Keyboard.
//   React Aria names the description and the shortcut to assistive technology.
// - A status is an item that the user cannot pick, with its tooltip as its
//   description, which the arrow keys pass over.
// - A menu is an item that opens what it holds beside its row.
function storageItems(core: CoreApi, items: readonly StorageControl[], mac: boolean): ReactElement[] {
  return items.map((item) => {
    if (item.kind === "menu") {
      return (
        <SubmenuTrigger key={item.id}>
          <UiMenuItem id={item.id} textValue={item.label}>
            {item.label}
          </UiMenuItem>
          <Menu aria-label={item.label}>{storageItems(core, item.items, mac)}</Menu>
        </SubmenuTrigger>
      );
    }
    const label = item.kind === "button" ? item.label : item.text;
    const shortcut = item.kind === "button" && item.shortcut !== undefined ? shortcutLabel(item.shortcut, mac) : undefined;
    return (
      <UiMenuItem
        key={item.id}
        id={item.id}
        textValue={label}
        isDisabled={item.kind === "status" || item.disabled === true}
        onAction={
          item.kind === "button"
            ? () => {
                void runButton(core, item);
              }
            : undefined
        }
      >
        <Text slot="label">{label}</Text>
        {item.tooltip === undefined ? null : <Text slot="description">{item.tooltip}</Text>}
        {shortcut === undefined ? null : <Keyboard>{shortcut}</Keyboard>}
      </UiMenuItem>
    );
  });
}

// A menu of links, as a quiet button with its label and the chevron, which
// opens a menu of blockr.ui that holds the links and further menus.
function LinksMenu({ item }: { readonly item: MenuItem }): ReactElement {
  return <BarMenu label={item.label}>{linkItems(item.items)}</BarMenu>;
}

// What a menu of links holds, as the items of blockr.ui's menu: a link is an
// item that opens its page in a new tab, and a menu is an item that opens what
// it holds beside its row.
function linkItems(items: readonly (LinkItem | MenuItem)[]): ReactElement[] {
  return items.map((item) =>
    item.kind === "link" ? (
      <UiMenuItem key={item.id} id={item.id} textValue={item.label} href={item.href} target="_blank" rel="noopener noreferrer">
        {item.label}
      </UiMenuItem>
    ) : (
      <SubmenuTrigger key={item.id}>
        <UiMenuItem id={item.id} textValue={item.label}>
          {item.label}
        </UiMenuItem>
        <Menu aria-label={item.label}>{linkItems(item.items)}</Menu>
      </SubmenuTrigger>
    ),
  );
}

// A menu of the bar: a quiet button with its label and the chevron, which
// opens a menu of blockr.ui below it that holds the items given, lined up with
// the button's left edge.
// React Aria closes the menu as the user picks an item, on Escape and on a
// press outside it, and gives the focus back to the button.
function BarMenu({
  label,
  className,
  onButton,
  tip,
  children,
}: {
  readonly label: string;
  // Classes of the button besides the bar's look.
  readonly className?: string;
  // Takes the button, once it is drawn.
  readonly onButton?: (button: HTMLButtonElement | null) => void;
  // The button's tooltip, where it has one.
  readonly tip?: ReactNode;
  readonly children: ReactElement[];
}): ReactElement {
  return (
    <>
      <MenuTrigger placement="bottom start">
        <Button ref={onButton} variant="quiet" className={`blockr-dock-bar-button ${className ?? ""}`}>
          <span className="blockr-dock-bar-label">{label}</span>
          <span className="blockr-dock-chevron">
            <Icon icon={ChevronDown} size={12} />
          </span>
        </Button>
        <Menu aria-label={label}>
          {children}
        </Menu>
      </MenuTrigger>
      {tip}
    </>
  );
}

// A link of the bar, the Link of blockr.ui in the look of the bar's buttons,
// which opens its page in a new tab.
function Link({ item }: { readonly item: LinkItem }): ReactElement {
  return (
    <UiLink variant="secondary" className="blockr-dock-bar-button" href={item.href} target="_blank" rel="noopener noreferrer">
      <span className="blockr-dock-bar-label">{item.label}</span>
    </UiLink>
  );
}

function UndoRedo({ mac }: { readonly mac: boolean }): ReactElement {
  const { core } = useDock();
  const { canUndo, canRedo } = useHistory(core);
  const step = (back: boolean) => {
    try {
      if (back) core.store.undo();
      else core.store.redo();
    } catch {
      // Core has told the user why the store refused it.
    }
  };
  return (
    <div className="blockr-dock-bar-steps">
      <TooltipTrigger>
        <Button
          variant="quiet"
          className="blockr-dock-bar-button"
          isDisabled={!canUndo}
          aria-keyshortcuts="Control+Z Meta+Z"
          onPress={() => {
            step(true);
          }}
        >
          Undo
        </Button>
        <Tooltip>{`Undo (${shortcutLabel("Mod+Z", mac)})`}</Tooltip>
      </TooltipTrigger>
      <TooltipTrigger>
        <Button
          variant="quiet"
          className="blockr-dock-bar-button"
          isDisabled={!canRedo}
          aria-keyshortcuts="Control+Shift+Z Meta+Shift+Z Control+Y"
          onPress={() => {
            step(false);
          }}
        >
          Redo
        </Button>
        <Tooltip>{`Redo (${shortcutLabel("Mod+Shift+Z", mac)})`}</Tooltip>
      </TooltipTrigger>
    </div>
  );
}

// The read-only pill, with today's label and tooltip, as
// read_only_navbar_ui() in R/dock-navbar.R has them, at 655e323.
// The pill takes no focus, so its tooltip follows the pointer on the pill
// itself (./tip.tsx), and the pill gives a screen reader the tooltip's text as
// its description.
function ReadOnlyPill(): ReactElement {
  const [pill, setPill] = useState<HTMLSpanElement | null>(null);
  return (
    <span ref={setPill} className="blockr-dock-bar-pill" role="status" aria-label="Read-only mode" aria-description={WHY_READ_ONLY}>
      <Icon icon={Lock} size={12} />
      <span>Read-only</span>
      <ElementTooltip element={pill} tip={() => WHY_READ_ONLY} />
    </span>
  );
}

const WHY_READ_ONLY = "Editing is disabled by this deployment.";

// The options button, which says in aria-expanded whether the sidebar shows the
// board options.
function OptionsButton({ sidebar }: { readonly sidebar: Sidebar }): ReactElement {
  const { open, advanced } = useSyncExternalStore(sidebar.subscribe, sidebar.state);
  return (
    <Button
      variant="quiet"
      className="blockr-dock-bar-button blockr-dock-bar-options"
      aria-expanded={open && advanced === null}
      aria-controls={sidebar.id}
      onPress={() => {
        sidebar.options();
      }}
    >
      Options
    </Button>
  );
}

// The element of a module item, in which the module draws, or a warning in
// its place where the module cannot draw.
function ModuleSlot({ item }: { readonly item: ModuleItem }): ReactElement {
  const { core } = useDock();
  const ref = useRef<HTMLSpanElement>(null);
  const [failure, setFailure] = useState<string | undefined>(undefined);

  useEffect(() => {
    const el = ref.current;
    if (el === null) return undefined;
    const controller = new AbortController();
    const { signal } = controller;
    // Whether the bar has gone, read afresh after each await.
    const gone = () => signal.aborted;
    let cleanup: (() => void) | undefined;
    const draw = async () => {
      const mod = navbarModule(await core.module(core.id(item.module.package, item.module.id)));
      if (gone()) return;
      const done = await mod.render({ el, core, signal });
      if (gone()) done?.();
      else cleanup = done;
    };
    draw().catch((error: unknown) => {
      if (gone()) return;
      const message = `The navbar item "${item.id}" cannot draw its module ${idText(item.module)}: ${errorMessage(error)}`;
      core.log("blockr.dock").error(new Error(message, { cause: error }));
      setFailure(message);
    });
    return () => {
      controller.abort();
      try {
        cleanup?.();
      } catch (error) {
        core.log("blockr.dock").error(asError(error));
      }
    };
  }, [core, item.id, item.module]);

  if (failure !== undefined) return <Warning message={failure} />;
  return <span ref={ref} className="blockr-dock-bar-module" data-module={idText(item.module)} />;
}

// What a module on the bar exports as its default.
interface NavbarModule {
  render(args: {
    readonly el: HTMLElement;
    readonly core: CoreApi;
    readonly signal: AbortSignal;
  }): (() => void) | undefined | Promise<(() => void) | undefined>;
}

// The module that a module item names, from what it exports, or why it cannot
// draw: it declares no major of core's JS API, another major than the dock's,
// or no default export with a render() function.
function navbarModule(exports: unknown): NavbarModule {
  if (!isObject(exports) || typeof exports.api !== "number") {
    throw new Error("It declares no major of core's JS API, as `export const api = 1`.");
  }
  if (exports.api !== API) {
    throw new Error(`It was built against major ${String(exports.api)} of core's JS API, where the dock's is ${String(API)}.`);
  }
  const mod = exports.default;
  if (!isObject(mod) || typeof mod.render !== "function") throw new Error("It has no default export with a render() function.");
  return mod as unknown as NavbarModule;
}

// A warning in the place of an item that cannot draw, whose tooltip says why.
// The warning is an image, which React Aria's Focusable lets take the focus as
// the tooltip's trigger, and whose label holds the message for a screen
// reader.
function Warning({ message }: { readonly message: string }): ReactElement {
  return (
    <TooltipTrigger>
      <Focusable>
        <span className="blockr-dock-bar-warning" role="img" aria-label={message}>
          <Icon icon={TriangleExclamationPoint} />
        </span>
      </Focusable>
      <Tooltip>{message}</Tooltip>
    </TooltipTrigger>
  );
}

// The storage controls of the app's storage plugin, which the bar draws again
// whenever the storage plugin's subscribe() calls back and as the board
// changes.
// The dock logs each problem that it finds as it reads them once, rather than
// as each drawing finds it again.
function useStorage(core: CoreApi): Drawn | undefined {
  const storage = core.plugins.storage();
  const [, redraw] = useReducer((n: number) => n + 1, 0);
  useEffect(() => {
    if (storage?.subscribe === undefined) return undefined;
    try {
      return storage.subscribe(redraw);
    } catch (error) {
      core.log("blockr.dock").error(asError(error));
      return undefined;
    }
  }, [core, storage]);
  useBoard(core);
  const drawn = drawnControls(core);
  const problem = drawn?.problem;
  useEffect(() => {
    if (problem !== undefined) core.log("blockr.dock").error(problem);
  }, [core, problem]);
  return drawn;
}

// Whether the store's history holds a step to undo and one to redo, whoever
// took them.
function useHistory(core: CoreApi): { readonly canUndo: boolean; readonly canRedo: boolean } {
  const subscribe = useCallback(
    (changed: () => void) =>
      core.store.subscribe(() => {
        changed();
      }),
    [core],
  );
  const canUndo = useSyncExternalStore(subscribe, () => core.store.canUndo());
  const canRedo = useSyncExternalStore(subscribe, () => core.store.canRedo());
  return { canUndo, canRedo };
}
