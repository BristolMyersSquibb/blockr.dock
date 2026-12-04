// The views menu's own menus, drawn as the design system's menus are
// (https://github.com/BristolMyersSquibb/blockr.ui/blob/e14e8310481e98b156871bf96669b41cb88c8435/vignettes/articles/design-system.Rmd#L1062-L1165):
// the views menu and the menu of a folder's tab (./views-menu.tsx).
// The dock draws them itself, as it did before blockr.ui gave the client
// menus, until it draws them as a tree of blockr.ui
// (https://github.com/BristolMyersSquibb/blockr.dock/issues/647).
// Every other menu of the dock is blockr.ui's, the dock's pickers and the menus
// of the bar (./picker.tsx, ./navbar.tsx), or core's, the block's menu of a
// card (./card/header.tsx).
//
// A menu is a popover, which the browser draws in the top layer, so that
// nothing on the page clips it, and which it closes as the user clicks
// outside it.
// CSS anchor positioning places it 4px below the button that opened it, lined
// up with the button's left edge, or with its right edge for a button at the
// end of a row, and above the button where the window has no room below.
// In a browser without anchor positioning, script places it so (./place.ts).
//
// A menu has rows in groups.
// Where a menu has no row to list at all, a note says why in place of its
// rows.
// A row is one of these:
// - An action, which runs as the user picks it.
//   An action may be the current pick of a set, as the active view, set in
//   weight 600, or a toggle, which ends on a check while it is on, as the
//   design system's rows show them.
// - A fold, which opens and closes in place as the user picks it, as a folder
//   does.
//   The rows that it holds follow it while it is open, one level deeper.
//   Its chevron points right while it is closed and down while it is open,
//   and every row of a group that has a fold leaves room for that chevron, so
//   that the labels line up.
//
// The keys are the design system's: the focus stays on the menu, and the row
// that the keyboard is on is the menu's active descendant.
// - The arrows move the row, from the last round to the first, and Enter and
//   Space pick it, as a click does.
// - Home and End jump to the first and the last row.
// - The pointer moves the same row.
// - ArrowRight opens a closed fold, or moves into an open one, and ArrowLeft
//   closes an open fold, or moves from a row inside a fold to the fold.
//   Enter, Space and a click open and close a fold.
// - A menu that the keyboard opened starts on its current pick, where it has
//   one, and on its first row where not.
// - Escape closes the menu, and the focus goes back to the button.
// - Tab closes the menu, and the focus moves on from the button.
// - A pick closes the menu, the focus goes back to the button, without a ring
//   after a click, and then the row runs.

import { Icon } from "@blockr/ui";
import { Fragment, useEffect, useId, useLayoutEffect, useMemo, useRef, useState } from "react";
import type { CSSProperties, KeyboardEvent, MouseEvent, ReactElement, ReactNode, RefObject, SyntheticEvent } from "react";
import { Check, ChevronDown } from "../../icons/index.ts";
import { useFloating, usePopover } from "./floating.ts";
import { menuSpot } from "./place.ts";
import type { Align, Box, Size } from "./place.ts";

export interface MenuRow {
  readonly key: string;
  readonly label: string;
  // What comes before the label, as an icon.
  readonly lead?: ReactNode;
  // Whether a divider comes before the row.
  readonly divided?: boolean;
  // Whether an action is the current pick of a set, where it is one of a set.
  readonly current?: boolean;
  // Whether a toggle is on, where the action is one.
  readonly checked?: boolean;
  // A fold, which opens and closes in place, with whether it is open and what
  // opens and closes it.
  // The rows that it holds follow it in the list while it is open, each one
  // level deeper.
  readonly fold?: { readonly open: boolean; readonly onToggle: (open: boolean) => void };
  // How many folds hold the row, 0 unless given.
  readonly depth?: number;
  // What an action runs.
  readonly onSelect?: () => void;
}

export interface MenuGroup {
  readonly key: string;
  readonly rows: readonly MenuRow[];
}

// How a menu closes: whether the focus goes back to its button, and whether a
// click closed it, after which the focus shows no ring.
export interface Closing {
  readonly restore: boolean;
  readonly pointer: boolean;
}

export interface MenuProps {
  // The button that opened the menu.
  readonly anchor: HTMLElement;
  // The menu's name, which its list takes.
  readonly label: string;
  readonly align?: Align;
  readonly groups: readonly MenuGroup[];
  // What the menu says where it has no row to list.
  readonly note?: string;
  // Whether the keyboard opened the menu.
  readonly keyboard: boolean;
  // Closes the menu.
  readonly onClose: (how: Closing) => void;
}

// The index of the row after `at`, or before it for a step of -1, from the
// last row round to the first, or the first or the last where no row is
// active.
export function stepped(at: number | null, step: 1 | -1, count: number): number {
  if (at === null) return step === 1 ? 0 : count - 1;
  return (at + step + count) % count;
}

// The index of the fold that holds the row at `at`, or -1 where no fold holds
// it.
function foldOf(rows: readonly MenuRow[], at: number): number {
  const depth = rows[at]?.depth ?? 0;
  for (let i = at - 1; i >= 0 && depth > 0; i -= 1) {
    if ((rows[i]?.depth ?? 0) < depth) return i;
  }
  return -1;
}

// Whether the browser places a menu by CSS anchor positioning.
function anchored(doc: Document): boolean {
  return doc.defaultView?.CSS.supports("position-area", "block-end") === true;
}

// The anchor name that the button which opened a menu takes, by which CSS
// places the menu.
// One menu shows at a time, since showing one closes every other.
const ANCHOR = "--blockr-dock-menu";

// Closes a menu as a click or the focus lands outside it and its button, as
// the browser closes a popover by a click outside it.
// A menu that has gone closes nothing, as where the next menu takes the focus
// before React has removed the listeners of the menu that it replaced.
function useDismiss(menu: RefObject<HTMLElement | null>, anchor: HTMLElement, close: (how: Closing) => void): void {
  useEffect(() => {
    const doc = anchor.ownerDocument;
    const outside = (target: EventTarget | null) =>
      menu.current !== null && !(target instanceof Node && (anchor.contains(target) || menu.current.contains(target)));
    const onPointerDown = (event: PointerEvent) => {
      if (outside(event.target)) close({ restore: false, pointer: true });
    };
    const onFocusIn = (event: FocusEvent) => {
      if (outside(event.target)) close({ restore: false, pointer: false });
    };
    doc.addEventListener("pointerdown", onPointerDown, true);
    doc.addEventListener("focusin", onFocusIn);
    return () => {
      doc.removeEventListener("pointerdown", onPointerDown, true);
      doc.removeEventListener("focusin", onFocusIn);
    };
  }, [menu, anchor, close]);
}

export interface MenuSurface {
  readonly align: Align;
  // Whether the keyboard opened the menu.
  readonly keyboard: boolean;
  readonly onClose: (how: Closing) => void;
}

// Shows the element of the ref as the popover of a menu, by the button that
// opened it, from before the browser paints it on, and closes it as a click or
// the focus lands outside it and its button.
// The button takes the menu's anchor name, by which CSS anchor positioning
// places the popover, and script places it where the browser has no anchor
// positioning (./place.ts).
// Safari does not focus a button that the user clicks, so the menu does, and
// the browser gives the focus back to the button as the menu closes.
// A popover of the views menu that is no menu, its manage mode, shows the same
// way (./views-menu.tsx).
export function useMenuSurface(ref: RefObject<HTMLElement | null>, anchor: HTMLElement, { align, keyboard, onClose }: MenuSurface): void {
  const [placement] = useState(() => {
    if (anchored(anchor.ownerDocument)) return null;
    return (trigger: Box, size: Size, view: Size) => menuSpot(trigger, size, view, align);
  });
  useLayoutEffect(() => {
    if (!keyboard) anchor.focus({ preventScroll: true, focusVisible: false });
    anchor.style.setProperty("anchor-name", ANCHOR);
    ref.current?.style.setProperty("position-anchor", ANCHOR);
    return () => {
      anchor.style.removeProperty("anchor-name");
    };
  }, [ref, anchor, keyboard]);
  usePopover(ref, anchor);
  useFloating(ref, anchor, placement);
  useDismiss(ref, anchor, onClose);
}

export function Menu({ anchor, label, align = "start", groups, note, keyboard, onClose }: MenuProps): ReactElement {
  const ref = useRef<HTMLDivElement>(null);
  const id = useId();
  const [active, setActive] = useState<number | null>(() => {
    if (!keyboard) return null;
    return Math.max(
      0,
      groups.flatMap((group) => group.rows).findIndex((row) => row.current === true),
    );
  });

  const listed = groups.some((group) => group.rows.length > 0);
  const shown = useMemo(() => groups.filter((group) => group.rows.length > 0), [groups]);
  const rows = shown.flatMap((group) => group.rows);
  const rowId = (i: number) => `${id}-row-${String(i)}`;
  const activeId = active !== null && active < rows.length ? rowId(active) : undefined;

  useMenuSurface(ref, anchor, { align, keyboard, onClose });
  useLayoutEffect(() => {
    ref.current?.focus({ preventScroll: true });
  }, []);

  // The active row stays in view as the arrows move it.
  useLayoutEffect(() => {
    if (activeId !== undefined) ref.current?.querySelector(`[id="${activeId}"]`)?.scrollIntoView({ block: "nearest" });
  }, [activeId]);

  const pick = (row: MenuRow, i: number, pointer: boolean) => {
    if (row.fold !== undefined) {
      setActive(i);
      row.fold.onToggle(!row.fold.open);
      return;
    }
    onClose({ restore: true, pointer });
    row.onSelect?.();
  };

  const onKeyDown = (event: KeyboardEvent<HTMLDivElement>) => {
    if (event.nativeEvent.isComposing) return;
    const row = active === null ? undefined : rows[active];
    switch (event.key) {
      case "ArrowDown":
      case "ArrowUp":
        if (rows.length > 0) setActive(stepped(active, event.key === "ArrowDown" ? 1 : -1, rows.length));
        break;
      case "Home":
      case "End":
        setActive(event.key === "Home" ? 0 : rows.length - 1);
        break;
      case "ArrowRight":
        if (row?.fold === undefined || active === null) return;
        // An open fold holds the row after it, where it holds any.
        if (!row.fold.open) row.fold.onToggle(true);
        else if ((rows[active + 1]?.depth ?? 0) > (row.depth ?? 0)) setActive(active + 1);
        break;
      case "ArrowLeft": {
        const fold = active === null ? -1 : foldOf(rows, active);
        if (row?.fold?.open === true) row.fold.onToggle(false);
        else if (fold >= 0) setActive(fold);
        else return;
        break;
      }
      case " ":
      case "Enter":
        if (row !== undefined && active !== null) pick(row, active, false);
        break;
      case "Escape":
        onClose({ restore: true, pointer: false });
        break;
      case "Tab":
        // The focus moves on from the button that opened the menu, as Tab
        // goes on from there.
        onClose({ restore: true, pointer: false });
        return;
      default:
        return;
    }
    event.preventDefault();
    event.stopPropagation();
  };

  // The index of the first row of each group among the rows shown.
  const starts = shown.map((_, g) => shown.slice(0, g).reduce((count, group) => count + group.rows.length, 0));

  // Draws a row, which leaves room for the chevron of a fold where its group
  // has a fold.
  const drawRow = (row: MenuRow, i: number, folds: boolean) => (
    <button
      id={rowId(i)}
      type="button"
      className="blockr-dock-menu-row"
      style={row.depth === undefined ? undefined : ({ "--depth": row.depth } as CSSProperties)}
      data-active={i === active ? "" : undefined}
      role={row.current !== undefined ? "menuitemradio" : row.checked !== undefined ? "menuitemcheckbox" : "menuitem"}
      tabIndex={-1}
      aria-checked={row.current ?? row.checked}
      aria-expanded={row.fold?.open}
      // The focus stays in the menu.
      onPointerDown={(event: SyntheticEvent) => {
        event.preventDefault();
      }}
      onPointerMove={() => {
        if (active !== i) setActive(i);
      }}
      onClick={(event: MouseEvent) => {
        pick(row, i, event.detail !== 0);
      }}
    >
      {row.fold !== undefined ? (
        <span className="blockr-dock-menu-fold" aria-hidden="true">
          <span className="blockr-dock-chevron">
            <Icon icon={ChevronDown} size={12} />
          </span>
        </span>
      ) : folds ? (
        <span className="blockr-dock-menu-fold" aria-hidden="true" />
      ) : null}
      {row.lead === undefined ? null : (
        <span className="blockr-dock-menu-lead" aria-hidden="true">
          {row.lead}
        </span>
      )}
      <span className="blockr-dock-menu-label">{row.label}</span>
      {row.checked === true ? (
        <span className="blockr-dock-check">
          <Icon icon={Check} />
        </span>
      ) : null}
    </button>
  );

  const drawGroup = (group: MenuGroup, g: number) => {
    const folds = group.rows.some((row) => row.fold !== undefined);
    return (
      <Fragment key={group.key}>
        {group.rows.map((row, r) => (
          <Fragment key={row.key}>
            {row.divided === true ? <hr className="blockr-dock-menu-divider" /> : null}
            {drawRow(row, (starts[g] ?? 0) + r, folds)}
          </Fragment>
        ))}
      </Fragment>
    );
  };

  return (
    <div
      ref={ref}
      popover="auto"
      className="blockr-dock-menu"
      data-align={align}
      tabIndex={-1}
      onKeyDown={onKeyDown}
      onToggle={(event) => {
        if (event.newState === "closed") onClose({ restore: false, pointer: false });
      }}
      {...(listed ? { role: "menu", "aria-label": label, "aria-activedescendant": activeId } : {})}
    >
      {listed ? shown.map(drawGroup) : <p className="blockr-dock-menu-note">{note}</p>}
    </div>
  );
}

// The props of a button that opens a menu, which it closes again where the
// menu is open, given whether the menu is open, and what opens and what closes
// it.
// The browser may close the menu as the pointer goes down on the button, which
// lies outside the menu, so the click that follows closes it rather than opens
// it again.
export function useMenuButton(open: boolean, show: (button: HTMLElement, keyboard: boolean) => void, close: () => void) {
  const pressedOpen = useRef(false);
  return {
    "aria-haspopup": "menu",
    "aria-expanded": open,
    onPointerDown: () => {
      pressedOpen.current = open;
    },
    onClick: (event: MouseEvent<HTMLElement>) => {
      // A click that the keyboard made, with Enter or Space, has no detail,
      // and no pointer went down for it.
      const keyboard = event.detail === 0;
      const wasOpen = open || (!keyboard && pressedOpen.current);
      pressedOpen.current = false;
      if (wasOpen) close();
      else show(event.currentTarget, keyboard);
    },
    onKeyDown: (event: KeyboardEvent<HTMLElement>) => {
      if (event.key !== "ArrowDown" || open) return;
      event.preventDefault();
      show(event.currentTarget, true);
    },
  } as const;
}
