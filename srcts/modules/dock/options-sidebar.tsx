// The dock's options sidebar, which the options button on the bar opens
// (./navbar.tsx), and which shows each board option that the board holds under
// its category
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.4#settings).
// It is also the dock's place for advanced actions (./advanced.ts), and shows
// one thing at a time (./sidebar.ts): the board options, titled "Board
// options", or an advanced action, titled with its board action's label.
// For an advanced action, the body holds the element in which core renders it,
// through the mount() that core handed the place, once React has finished
// drawing the element (./mounted.tsx).
// Where core renders nothing on the advanced action's target, as once the
// board no longer holds the target, the body says that it has nothing to show.
// As an advanced action opens, the focus moves into the sidebar, as it does as
// the sidebar opens.
// The board holds every board option that something on the page requires, its
// default included where nobody set one, so the sidebar shows those of the
// dock plugin's class, of every other plugin class that runs, of the renderers
// whose outputs show and of the blocks' UIs.
// It follows the board, so a board option that comes onto the board later, as
// n_rows does once a table draws, shows at once.
// It skips a board option that no loaded package defines, since core mounts no
// UI for one.
// It shows them on a locked board too, since the board lock leaves board
// options open
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.11#board-options-on-a-locked-board).
//
// The sidebar lists the categories in alphabetical order, as the
// DisclosureGroup of blockr.ui, of which the user may expand several at once.
// Each category is a Disclosure of blockr.ui, whose header's button expands
// and collapses it, and which the sidebar draws as a card, as core's Edit
// board plugin draws its sections:
// 1. A click on a category expands it in place. Core mounts the UI of each of
//    its board options with mountOption(), in the alphabetical order of their
//    labels, each on a row of its own, which a rule parts from the next.
// 2. Another click collapses it. Core ends those mounts once the category has
//    folded shut, so that a category mounts its board options only while it
//    is expanded.
// The categories that the user expanded stay expanded as the sidebar closes
// (./sidebar.ts). A button in the header expands every category, or collapses
// them all once every one is expanded. While the body scrolls, the summary of
// an expanded category stays at its top.
//
// Each category's summary shows how many board options the category holds.
// A board option for which the board holds a value other than its default has
// a Reset button by its UI, which sets the default as its value. Undo never
// takes back a board option's value, so the Reset button is the way back to
// the default.
// The sidebar works out each default as core does, from the board option's
// definition, once for each board option while the sidebar lives. A default
// that fails gives no Reset button.
// The order in which the board holds its board options is no guide, since
// core puts each default on the board once the default resolves.
// The pages put each board option on the page of its category, which today's
// sidebar opens one at a time. The accordion shows several categories at once,
// with no page to step into and back out of.
//
// As the sidebar opens, its first category takes the focus. Once the sidebar
// closes, the focus goes back to where it was as the sidebar opened, such as
// the options button, unless the user has moved it out of the sidebar.
// While the sidebar is open, the focus moves in the same way as the sidebar
// comes to show something else: the board options in place of an advanced
// action, or an advanced action in place of what it showed.
// Once the sidebar closes, the focus goes back to where it was as the sidebar
// came to show what it shows last, such as the "…" button of the card whose
// menu opened the advanced action.
// The sidebar itself takes the focus as an advanced action opens, since core
// renders the advanced action only after that.
//
// The sidebar carries over today's, at 655e323 (R/sidebar-server.R, with
// inst/assets/js/sidebar-server.js and options-sidebar.js):
// - It lies at the window's right edge, 420 pixels wide, from the top of the
//   window to its bottom, with a header as high as the bar.
// - Unpinned, it lies over the bar and the dock. Escape and a press outside it
//   close it. A press on the options button, which toggles it, does not count
//   as outside, and neither does a press on a toast or a tooltip, which lie
//   over it.
// - The pin button pins it. Pinned, it is part of the page: the bar and the
//   dock make room for it, and only its close button closes it, as blockr.ui's
//   design system has a side panel
//   (https://bristolmyerssquibb.github.io/blockr.ui/articles/design-system.html#floating).
// - Tab and Shift+Tab keep the focus inside it, pinned or not.
// A board option's UI may open an overlay of blockr.ui, such as the list of a
// select, a menu or a dialog.
// React Aria draws the overlay in a portal at the end of the page's body, so
// the overlay lies outside the sidebar.
// While it is open, React Aria names it in the aria-controls of the control
// that opened it, from which the sidebar tells an overlay that opened from
// inside it.
// While such an overlay is open, a press outside the element that the dock
// draws in counts as a press inside the sidebar. Such a press lands on the
// overlay, or on what a modal overlay lays over the page, which takes the
// press that closes the overlay.
// Escape closes such an overlay before the sidebar, which needs nothing of its
// own for it:
// - An overlay that takes the focus, as a menu or a dialog, hears the key
//   where the focus is, at the end of the page's body, so the key never
//   reaches the sidebar.
// - A select of blockr.ui keeps the focus in its field, in the sidebar, and
//   prevents the default of the Escape that closes its list, so that the key
//   closes nothing else, and the sidebar leaves such a key alone.
// The close button, Expand all and Reset are the Button of blockr.ui, and the
// pin is its ToggleButton, pressed while the sidebar is pinned, each in the
// sidebar's look (./index.css).
// The pin, the close button and Reset have the Tooltip of blockr.ui.
//
// The sidebar stays the dock's own, pinned or not, rather than blockr.ui's
// Sheet while it is unpinned.
// A sheet is modal: it darkens the page behind it and makes the page inert.
// The user then could not watch what a board option changes on the board, as
// while they turn on compact headers.
// The sidebar would also be two components, which would swap as the user pins
// or unpins it.
// Today's sidebar ends its list with the code export. That row goes, since
// code export becomes blockr.code's plugin. The sidebar shows no field for the
// board's name either, since the board's name is on the bar.

import type { Board, CoreApi, Json, Option, OptionId } from "@blockr/core";
import { idText } from "@blockr/core/ids";
import { useBoard } from "@blockr/core/react";
import {
  Button,
  Disclosure,
  DisclosureGroup,
  DisclosureHeader,
  DisclosurePanel,
  Icon,
  ToggleButton,
  Tooltip,
  TooltipTrigger,
} from "@blockr/ui";
import { useCallback, useEffect, useLayoutEffect, useRef, useState, useSyncExternalStore } from "react";
import type { ReactElement } from "react";
import { Pin, X } from "../../icons/index.ts";
import { sameJson } from "../../state/index.ts";
import { runEdit, useDock } from "./context.ts";
import { useFold } from "./fold.ts";
import { FOCUSABLE, keepFocus } from "./focus.ts";
import { Mounted } from "./mounted.tsx";
import type { ShownAdvanced, Sidebar } from "./sidebar.ts";

// The sidebar's title, as today's.
const TITLE = "Board options";

// The categories of the board options that the board holds, in alphabetical
// order, each with the ids of its board options, in the alphabetical order of
// their labels.
// Two board options of one label keep the order of their ids, by package and
// then by id, as in core's dialog of board options.
// A board option that no loaded package defines is left out.
function categories(board: Board, registered: ReadonlyMap<OptionId, Option>): ReadonlyMap<string, readonly OptionId[]> {
  const held = [...registered].filter(([id]) => heldValue(board, id) !== undefined);
  held.sort(
    ([a, x], [b, y]) =>
      x.category.localeCompare(y.category) ||
      x.label.localeCompare(y.label) ||
      a.package.localeCompare(b.package) ||
      a.id.localeCompare(b.id),
  );
  const grouped = new Map<string, OptionId[]>();
  for (const [id, { category }] of held) grouped.set(category, [...(grouped.get(category) ?? []), id]);
  return grouped;
}

// The value that the board holds for a board option, under the board option's
// package and then its id, or undefined where it holds none.
function heldValue(board: Board, id: OptionId): Json | undefined {
  const byId = Object.hasOwn(board.options, id.package) ? board.options[id.package] : undefined;
  return byId !== undefined && Object.hasOwn(byId, id.id) ? byId[id.id] : undefined;
}

export function OptionsSidebar({ sidebar }: { readonly sidebar: Sidebar }): ReactElement {
  const { core } = useDock();
  const board = useBoard(core);
  const { open, pinned, expanded, advanced } = useSyncExternalStore(sidebar.subscribe, sidebar.state);
  const grouped = categories(board, core.options.registered());
  const defaults = useDefaults(core, [...grouped.values()].flat());
  const ref = useRef<HTMLDivElement>(null);
  const title = `${sidebar.id}-title`;
  // What the sidebar shows, which the focus follows: nothing while it is
  // closed, the board options, or the opening of an advanced action.
  const shows = !open ? null : advanced === null ? "options" : advanced.key;

  // The default of each board option whose value on the board differs from
  // it, by the board option's id.
  const changed = new Map<OptionId, Json>();
  for (const [id, value] of defaults) {
    const held = heldValue(board, id);
    if (held !== undefined && !sameJson(held, value)) changed.set(id, value);
  }

  useFocus(ref, shows);
  useKeys(ref, sidebar);
  usePressOutside(ref, sidebar, open && !pinned);

  return (
    <div
      ref={ref}
      id={sidebar.id}
      className="blockr-dock-sidebar"
      role="dialog"
      aria-labelledby={title}
      tabIndex={-1}
      inert={!open}
      data-open={open ? "" : undefined}
    >
      <header className="blockr-dock-sidebar-header">
        <h2 id={title} className="blockr-dock-sidebar-title">
          {advanced === null ? TITLE : advanced.title}
        </h2>
        {advanced !== null || grouped.size === 0 ? null : <ExpandAll categories={[...grouped.keys()]} expanded={expanded} sidebar={sidebar} />}
        <TooltipTrigger>
          <ToggleButton
            className="blockr-dock-sidebar-button blockr-dock-sidebar-pin"
            aria-label="Pin sidebar"
            isSelected={pinned}
            onChange={(pin) => {
              sidebar.pin(pin);
            }}
          >
            <Icon icon={Pin} size={12} />
          </ToggleButton>
          <Tooltip>Pin</Tooltip>
        </TooltipTrigger>
        <TooltipTrigger>
          <Button
            variant="quiet"
            className="blockr-dock-sidebar-button"
            aria-label="Close sidebar"
            onPress={() => {
              sidebar.set(false);
            }}
          >
            <Icon icon={X} size={10} />
          </Button>
          <Tooltip>Close</Tooltip>
        </TooltipTrigger>
      </header>
      <div className="blockr-dock-sidebar-body">
        {advanced !== null ? (
          <AdvancedAction key={advanced.key} advanced={advanced} />
        ) : grouped.size === 0 ? (
          <p className="blockr-dock-sidebar-note">The board holds no board options.</p>
        ) : (
          <DisclosureGroup
            className="blockr-dock-sidebar-categories"
            allowsMultipleExpanded
            expandedKeys={expanded}
            onExpandedChange={(keys) => {
              for (const category of grouped.keys()) sidebar.expand(category, keys.has(category));
            }}
          >
            {[...grouped].map(([category, ids]) => (
              <Category key={category} category={category} ids={ids} expanded={expanded.includes(category)} changed={changed} />
            ))}
          </DisclosureGroup>
        )}
      </div>
    </div>
  );
}

// The button that expands every category, or collapses them all once every
// one is expanded, which says in aria-expanded whether every one is.
function ExpandAll({
  categories,
  expanded,
  sidebar,
}: {
  readonly categories: readonly string[];
  readonly expanded: readonly string[];
  readonly sidebar: Sidebar;
}): ReactElement {
  const all = categories.every((category) => expanded.includes(category));
  return (
    <Button
      variant="quiet"
      className="blockr-dock-sidebar-expand"
      aria-expanded={all}
      onPress={() => {
        for (const category of categories) sidebar.expand(category, !all);
      }}
    >
      {all ? "Collapse all" : "Expand all"}
    </Button>
  );
}

// The advanced action that the sidebar shows: the element in which core
// renders it, which stays as a pinned sidebar mounts the advanced action
// again, or the note that the sidebar has nothing to show, where core renders
// nothing on its target.
function AdvancedAction({ advanced }: { readonly advanced: ShownAdvanced }): ReactElement {
  const { mount } = advanced;
  if (mount === null) return <p className="blockr-dock-sidebar-note">Nothing to show here.</p>;
  return <Mounted mount={mount} deferred className="blockr-dock-sidebar-advanced" />;
}

interface CategoryProps {
  readonly category: string;
  // The ids of its board options, in their order.
  readonly ids: readonly OptionId[];
  readonly expanded: boolean;
  // The default of each board option whose value differs from it, by id.
  readonly changed: ReadonlyMap<OptionId, Json>;
}

// A category, whose panel holds the UI of each of its board options while the
// category is expanded, and while it folds shut (./fold.ts).
function Category({ category, ids, expanded, changed }: CategoryProps): ReactElement {
  const options = useRef<HTMLDivElement>(null);
  const folding = useFold(expanded, options) === "folding";
  return (
    <Disclosure id={category} className="blockr-dock-sidebar-category">
      <DisclosureHeader className="blockr-dock-sidebar-summary">
        <span className="blockr-dock-sidebar-summary-name">{category}</span>
        <Count n={ids.length} />
      </DisclosureHeader>
      <DisclosurePanel className="blockr-dock-sidebar-panel">
        {expanded || folding ? (
          <div ref={options} className="blockr-dock-sidebar-options">
            {ids.map((id) => (
              <OptionLine key={idText(id)} option={id} reset={changed.get(id)} />
            ))}
          </div>
        ) : null}
      </DisclosurePanel>
    </Disclosure>
  );
}

// How many board options a category holds, which a screen reader hears as
// "3 board options" after the category's name.
function Count({ n }: { readonly n: number }): ReactElement {
  return (
    <span className="blockr-dock-sidebar-count">
      <span aria-hidden="true">{n}</span>
      <span className="blockr-dock-visually-hidden">{n === 1 ? ", 1 board option" : `, ${String(n)} board options`}</span>
    </span>
  );
}

// A board option of an expanded category: the element in which core mounts
// its UI, or the renderer that the app names for it (./mounted.tsx), and its
// Reset button, where `reset` gives the default that the button sets.
// The line names the board option in `data-option` as core's messages name
// an id, as "compact of blockr.dock".
// The button leaves as the value becomes the default, so it hands the focus
// to the board option's UI first, which keeps the focus in the sidebar.
function OptionLine({ option, reset }: { readonly option: OptionId; readonly reset: Json | undefined }): ReactElement {
  const { core } = useDock();
  const mount = useCallback((el: HTMLElement) => core.mountOption(el, option), [core, option]);
  const line = useRef<HTMLDivElement>(null);
  const label = core.options.registered().get(option)?.label ?? idText(option);
  return (
    <div ref={line} className="blockr-dock-sidebar-option" data-option={idText(option)}>
      <Mounted mount={mount} className="blockr-dock-sidebar-option-ui" />
      {reset === undefined ? null : (
        <TooltipTrigger>
          <Button
            variant="quiet"
            className="blockr-dock-sidebar-reset"
            aria-label={`Reset ${label} to its default`}
            onPress={() => {
              line.current?.querySelector(".blockr-dock-sidebar-option-ui")?.querySelector<HTMLElement>(FOCUSABLE)?.focus();
              runEdit(core, core.id("blockr.core", "set_option"), { id: option, value: reset });
            }}
          >
            Reset
          </Button>
          <Tooltip>Reset to the default</Tooltip>
        </TooltipTrigger>
      )}
    </div>
  );
}

// The default of each of the board options, as its definition gives it, by
// id, once the default has resolved.
// A default that a function gives may ask R for a blockr option, so it
// resolves later. The sidebar asks for each board option's default once, for
// as long as it lives, and leaves out a default that fails.
function useDefaults(core: CoreApi, ids: readonly OptionId[]): ReadonlyMap<OptionId, Json> {
  const [resolved, setResolved] = useState<ReadonlyMap<OptionId, Json>>(() => new Map());
  const asked = useRef(new Set<OptionId>());
  useEffect(() => {
    const registered = core.options.registered();
    for (const id of ids) {
      if (asked.current.has(id)) continue;
      asked.current.add(id);
      const def = registered.get(id);
      if (def === undefined) continue;
      const given = def.default;
      void Promise.resolve(typeof given === "function" ? given(core) : given).then(
        (value) => {
          setResolved((before) => new Map(before).set(id, value));
        },
        () => undefined,
      );
    }
  });
  return resolved;
}

// Gives the sidebar's first category the focus as the sidebar opens, or the
// sidebar itself where its body holds nothing that takes the focus yet.
// It does the same as the sidebar comes to show something else, which
// `shows` names, or which is null while the sidebar is closed.
// It gives the focus back to where it was as the sidebar closes, as the
// comment at the top of this file says.
function useFocus(ref: { readonly current: HTMLElement | null }, shows: string | number | null): void {
  // Where the focus was as the sidebar came to show what it shows.
  const before = useRef<Element | null>(null);

  useLayoutEffect(() => {
    const root = ref.current;
    if (root === null) return;
    const doc = root.ownerDocument;
    if (shows !== null) {
      const active = doc.activeElement;
      if (active === null || !root.contains(active)) before.current = active;
      const first = root.querySelector(".blockr-dock-sidebar-body")?.querySelector<HTMLElement>(FOCUSABLE);
      (first ?? root).focus();
      return;
    }
    const back = before.current;
    before.current = null;
    // Where the sidebar held the focus, it is in the sidebar still, or
    // nowhere, as where the sidebar has turned inert.
    const active = doc.activeElement;
    const held = active === null || active === doc.body || root.contains(active);
    if (held && back instanceof HTMLElement && back.isConnected) back.focus();
  }, [ref, shows]);
}

// Hears Escape, and Tab and Shift+Tab, in the sidebar.
// It listens on the sidebar's element itself, rather than through React,
// since the UIs of board options draw in React roots of their own.
function useKeys(ref: { readonly current: HTMLElement | null }, sidebar: Sidebar): void {
  useEffect(() => {
    const root = ref.current;
    if (root === null) return undefined;
    const onKey = (event: KeyboardEvent): void => {
      if (event.defaultPrevented) return;
      if (event.key === "Tab") {
        keepFocus(root, event);
        return;
      }
      if (event.key !== "Escape" || sidebar.state().pinned) return;
      sidebar.set(false);
      event.preventDefault();
    };
    root.addEventListener("keydown", onKey);
    return () => {
      root.removeEventListener("keydown", onKey);
    };
  }, [ref, sidebar]);
}

// Whether an overlay that a control in the sidebar opened is open: an element
// outside the sidebar that a control in the sidebar names in aria-controls
// while the control is expanded, as React Aria names the list of a select,
// a menu and a dialog.
function overlayOpen(root: HTMLElement): boolean {
  const doc = root.ownerDocument;
  return [...root.querySelectorAll('[aria-expanded="true"][aria-controls]')].some((control) =>
    (control.getAttribute("aria-controls") ?? "").split(" ").some((id) => {
      const overlay = id === "" ? null : doc.getElementById(id);
      return overlay !== null && !root.contains(overlay);
    }),
  );
}

// Closes the sidebar on a press outside it, while `armed`.
// A press on the options button, which names the sidebar in aria-controls, on
// a toast or on a tooltip, does not count as outside.
// Neither does a press outside the element that the dock draws in, while an
// overlay of the sidebar is open, as the comment at the top of this file says.
// The sidebar is a child of that element.
function usePressOutside(ref: { readonly current: HTMLElement | null }, sidebar: Sidebar, armed: boolean): void {
  useEffect(() => {
    const root = ref.current;
    if (root === null || !armed) return undefined;
    const doc = root.ownerDocument;
    const page = root.parentElement ?? doc.body;
    const onPress = (event: PointerEvent): void => {
      const target = event.target;
      if (!(target instanceof Element) || root.contains(target)) return;
      if (target.closest(`[aria-controls="${sidebar.id}"], .blockr-dock-toasts, [role="tooltip"]`) !== null) return;
      if (!page.contains(target) && overlayOpen(root)) return;
      sidebar.set(false);
    };
    doc.addEventListener("pointerdown", onPress, true);
    return () => {
      doc.removeEventListener("pointerdown", onPress, true);
    };
  }, [ref, sidebar, armed]);
}
