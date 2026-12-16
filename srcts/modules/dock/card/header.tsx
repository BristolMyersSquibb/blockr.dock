// The header of a block's card, in one row, as the design system's "Dock
// header" has it
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.7#the-header):
// 1. Core's block icon of the block's class, 32px, or 20px in a compact
//    header
//    (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.8#the-block-icon-and-the-status-dot).
//    Core's status dot of the block sits on the block icon's lower right
//    corner, as on the DAG's nodes.
//    Core draws both with their tooltips.
//    The block icon's tooltip names the class, with the package of its
//    registry id as a badge, and the dot's says what the block's status means.
//    The tooltips are blockr.ui's, so the block icon and the dot take the
//    focus, and the keyboard reaches their tooltips too.
// 2. The block's name, which wraps to a second line and is cut after it.
//    A double-click on it turns it into a field that holds the name, selected.
//    Enter or a click elsewhere runs core's command change_block with the new
//    name, Escape keeps the name, and an empty name, or one of spaces alone,
//    is refused on Enter and dropped on a click elsewhere.
//    Where the keyboard ends the rename, the focus goes to the "…" button,
//    since the name takes no focus.
//    Its tooltip names the gesture that renames it, after the whole name where
//    the header cuts it off, as the design system's "Renaming in place" has
//    it.
//    The name takes no focus, so its tooltip follows the pointer on the name
//    itself (../tip.tsx), and a screen reader reads the whole name as the
//    heading's text.
//    Rename in the block's menu is core's, which shows a field with the name
//    in the menu.
// 3. The Controls toggle, once the block's UI has drawn anything, the
//    Preview toggle and the padlock, each a bare 24px tool with its name as
//    its tooltip and label.
//    Each is the ToggleButton of blockr.ui, in the header's look (./card.css),
//    with the Tooltip of blockr.ui.
//    A toggle runs the dock's command set_sections with the block's new set of
//    sections, and is pressed while its section shows.
//    The padlock shows whether the board lock leaves the block open to
//    readers, from the block's `locked`, closed for true or null and open for
//    false, and is pressed while the block is open.
//    A click on a closed padlock sets the block's `locked` to false through
//    change_block, and one on an open padlock sets it to null.
// 4. The "…" button, which opens the block's menu of board actions on a
//    press, or on ArrowDown while it has the keyboard's focus
//    (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.7#the-menu).
//    The button is the Button of blockr.ui, with the Tooltip of blockr.ui,
//    "More actions", which React Aria hides as the button is pressed.
//    The menu is core's: the button opens it with core.boardActions.menu() on
//    the block, at the button. So the menu offers what every menu of the block
//    offers, the board actions that other plugins register included, such as
//    the DAG's Copy and Cut
//    (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.16#the-menus-of-board-objects).
//    Core draws the menu with blockr.ui's components, in a portal at the end of
//    the page's body, runs what the user picks in it, and gives the focus back
//    to the button as the menu closes.
//    The button says in aria-haspopup that it opens a menu, and in
//    aria-expanded whether the menu is open, as the WAI-ARIA menu button has
//    it (https://www.w3.org/WAI/ARIA/apg/patterns/menu-button/).
//    Core calls the closed() that the button hands menu() as the menu closes.
//    While the menu is open, the button keeps the fill that a hover gives it
//    (./card.css).
//    The menu's quick actions show in the menu, as Append block's, and its
//    advanced actions in the dock's options sidebar (../advanced.ts).
// Under the board lock, the header has no toggle and no padlock, and its name
// starts no rename, since no command changes them there.
// Core's menu then offers only the board actions that the board lock leaves,
// of core's Copy block ID alone.

import type { Block, BlockId } from "@blockr/core";
import { BlockIcon, StatusDot } from "@blockr/core/components";
import { Button, Icon, ToggleButton, Tooltip, TooltipTrigger } from "@blockr/ui";
import { useEffect, useId, useRef, useState } from "react";
import type { ReactElement, ReactNode, RefObject } from "react";
import { SECTIONS } from "../../../commands/index.ts";
import { Ellipsis, Eye, Lock, LockOpen, SlidersHorizontal } from "../../../icons/index.ts";
import type { Section } from "../../../state/index.ts";
import { runEdit, useDock } from "../context.ts";
import { ElementTooltip } from "../tip.tsx";

const GESTURE = "Double-click to edit";

export function Header({
  id,
  block,
  sections,
  drawn,
  compact,
}: {
  id: BlockId;
  block: Block;
  // The sections that the card shows.
  sections: readonly Section[];
  // Whether the block's UI has drawn anything.
  drawn: boolean;
  // Whether the header is compact, as the board option compact says.
  compact: boolean;
}): ReactElement {
  const { core } = useDock();
  const locked = core.lock.board;
  const [renaming, setRenaming] = useState(false);
  // The "…" button, once it is drawn.
  const menuButton = useRef<HTMLButtonElement | null>(null);
  const open = block.locked === false;

  const toggle = (section: Section) => {
    const shown = sections.includes(section) ? sections.filter((each) => each !== section) : [...sections, section];
    runEdit(core, core.id("blockr.dock", "set_sections"), {
      block: id,
      sections: SECTIONS.filter((each) => shown.includes(each)),
    });
  };
  const rename = () => {
    setRenaming(true);
  };

  return (
    <header className="blockr-card-header">
      <span className="blockr-card-block-icon-frame">
        <BlockIcon core={core} registryId={block.registry_id} size={compact ? 20 : 32} tooltip />
        <StatusDot core={core} block={id} className="blockr-card-dot" />
      </span>
      <div className="blockr-card-title">
        {renaming ? (
          <NameField
            name={block.name}
            onCommit={(name) => {
              runEdit(core, core.id("blockr.core", "change_block"), { id, name });
            }}
            onDone={(restore) => {
              setRenaming(false);
              if (restore) menuButton.current?.focus({ preventScroll: true });
            }}
          />
        ) : (
          <Name name={block.name} editable={!locked} onRename={rename} />
        )}
      </div>
      <div className="blockr-card-tools">
        {locked ? null : (
          <>
            {drawn ? (
              <Tool
                label="Controls"
                pressed={sections.includes("inputs")}
                onPress={() => {
                  toggle("inputs");
                }}
              >
                <Icon icon={SlidersHorizontal} />
              </Tool>
            ) : null}
            <Tool
              label="Preview"
              pressed={sections.includes("outputs")}
              onPress={() => {
                toggle("outputs");
              }}
            >
              <Icon icon={Eye} />
            </Tool>
            <Tool
              label={open ? "Open to readers" : "Locked for readers"}
              pressed={open}
              onPress={() => {
                runEdit(core, core.id("blockr.core", "change_block"), { id, locked: open ? null : false });
              }}
            >
              <Icon icon={open ? LockOpen : Lock} />
            </Tool>
          </>
        )}
        <MenuButton button={menuButton} id={id} />
      </div>
    </header>
  );
}

// Whether an element cuts off what it holds.
function cutOff(el: HTMLElement): boolean {
  return el.scrollHeight > el.clientHeight + 1 || el.scrollWidth > el.clientWidth + 1;
}

// The name, with its tooltip, as the comment at the top of this file says.
// Under the board lock, the tooltip shows only the whole name, where the
// header cuts it off.
function Name({ name, editable, onRename }: { name: string; editable: boolean; onRename: () => void }): ReactElement {
  const [heading, setHeading] = useState<HTMLHeadingElement | null>(null);
  return (
    <>
      <h3 ref={setHeading} className="blockr-card-name" data-editable={editable ? "" : undefined} onDoubleClick={editable ? onRename : undefined}>
        {name}
      </h3>
      <ElementTooltip
        element={heading}
        tip={(el) => {
          const cut = cutOff(el);
          if (!editable) return cut ? name : null;
          return cut ? [{ text: name }, { text: GESTURE, muted: true }] : GESTURE;
        }}
      />
    </>
  );
}

function NameField({
  name,
  onCommit,
  onDone,
}: {
  name: string;
  onCommit: (name: string) => void;
  // Ends the rename, and gives the focus back to the "…" button where the
  // keyboard ended it.
  onDone: (restore: boolean) => void;
}): ReactElement {
  const [value, setValue] = useState(name);
  const [refused, setRefused] = useState(false);
  const field = useRef<HTMLInputElement>(null);
  const ended = useRef(false);
  const error = useId();

  // The field takes the focus, with the name selected, once React has drawn
  // it.
  useEffect(() => {
    field.current?.focus({ preventScroll: true });
    field.current?.select();
  }, []);

  const end = (commit: boolean, restore: boolean) => {
    if (ended.current) return;
    ended.current = true;
    const given = value.trim();
    if (commit && given !== name) onCommit(given);
    onDone(restore);
  };

  return (
    <div className="blockr-card-name-edit">
      <input
        ref={field}
        className="blockr-card-name-field"
        aria-label="Block name"
        aria-invalid={refused}
        aria-describedby={refused ? error : undefined}
        value={value}
        onChange={(event) => {
          setValue(event.target.value);
          if (event.target.value.trim() !== "") setRefused(false);
        }}
        onKeyDown={(event) => {
          if (event.key === "Enter") {
            event.preventDefault();
            if (value.trim() === "") setRefused(true);
            else end(true, true);
          } else if (event.key === "Escape") {
            event.preventDefault();
            event.stopPropagation();
            end(false, true);
          }
        }}
        onBlur={() => {
          end(value.trim() !== "", false);
        }}
      />
      {refused ? (
        <div id={error} className="blockr-card-name-error">
          A block needs a name
        </div>
      ) : null}
    </div>
  );
}

// A toggle of the header, pressed while `pressed`, whose press runs `onPress`
// rather than turning it itself, since the board says whether it is pressed.
function Tool({
  label,
  pressed,
  onPress,
  children,
}: {
  label: string;
  pressed: boolean;
  onPress: () => void;
  children: ReactNode;
}): ReactElement {
  return (
    <TooltipTrigger>
      <ToggleButton className="blockr-card-tool" aria-label={label} isSelected={pressed} onChange={onPress}>
        {children}
      </ToggleButton>
      <Tooltip>{label}</Tooltip>
    </TooltipTrigger>
  );
}

// The "…" button, which opens core's menu of board actions on the block, as
// the comment at the top of this file says.
function MenuButton({ button, id }: { readonly button: RefObject<HTMLButtonElement | null>; readonly id: BlockId }): ReactElement {
  const { core } = useDock();
  const [expanded, setExpanded] = useState(false);
  const openMenu = () => {
    const el = button.current;
    if (el === null) return;
    // Core calls closed() within menu() if menu() opens no menu. If the
    // button's menu is open already, core closes that menu within menu() too,
    // and calls the closed() of the call that opened it. So the button says
    // that its menu is open once menu() has returned, unless the closed() of
    // this call has run by then.
    let closedAlready = false;
    core.boardActions.menu(
      { block: id },
      {
        el,
        anchor: el.getBoundingClientRect(),
        closed: () => {
          closedAlready = true;
          setExpanded(false);
        },
      },
    );
    setExpanded(!closedAlready);
  };
  return (
    <TooltipTrigger>
      <Button
        ref={button}
        variant="quiet"
        className="blockr-card-tool"
        aria-label="More actions"
        aria-haspopup="menu"
        aria-expanded={expanded}
        onPress={openMenu}
        onKeyDown={(event) => {
          if (event.key === "ArrowDown") {
            event.preventDefault();
            openMenu();
          } else {
            event.continuePropagation();
          }
        }}
      >
        <Icon icon={Ellipsis} />
      </Button>
      <Tooltip>More actions</Tooltip>
    </TooltipTrigger>
  );
}
