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
//    A double-click on it, or Rename in the menu, turns it into a field that
//    holds the name, selected.
//    Enter or a click elsewhere runs core's command change_block with the new
//    name, Escape keeps the name, and an empty name, or one of spaces alone,
//    is refused on Enter and dropped on a click elsewhere.
//    Its tooltip names the gesture that renames it, after the whole name where
//    the header cuts it off, as the design system's "Renaming in place" has
//    it.
//    The name takes no focus, so its tooltip follows the pointer on the name
//    itself (../tip.tsx), and a screen reader reads the whole name as the
//    heading's text.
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
// 4. The "…" button, which opens the block's menu on a press, or on ArrowDown
//    while it has the keyboard's focus.
//    The button and the menu are blockr.ui's, its MenuTrigger, Button, Menu,
//    MenuItem and MenuSection, and React Aria draws the menu in a portal
//    at the end of the page's body, below the button and lined up with its
//    right end.
//    The button's tooltip, "More actions", is blockr.ui's too, which React
//    Aria hides as the button is pressed and as the focus moves into the
//    menu.
//    The menu holds Rename, Append block, Copy block ID, with the id as meta
//    text, and, after a divider, Remove block, with the bin icon.
//    React Aria closes the menu as the user picks an item, on Escape and on a
//    press elsewhere, and gives the focus back to the button.
//    React Aria keeps the rest of the page inert while the menu is open, and
//    frees it in the cleanup of an effect once the menu has gone.
//    So the name field that Rename shows takes the focus in an effect of its
//    own, as React Aria's autoFocus does. React runs that effect after the
//    cleanup.
//    Copy block ID copies within the click that picks it, which the
//    document's copy command needs (./clipboard.ts).
//    Append block opens the dock's "+" menu at the same button
//    (./classes.tsx).
//    The "+" menu is one of the dock's pickers, drawn with blockr.ui's
//    components (../picker.tsx).
//    Its search takes the focus as React Aria's autoFocus does, once React Aria
//    has freed the page.
//    As the "+" menu closes, React Aria returns the focus to the element that
//    had it as the menu opened.
//    That was the item Append block, which has gone by then, so the focus lands
//    on the page's body.
// Under the board lock, the header has no toggle and no padlock, its name
// starts no rename, and its menu holds Copy block ID alone, since no command
// changes the rest there.

import type { Block, BlockId, RegistryEntry } from "@blockr/core";
import { BlockIcon, StatusDot } from "@blockr/core/components";
import { Button, Icon, Menu, MenuItem, MenuSection, MenuTrigger, Text, ToggleButton, Tooltip, TooltipTrigger } from "@blockr/ui";
import { useEffect, useId, useRef, useState } from "react";
import type { ReactElement, ReactNode } from "react";
import { SECTIONS } from "../../../commands/index.ts";
import { Ellipsis, Eye, Lock, LockOpen, SlidersHorizontal, Trash } from "../../../icons/index.ts";
import type { Section } from "../../../state/index.ts";
import { runEdit, useDock } from "../context.ts";
import { Picker } from "../picker.tsx";
import { ElementTooltip } from "../tip.tsx";
import { classGroups } from "./classes.tsx";
import { copyText } from "./clipboard.ts";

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
  const [menuButton, setMenuButton] = useState<HTMLButtonElement | null>(null);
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
              if (restore) menuButton?.focus({ preventScroll: true });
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
        <MenuButton button={menuButton} onButton={setMenuButton} id={id} block={block} onRename={rename} />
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

  // The field takes the focus in an effect, rather than as it mounts.
  // So it takes the focus after Rename in the block's menu too, since React
  // Aria has freed the page by then, as the comment at the top of this file
  // says.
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

// The "…" button and the block's menu, as the comment at the top of this file
// says.
function MenuButton({
  button,
  onButton,
  id,
  block,
  onRename,
}: {
  // The button, once it is drawn, which `onButton` takes.
  button: HTMLButtonElement | null;
  onButton: (el: HTMLButtonElement | null) => void;
  id: BlockId;
  block: Block;
  onRename: () => void;
}): ReactElement {
  const { core, plugin } = useDock();
  const [open, setOpen] = useState(false);
  // Whether the "+" menu is open.
  const [plus, setPlus] = useState(false);

  const copy = () => {
    void copyText(button?.ownerDocument ?? document, id).then((copied) => {
      if (!copied) {
        core.notifications.notify(plugin, {
          severity: "error",
          code: "copy_failed",
          message: `The browser did not let the dock copy the block ID "${id}".`,
        });
      }
    });
  };

  // Appends a block of the class to this block in one step, with a batch of
  // two of core's commands: add_block adds the block, and add_link links this
  // block to it.
  // The args of add_block name the class by its package and its id, as JSON
  // holds a registry id.
  // A batch hands no value from one command to the next, so the menu mints the
  // new block's id first, for the link to name.
  // The link lands on the class's first input where the class has several, of
  // which add_link picks none.
  const append = (entry: RegistryEntry) => {
    const [first] = entry.inputs;
    const input: Readonly<Record<string, string>> =
      entry.inputs.length > 1 && !entry.inputs.includes("...") && first !== undefined ? { input: first } : {};
    const { blocks } = core.store.board();
    const added = core.mintId((candidate) => Object.hasOwn(blocks, candidate));
    runEdit(core, [
      { id: core.id("blockr.core", "add_block"), args: { registry_id: { package: entry.package, id: entry.id }, id: added } },
      { id: core.id("blockr.core", "add_link"), args: { from: id, to: added, ...input } },
    ]);
  };

  const copyItem = (
    <MenuItem key="copy" id="copy" textValue="Copy block ID" onAction={copy}>
      <Text slot="label">Copy block ID</Text>
      <Text slot="description" className="blockr-card-menu-meta">
        {id}
      </Text>
    </MenuItem>
  );
  // Under the board lock, the menu holds Copy block ID alone.
  const sections = core.lock.board
    ? [
        <MenuSection key="actions" id="actions">
          {copyItem}
        </MenuSection>,
      ]
    : [
        <MenuSection key="actions" id="actions">
          <MenuItem id="rename" onAction={onRename}>
            Rename
          </MenuItem>
          <MenuItem
            id="append"
            onAction={() => {
              setPlus(true);
            }}
          >
            Append block
          </MenuItem>
          {copyItem}
        </MenuSection>,
        <MenuSection key="last" id="last" className="blockr-card-menu-divided">
          <MenuItem
            id="remove"
            textValue="Remove block"
            className="blockr-card-menu-danger"
            onAction={() => {
              runEdit(core, core.id("blockr.core", "remove_block"), { id });
            }}
          >
            <Text slot="label" className="blockr-card-menu-lead">
              <Icon icon={Trash} />
              Remove block
            </Text>
          </MenuItem>
        </MenuSection>,
      ];

  return (
    <>
      <MenuTrigger placement="bottom end" isOpen={open} onOpenChange={setOpen}>
        <TooltipTrigger>
          <Button
            variant="quiet"
            className="blockr-card-tool"
            aria-label="More actions"
            // The button says it is expanded while the "+" menu that it opened
            // is open too, as React Aria says it while the block's menu is.
            aria-expanded={plus ? true : undefined}
            ref={onButton}
          >
            <Icon icon={Ellipsis} />
          </Button>
          <Tooltip>More actions</Tooltip>
        </TooltipTrigger>
        <Menu aria-label="More actions" className="blockr-card-menu">
          {sections}
        </Menu>
      </MenuTrigger>
      {plus && button !== null ? (
        <Picker
          button={button}
          align="end"
          label="Block classes"
          caption={`Append to ${block.name}`}
          search={{ label: "Search blocks", empty: "No matches" }}
          groups={classGroups(
            core,
            [...core.blockRegistry()].filter(([, entry]) => entry.inputs.length > 0),
            append,
          )}
          onClose={() => {
            setPlus(false);
          }}
        />
      ) : null}
    </>
  );
}
