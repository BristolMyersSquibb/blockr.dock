// The card that the dock draws in each block's panel, on blockr.core's
// CoreApi for tests, with the stand-ins for the modules of core's block
// classes that ../testing.ts gives: the UI of the rbind block draws nothing,
// as core's does, and that of every other class draws a line.

import type { BlockId, JsonBoard } from "@blockr/core";
import { HELLO, id, stubCore } from "@blockr/core/stubs";
import type { StubCoreOptions, StubMenu } from "@blockr/core/stubs";
import { ChevronRight, Ellipsis, Eye, Lock, LockOpen, SlidersHorizontal } from "@blockr/ui/icons";
import { pointTo, shownIcon, tipOnFocus } from "@blockr/ui/stubs";
import { act } from "react";
import { describe, expect, onTestFinished, test, vi } from "vitest";
import type { DockState } from "../../../state/index.ts";
import { click, DOCK, hello, modules, offered, pressOn, TIP_SHOWS, typeInto, waitFor } from "../testing.ts";

// The dock's state with one view, which shows Iris (a), Head (b), in front of
// Merge (c), and Bind (e) side by side, with the Edit board plugin on the
// left rail, which the state names by the package and the id of its class.
const shown: DockState = {
  views: {
    main: {
      name: "Main",
      folder: null,
      index: "a0",
      grid: {
        orientation: "horizontal",
        children: [
          { panels: [{ block: "a" }], active: { block: "a" } },
          { panels: [{ block: "b" }, { block: "c" }], active: { block: "b" } },
          { panels: [{ block: "e" }], active: { block: "e" } },
        ],
        sizes: [0.25, 0.25, 0.5],
        rails: {
          left: {
            panels: [{ plugin: { package: "blockr.core", id: "edit_board_plugin" } }],
            active: { plugin: { package: "blockr.core", id: "edit_board_plugin" } },
            collapsed: false,
            size: 260,
          },
        },
      },
    },
  },
  folders: {},
  active: "main",
  visible: {},
};

// The board of core's fixture, with the dock's state given and the locks of
// its blocks given.
function boardWith(state: DockState, locked: Readonly<Record<BlockId, boolean | null>> = {}): JsonBoard {
  const { board } = HELLO.board;
  return {
    ...HELLO.board,
    packages: { ...HELLO.board.packages, "blockr.dock": "0.2.1" },
    board: {
      ...board,
      blocks: Object.fromEntries(
        Object.entries(board.blocks).map(([id, block]) => [id, { ...block, locked: locked[id] ?? block.locked }]),
      ),
      plugins: { [DOCK.package]: { [DOCK.id]: { state, version: 1 } } },
    },
  };
}

// What R does otherwise than in core's fixture: how it replies to an
// evaluation, and the block registry that it gives.
interface Played {
  readonly evaluate?: StubCoreOptions["evaluate"];
  readonly registry?: typeof hello.block_registry;
}

// Starts core with the dock drawing the board given in an element of the
// page, under the board lock where asked, with R played as given.
async function startCards(board: JsonBoard = boardWith(shown), lock = false, played: Played = {}) {
  const el = document.createElement("div");
  document.body.append(el);
  const s = await stubCore({
    hello: {
      ...hello,
      board,
      ...(lock ? { lock: { board: true, load: false } } : {}),
      ...(played.registry === undefined ? {} : { block_registry: played.registry }),
    },
    modules,
    offered,
    ...(played.evaluate === undefined ? {} : { evaluate: played.evaluate }),
    el,
  });
  onTestFinished(() => {
    s.stop();
    el.remove();
  });
  await s.settled();
  return { ...s, el };
}

// What startCards() resolves with.
type Started = Awaited<ReturnType<typeof startCards>>;

// The card of the block of the name given.
function cardOf(el: HTMLElement, name: string): HTMLElement {
  const card = el.querySelector<HTMLElement>(`.blockr-card[aria-label="${name}"]`);
  if (card === null) throw new Error(`No card shows ${name}.`);
  return card;
}

// The labels of a card's tools.
function tools(card: HTMLElement): (string | null)[] {
  return [...card.querySelectorAll(".blockr-card-tool")].map((tool) => tool.getAttribute("aria-label"));
}

function toolOf(card: HTMLElement, label: string): HTMLButtonElement {
  const tool = card.querySelector<HTMLButtonElement>(`.blockr-card-tool[aria-label="${label}"]`);
  if (tool === null) throw new Error(`The card has no tool ${label}.`);
  return tool;
}

// Core's block icon in the card's header, in the frame that places the status
// dot on it.
function blockIconOf(card: HTMLElement): HTMLElement {
  const icon = card.querySelector<HTMLElement>(".blockr-card-block-icon-frame > [data-category]");
  if (icon === null) throw new Error("The card has no block icon.");
  return icon;
}

function sectionOf(card: HTMLElement, name: string): HTMLElement | null {
  return card.querySelector<HTMLElement>(`.blockr-card-section[data-section="${name}"]`);
}

// What a section holds, which is hidden while the section shows nothing.
function bodyOf(card: HTMLElement, name: string): HTMLElement | null {
  return sectionOf(card, name)?.querySelector<HTMLElement>(".blockr-card-section-body") ?? null;
}

const pointer = (target: Element, type: string) => {
  act(() => {
    target.dispatchEvent(new PointerEvent(type, { bubbles: true, cancelable: true, pointerType: "mouse" }));
  });
};

// A pointer event of a mouse that has a size and a pressure, which React Aria
// tells from the event that a screen reader makes.
const mouse = (target: Element, type: string) => {
  act(() => {
    target.dispatchEvent(
      new PointerEvent(type, { bubbles: true, cancelable: true, pointerType: "mouse", pointerId: 1, width: 1, height: 1, pressure: 0.5, detail: 1 }),
    );
  });
};

// A click of the pointer, whose detail counts the clicks, while a click that
// the keyboard makes, as click() does, has none.
const clickOn = (target: Element) => {
  act(() => {
    target.dispatchEvent(new MouseEvent("click", { bubbles: true, cancelable: true, detail: 1 }));
  });
};

// Presses the button, as a press of the mouse does.
const pressButton = (button: Element) => {
  mouse(button, "pointerdown");
  mouse(button, "pointerup");
  clickOn(button);
};

// Opens the block's menu of the card through its "…" button, as a press of
// the mouse does, and returns the menu of board actions that core opened,
// which the CoreApi for tests runs, drawing nothing.
async function pressMenu(started: Started, card: HTMLElement): Promise<StubMenu> {
  pressButton(toolOf(card, "More actions"));
  await started.settled();
  const menu = started.menu();
  if (menu === undefined) throw new Error("No menu opened.");
  return menu;
}

// The labels of the rows that the menu shows.
const labels = (menu: StubMenu): string[] => menu.level()?.rows.map((row) => row.label) ?? [];

// Does what the user does in a menu of board actions, and lets what it set
// off run, such as the batch of a row.
async function inMenu(fn: () => Promise<void> | void): Promise<void> {
  await act(async () => {
    await fn();
  });
}

const visibleOf = (core: { store: { board(): { plugins: Readonly<Record<string, Readonly<Record<string, unknown>>>> } } }) =>
  (core.store.board().plugins[DOCK.package]?.[DOCK.id] as DockState).visible;

describe("a block's card", () => {
  test("draws core's block icon of the block's class at 32px, which names the class and its package, its name and its tools", async () => {
    const { el, stop } = await startCards();

    const card = cardOf(el, "Head");
    const icon = blockIconOf(card);
    expect(icon.getAttribute("aria-label")).toBe("head/tail block, blockr.core");
    expect(icon.getAttribute("data-category")).toBe("transform");
    expect(icon.getAttribute("data-size")).toBe("32");
    expect(icon.querySelector("svg")).not.toBeNull();
    expect(card.querySelector(".blockr-card-name")?.textContent).toBe("Head");
    expect(tools(card)).toEqual(["Controls", "Preview", "Locked for readers", "More actions"]);
    stop();
  });

  test("mounts the block's UI in its inputs and its output in its outputs, until the panel goes", async () => {
    const { core, el, settled } = await startCards();

    const card = cardOf(el, "Head");
    const ui = sectionOf(card, "inputs")?.querySelector('[role="region"][aria-label="Inputs"]');
    expect(ui?.textContent).toBe("The block's controls");
    expect(sectionOf(card, "outputs")?.querySelector('[role="region"][aria-label="Output"]')).not.toBeNull();

    await act(() => core.commands.run(id("blockr.core", "remove_block"), { id: "b" }));
    await settled();
    expect(el.querySelector('.blockr-card[aria-label="Head"]')).toBeNull();
    expect(ui?.childNodes).toHaveLength(0);
  });

  test("keeps the cards of the panels behind a tab mounted", async () => {
    const { core, el, settled } = await startCards();

    const ui = cardOf(el, "Head").querySelector('[aria-label="Inputs"]');
    await act(() => core.commands.run(id("blockr.dock", "activate_panel"), { view: "main", panel: { block: "c" } }));
    await settled();
    expect(cardOf(el, "Merge")).toBeDefined();
    expect(ui?.textContent).toBe("The block's controls");
  });

  test("gives no Controls toggle to a block whose UI draws nothing, whose inputs take no room", async () => {
    const { el } = await startCards();

    const card = cardOf(el, "Bind");
    expect(tools(card)).toEqual(["Preview", "Locked for readers", "More actions"]);
    expect(bodyOf(card, "inputs")?.hidden).toBe(true);
    expect(bodyOf(card, "outputs")?.hidden).toBe(false);
  });

  test("shows the sections as the dock's visible says, both where it holds no entry for the block", async () => {
    const { el } = await startCards(boardWith({ ...shown, visible: { b: ["outputs"] } }));

    const head = cardOf(el, "Head");
    expect(bodyOf(head, "inputs")?.hidden).toBe(true);
    expect(bodyOf(head, "outputs")?.hidden).toBe(false);
    expect(toolOf(head, "Controls").getAttribute("aria-pressed")).toBe("false");
    expect(toolOf(head, "Preview").getAttribute("aria-pressed")).toBe("true");

    const iris = cardOf(el, "Iris");
    expect(bodyOf(iris, "inputs")?.hidden).toBe(false);
    expect(bodyOf(iris, "outputs")?.hidden).toBe(false);
  });

  test("sets the sections with set_sections as a toggle is clicked, as one undo step", async () => {
    const { core, el, settled } = await startCards();

    const card = cardOf(el, "Head");
    expect(shownIcon(toolOf(card, "Controls"))).toEqual(SlidersHorizontal);
    expect(shownIcon(toolOf(card, "Preview"))).toEqual(Eye);
    act(() => {
      toolOf(card, "Preview").click();
    });
    await settled();
    expect(visibleOf(core)).toEqual({ b: ["inputs"] });
    expect(bodyOf(card, "outputs")?.hidden).toBe(true);
    expect(sectionOf(card, "inputs")?.hasAttribute("data-expanded")).toBe(true);
    expect(toolOf(card, "Preview").getAttribute("aria-pressed")).toBe("false");

    act(() => {
      toolOf(card, "Controls").click();
    });
    await settled();
    expect(visibleOf(core)).toEqual({ b: [] });
    expect(bodyOf(card, "inputs")?.hidden).toBe(true);

    act(() => {
      core.store.undo();
    });
    await settled();
    expect(visibleOf(core)).toEqual({ b: ["inputs"] });
    expect(bodyOf(card, "inputs")?.hidden).toBe(false);
  });

  test("folds a closing section before it hides what it holds, and keeps it where it opens again before the fold ends", async () => {
    const { el, settled } = await startCards();

    const card = cardOf(el, "Head");
    const outputs = sectionOf(card, "outputs");
    const body = bodyOf(card, "outputs");
    // The panel of the section's disclosure, whose height React Aria moves.
    const panel = body?.parentElement;
    if (outputs === null || body === null || panel === null || panel === undefined) throw new Error("The card has no outputs.");
    expect(panel.getAttribute("aria-label")).toBe("Preview");
    // The transitions of two folds, which end as the test says.
    const closing = Promise.withResolvers<undefined>();
    const opening = Promise.withResolvers<undefined>();
    const transition = (finished: Promise<undefined>) => ({ transitionProperty: "height", finished }) as unknown as Animation;
    const animations = vi.spyOn(panel, "getAnimations").mockReturnValue([transition(closing.promise)]);

    act(() => {
      toolOf(card, "Preview").click();
    });
    await settled();
    expect(outputs.hasAttribute("data-expanded")).toBe(false);
    expect(outputs.hasAttribute("data-moving")).toBe(true);
    expect(body.hidden).toBe(false);

    animations.mockReturnValue([transition(opening.promise)]);
    act(() => {
      toolOf(card, "Preview").click();
    });
    await settled();
    closing.resolve(undefined);
    await settled();
    expect(outputs.hasAttribute("data-expanded")).toBe(true);
    expect(outputs.hasAttribute("data-moving")).toBe(true);
    expect(body.hidden).toBe(false);

    opening.resolve(undefined);
    await settled();
    expect(outputs.hasAttribute("data-moving")).toBe(false);
    expect(body.hidden).toBe(false);

    animations.mockReturnValue([]);
    act(() => {
      toolOf(card, "Preview").click();
    });
    await settled();
    expect(body.hidden).toBe(true);
    expect(outputs.hasAttribute("data-moving")).toBe(false);
  });

  test("shows the padlock closed while the block follows the board lock, and opens it with change_block", async () => {
    const { core, el, settled } = await startCards();

    const card = cardOf(el, "Head");
    expect(toolOf(card, "Locked for readers").getAttribute("aria-pressed")).toBe("false");
    expect(shownIcon(toolOf(card, "Locked for readers"))).toEqual(Lock);
    act(() => {
      toolOf(card, "Locked for readers").click();
    });
    await settled();
    expect(core.store.board().blocks.b?.locked).toBe(false);
    expect(toolOf(card, "Open to readers").getAttribute("aria-pressed")).toBe("true");
    expect(shownIcon(toolOf(card, "Open to readers"))).toEqual(LockOpen);

    act(() => {
      toolOf(card, "Open to readers").click();
    });
    await settled();
    expect(core.store.board().blocks.b?.locked).toBeNull();
  });

  test("turns the name into a field on a double-click, which renames the block on Enter, as one undo step", async () => {
    const { core, el, settled } = await startCards();

    const card = cardOf(el, "Head");
    act(() => {
      card.querySelector(".blockr-card-name")?.dispatchEvent(new MouseEvent("dblclick", { bubbles: true }));
    });
    await settled();
    const field = card.querySelector<HTMLInputElement>(".blockr-card-name-field");
    if (field === null) throw new Error("No field renames the block.");
    expect(field.value).toBe("Head");
    expect(document.activeElement).toBe(field);
    expect([field.selectionStart, field.selectionEnd]).toEqual([0, 4]);

    typeInto(field, "First rows");
    pressOn(field, "Enter");
    await settled();
    expect(core.store.board().blocks.b?.name).toBe("First rows");
    expect(card.querySelector(".blockr-card-name")?.textContent).toBe("First rows");

    act(() => {
      core.store.undo();
    });
    await settled();
    expect(core.store.board().blocks.b?.name).toBe("Head");
  });

  test("keeps the name on Escape, refuses an empty name on Enter and drops it on a click elsewhere", async () => {
    const { core, el, settled } = await startCards();

    const card = cardOf(el, "Head");
    const rename = async () => {
      act(() => {
        card.querySelector(".blockr-card-name")?.dispatchEvent(new MouseEvent("dblclick", { bubbles: true }));
      });
      await settled();
      const field = card.querySelector<HTMLInputElement>(".blockr-card-name-field");
      if (field === null) throw new Error("No field renames the block.");
      return field;
    };

    const first = await rename();
    typeInto(first, "Gone");
    pressOn(first, "Escape");
    await settled();
    expect(card.querySelector(".blockr-card-name-field")).toBeNull();
    expect(core.store.board().blocks.b?.name).toBe("Head");

    const second = await rename();
    typeInto(second, "  ");
    pressOn(second, "Enter");
    await settled();
    expect(card.querySelector(".blockr-card-name-error")?.textContent).toBe("A block needs a name");
    expect(second.getAttribute("aria-invalid")).toBe("true");
    act(() => {
      second.blur();
    });
    await settled();
    expect(card.querySelector(".blockr-card-name-field")).toBeNull();
    expect(core.store.board().blocks.b?.name).toBe("Head");
    expect(core.store.canUndo()).toBe(false);
  });

  test("turns the board option compact into a compact header, whose block icon is 20px", async () => {
    const { core, el, settled } = await startCards();

    expect(cardOf(el, "Head").hasAttribute("data-compact")).toBe(false);
    await act(() => core.commands.run(id("blockr.core", "set_option"), { id: id("blockr.dock", "compact"), value: true }));
    await settled();
    expect(cardOf(el, "Head").hasAttribute("data-compact")).toBe(true);
    expect(blockIconOf(cardOf(el, "Head")).getAttribute("data-size")).toBe("20");
  });
});

// The parts of a card that show the block's status and the notifications
// about it: core's status dot, in the frame of the block icon, which places
// the dot on the block icon's lower right corner, and the card's own parts.
const dotOf = (card: HTMLElement) => card.querySelector<HTMLElement>(".blockr-card-block-icon-frame > .blockr-card-dot");
const outputOf = (card: HTMLElement) => card.querySelector<HTMLElement>(".blockr-card-output-frame");
const noteOf = (card: HTMLElement) => card.querySelector(".blockr-card-status-note")?.textContent ?? null;
const listed = (list: Element | null): [string | null, string][] =>
  [...(list?.querySelectorAll(".blockr-card-notification") ?? [])].map((item) => [
    item.getAttribute("data-severity"),
    item.textContent,
  ]);
const errors = (card: HTMLElement) => listed(card.querySelector('[aria-label="Errors"]'));
const foldOf = (card: HTMLElement) => sectionOf(card, "outputs")?.querySelector<HTMLElement>(".blockr-card-messages") ?? null;

// A condition of R's reply to an evaluation of a block.
const condition = (severity: "error" | "warning" | "message", message: string) => ({
  severity,
  class: [severity === "message" ? "simpleMessage" : `simple${severity === "error" ? "Error" : "Warning"}`, severity, "condition"],
  phase: "block_eval" as const,
  message,
});

describe("a block's status on its card", () => {
  test("shows in core's status dot on the block icon, filled for a ready block and a ring for one not yet evaluated", async () => {
    const { el } = await startCards();

    // Merge sits behind Head, so nothing demands it.
    const head = dotOf(cardOf(el, "Head"));
    expect([head?.getAttribute("data-status"), head?.getAttribute("aria-label"), head?.hasAttribute("data-ring")]).toEqual([
      "ready",
      "Up to date",
      false,
    ]);
    const merge = dotOf(cardOf(el, "Merge"));
    expect([merge?.getAttribute("data-status"), merge?.getAttribute("aria-label"), merge?.hasAttribute("data-ring")]).toEqual([
      "unevaluated",
      "Not evaluated yet",
      true,
    ]);
    expect(outputOf(cardOf(el, "Merge"))?.hidden).toBe(false);
  });

  test("fades the output of a stale block, until the block is ready again", async () => {
    const { core, el, settled } = await startCards();
    const show = async (block: BlockId) => {
      await act(() => core.commands.run(id("blockr.dock", "activate_panel"), { view: "main", panel: { block } }));
      await settled();
    };

    // Merge runs while it shows, and goes stale behind Head, where nothing
    // demands it.
    await show("c");
    await show("b");
    act(() => {
      core.scheduler.invalidate("c");
    });
    await settled();
    const merge = cardOf(el, "Merge");
    expect(dotOf(merge)?.getAttribute("data-status")).toBe("stale");
    expect(outputOf(merge)?.hasAttribute("data-faded")).toBe(true);

    await show("c");
    expect(dotOf(merge)?.getAttribute("data-status")).toBe("ready");
    expect(outputOf(merge)?.hasAttribute("data-faded")).toBe(false);
  });

  test("hides the output of a block that failed, whose error shows above the sections as text", async () => {
    const { el } = await startCards(boardWith(shown), false, {
      evaluate: (request) =>
        request.block === "b"
          ? { status: "error", conditions: [condition("error", "Column Species is gone.")] }
          : undefined,
    });

    const head = cardOf(el, "Head");
    expect(dotOf(head)?.getAttribute("data-status")).toBe("failed");
    expect(errors(head)).toEqual([["error", "Column Species is gone."]]);
    expect([...head.children].map((child) => child.className)).toEqual([
      "blockr-card-header",
      "blockr-card-notifications",
      "blockr-card-sections",
    ]);
    expect(outputOf(head)?.hidden).toBe(true);
    // Nothing else shows in the outputs, which then take no room.
    expect(bodyOf(head, "outputs")?.hidden).toBe(true);
  });

  test("hides the output of an invalid block and of the blocks waiting on it, with the status note in its place", async () => {
    const { el } = await startCards(boardWith(shown), false, {
      evaluate: (request) => (request.block === "b" ? { status: "invalid", reason: "Choose how many rows." } : undefined),
    });

    const head = cardOf(el, "Head");
    expect(dotOf(head)?.getAttribute("data-status")).toBe("invalid");
    expect(dotOf(head)?.hasAttribute("data-ring")).toBe(false);
    expect(outputOf(head)?.hidden).toBe(true);
    expect(noteOf(head)).toBe("Choose how many rows.");
    expect(bodyOf(head, "outputs")?.hidden).toBe(false);

    // Bind reads Head.
    const bind = cardOf(el, "Bind");
    expect(dotOf(bind)?.getAttribute("data-status")).toBe("waiting");
    expect(dotOf(bind)?.hasAttribute("data-ring")).toBe(true);
    expect(outputOf(bind)?.hidden).toBe(true);
    expect(noteOf(bind)).toBe('This block is waiting for block "b".');
    expect(errors(bind)).toEqual([]);
  });

  test("keeps the output of a ready block whose output R could not make, while the dot reads failed", async () => {
    // R has no output to give for Head, whose renderer has no fixtures.
    const entry = hello.block_registry.find((each) => each.package === "blockr.core" && each.id === "head_block");
    const renderer = entry?.renderers?.[0];
    if (entry === undefined || renderer === undefined) throw new Error("The fixture has no head block with a renderer.");
    const { el } = await startCards(boardWith(shown), false, {
      registry: hello.block_registry.map((each) =>
        each === entry ? { ...entry, renderers: [{ ...renderer, package: "blockr.dock", id: "no_fixtures" }] } : each,
      ),
    });

    const head = cardOf(el, "Head");
    expect(dotOf(head)?.getAttribute("data-status")).toBe("failed");
    expect(dotOf(head)?.getAttribute("aria-label")).toBe("Evaluation failed");
    expect(errors(head)).toEqual([["error", 'The fixtures hold no output of block "b".']]);
    expect(outputOf(head)?.hidden).toBe(false);
  });
});

describe("the notifications on a block's card", () => {
  const raising = (block: BlockId, conditions: ReturnType<typeof condition>[]): Played => ({
    evaluate: (request) => (request.block === block ? { conditions } : undefined),
  });
  const warned = [
    condition("message", "Reading iris."),
    condition("warning", "Dropped 2 rows."),
    condition("message", "Done."),
  ];

  test("fold the warnings and the messages under the output behind their counts, the warnings first", async () => {
    const { el } = await startCards(boardWith(shown), false, raising("b", warned));

    const head = cardOf(el, "Head");
    expect(errors(head)).toEqual([]);
    expect(dotOf(head)?.getAttribute("data-status")).toBe("ready");
    const fold = foldOf(head);
    // The fold is blockr.ui's disclosure, whose header's button holds the
    // count after blockr.ui's chevron.
    const count = fold?.querySelector<HTMLElement>(".blockr-card-messages-count button") ?? null;
    expect(fold?.hasAttribute("data-expanded")).toBe(false);
    expect(count?.getAttribute("aria-expanded")).toBe("false");
    expect(count?.textContent).toBe("1 warning, 2 messages");
    expect(shownIcon(count)).toEqual(ChevronRight);
    expect(listed(fold)).toEqual([
      ["warning", "Dropped 2 rows."],
      ["message", "Reading iris."],
      ["message", "Done."],
    ]);

    click(count);
    expect(fold?.hasAttribute("data-expanded")).toBe(true);
    expect(count?.getAttribute("aria-expanded")).toBe("true");
  });

  test("leave the card as core withdraws them", async () => {
    let conditions = warned;
    const { core, el, settled } = await startCards(boardWith(shown), false, {
      evaluate: (request) => (request.block === "b" ? { conditions } : undefined),
    });

    expect(listed(foldOf(cardOf(el, "Head")))).toHaveLength(3);
    conditions = [];
    act(() => {
      core.scheduler.invalidate("b");
    });
    await settled();
    expect(foldOf(cardOf(el, "Head"))).toBeNull();
  });

  test("hold what a plugin raises about the block too, which shows as no toast", async () => {
    const { core, el, settled } = await startCards();

    const withdraw = await act(() =>
      core.notifications.notify(id("blockr.core", "edit_board_plugin"), {
        severity: "error",
        message: "The edit was refused.",
        code: "edit_refused",
        about: { block: "b" },
      }),
    );
    await settled();
    expect(errors(cardOf(el, "Head"))).toEqual([["error", "The edit was refused."]]);
    expect(document.querySelector(".blockr-dock-toast")).toBeNull();

    act(() => {
      withdraw();
    });
    await settled();
    expect(errors(cardOf(el, "Head"))).toEqual([]);
  });
});

describe("a block's menu", () => {
  test("is core's menu of board actions on the block, which the … button opens at itself on a press", async () => {
    const started = await startCards();
    const { core, el } = started;
    const opening = vi.spyOn(core.boardActions, "menu");

    const card = cardOf(el, "Head");
    const button = toolOf(card, "More actions");
    // The button is blockr.ui's, React Aria's, and says that it opens a menu,
    // which is not open.
    expect(button.hasAttribute("data-rac")).toBe(true);
    expect(button.getAttribute("aria-haspopup")).toBe("menu");
    expect(button.getAttribute("aria-expanded")).toBe("false");
    expect(shownIcon(button)).toEqual(Ellipsis);
    const menu = await pressMenu(started, card);
    expect(opening).toHaveBeenCalledWith(
      { block: "b" },
      { el: button, anchor: button.getBoundingClientRect(), closed: expect.any(Function) as () => void },
    );
    // The button says in aria-expanded that the menu is open, until it closes.
    expect(button.getAttribute("aria-expanded")).toBe("true");
    // The menu offers every board action on the block, as every menu of the
    // block does, the four that the dock's own menu held among them.
    expect(labels(menu)).toEqual(core.boardActions.on({ block: "b" }).map((action) => action.label));
    expect(labels(menu)).toEqual(expect.arrayContaining(["Rename", "Append block", "Copy block ID", "Remove block"]));

    await inMenu(() => {
      menu.escape();
    });
    expect(menu.closed()).toBe(true);
    expect(button.getAttribute("aria-expanded")).toBe("false");
  });

  test("opens on ArrowDown while the … button has the keyboard's focus", async () => {
    const started = await startCards();

    const button = toolOf(cardOf(started.el, "Head"), "More actions");
    act(() => {
      button.focus();
    });
    expect(button.getAttribute("aria-expanded")).toBe("false");
    expect(pressOn(button, "ArrowDown")).toBe(true);
    await started.settled();
    const menu = started.menu();
    if (menu === undefined) throw new Error("No menu opened.");
    // The button says in aria-expanded that the menu is open, until it closes.
    expect(button.getAttribute("aria-expanded")).toBe("true");

    await inMenu(() => menu.close());
    expect(menu.closed()).toBe(true);
    expect(button.getAttribute("aria-expanded")).toBe("false");
  });

  test("is open exactly while its … button says so in aria-expanded, through presses, Escape and clicks outside it in any order", async () => {
    const started = await startCards();
    const names = ["Iris", "Head", "Bind"];
    const button = (name: string): HTMLButtonElement => toolOf(cardOf(started.el, name), "More actions");
    // The card whose menu the user opened last, while the menu is open.
    let open: string | undefined;
    const says = (): void => {
      expect(names.map((name) => [name, button(name).getAttribute("aria-expanded")])).toEqual(
        names.map((name) => [name, String(name === open)]),
      );
      expect(started.menu() === undefined).toBe(open === undefined);
    };
    says();

    // Presses on the buttons, Escape and clicks outside the menu, in an order
    // that a seed draws, so that every run takes the same walk. The menus of
    // the CoreApi for tests let a press through to a button. So a press while
    // a menu is open opens the menu of the button's card in its place, even
    // while that card's own menu is open.
    // ArrowDown opens the menu as a press does, so the walk leaves it to the
    // test of ArrowDown.
    // Core opens a menu within menu(), so a press need not wait for the board
    // to settle.
    let seed = 720;
    const draw = (n: number): number => {
      seed = (seed * 16807) % 2147483647;
      return seed % n;
    };
    for (let step = 0; step < 40; step++) {
      const move = draw(names.length + 2);
      const name = names[move];
      if (name === undefined) {
        await inMenu(() => (move === names.length ? started.menu()?.escape() : started.menu()?.close()));
        open = undefined;
      } else {
        pressButton(button(name));
        open = name;
      }
      says();
    }
  });

  test("leaves its … button saying that it is not open if core opens no menu on the press", async () => {
    const started = await startCards();
    const { core, el } = started;
    const button = toolOf(cardOf(el, "Head"), "More actions");

    // Another package opens the menu of Iris, and opens it once more as the
    // menu closes. Core then keeps that menu open in place of the one that
    // closed it, so the press on the … button opens no menu.
    const other = document.createElement("button");
    el.append(other);
    const at = { el: other, anchor: other.getBoundingClientRect() };
    let again = true;
    act(() => {
      core.boardActions.menu(
        { block: "a" },
        {
          ...at,
          closed: () => {
            if (again) core.boardActions.menu({ block: "a" }, at);
            again = false;
          },
        },
      );
    });
    const first = started.menu();
    await pressMenu(started, cardOf(el, "Head"));
    expect(first?.closed()).toBe(true);
    expect(started.menu()?.closed()).toBe(false);
    expect(button.getAttribute("aria-expanded")).toBe("false");
  });

  test("renames the block with Rename, whose field core draws in the menu, as one undo step", async () => {
    const started = await startCards();
    const { core, el } = started;

    const menu = await pressMenu(started, cardOf(el, "Head"));
    await inMenu(() => menu.pick("Rename"));
    menu.type("First rows", "Name");
    await inMenu(() => menu.pick("Name"));
    await started.settled();
    expect(core.store.board().blocks.b?.name).toBe("First rows");
    expect(cardOf(el, "First rows").querySelector(".blockr-card-name")?.textContent).toBe("First rows");

    act(() => {
      core.store.undo();
    });
    expect(core.store.board().blocks.b?.name).toBe("Head");
  });

  test("appends a block of the class picked in Append block's quick action, which core draws in the menu, as one undo step", async () => {
    const started = await startCards();
    const { core, el } = started;

    const before = Object.keys(core.store.board().blocks);
    const links = core.store.board().links;
    const menu = await pressMenu(started, cardOf(el, "Head"));
    await inMenu(() => menu.pick("Append block"));
    await inMenu(() => menu.pick("scatter plot block"));
    await started.settled();

    const board = core.store.board();
    const added = Object.keys(board.blocks).filter((block) => !before.includes(block));
    expect(added.map((block) => board.blocks[block]?.registry_id)).toEqual([id("blockr.core", "scatter_block")]);
    expect(Object.values(board.links)).toContainEqual({ from: "b", to: added[0], input: "data" });

    act(() => {
      core.store.undo();
    });
    expect(Object.keys(core.store.board().blocks)).toEqual(before);
    expect(core.store.board().links).toEqual(links);
  });
});

describe("focus", () => {
  test("goes to a block as the user clicks into its card or onto its tab", async () => {
    const { core, el } = await startCards();

    expect(core.focus.get()).toBeNull();
    pointer(cardOf(el, "Head"), "pointerdown");
    expect(core.focus.get()).toBe("b");

    const tab = [...el.querySelectorAll(".dv-default-tab")].find((each) => each.textContent.trim() === "Bind");
    if (tab === undefined) throw new Error("Bind has no tab.");
    pointer(tab, "pointerdown");
    expect(core.focus.get()).toBe("e");
  });

  test("goes to a block as the keyboard's focus moves into its card", async () => {
    const { core, el } = await startCards();

    act(() => {
      toolOf(cardOf(el, "Iris"), "Preview").focus();
    });
    expect(core.focus.get()).toBe("a");
  });

  test("stays where it is on a click into a plugin's panel or onto its tab", async () => {
    const { core, el } = await startCards();

    pointer(cardOf(el, "Head"), "pointerdown");
    const panel = el.querySelector('.blockr-dock-panel[data-plugin="edit_board_plugin of blockr.core"]');
    const tab = [...el.querySelectorAll(".dv-default-tab")].find((each) => each.textContent.trim() === "Edit board");
    if (panel === null || tab === undefined) throw new Error("Edit board shows no panel.");
    pointer(panel, "pointerdown");
    pointer(tab, "pointerdown");
    expect(core.focus.get()).toBe("b");
  });

  test("does not go to a block as the pointer moves over its card", async () => {
    const { core, el } = await startCards();

    pointer(cardOf(el, "Head"), "pointerover");
    expect(core.focus.get()).toBeNull();
  });
});

describe("the card on a locked board", () => {
  test("has no toggle, no padlock and no rename, and Copy block ID alone in its menu", async () => {
    const started = await startCards(boardWith(shown), true);
    const { el, settled } = started;

    const card = cardOf(el, "Head");
    expect(tools(card)).toEqual(["More actions"]);
    act(() => {
      card.querySelector(".blockr-card-name")?.dispatchEvent(new MouseEvent("dblclick", { bubbles: true }));
    });
    await settled();
    expect(card.querySelector(".blockr-card-name-field")).toBeNull();

    expect(labels(await pressMenu(started, card))).toEqual(["Copy block ID"]);
  });

  test("mounts the UI only of a block that the board lock leaves open, whatever visible says", async () => {
    const { el } = await startCards(boardWith({ ...shown, visible: { a: ["outputs"] } }, { a: false, b: false }), true);

    expect(sectionOf(cardOf(el, "Head"), "inputs")?.textContent).toBe("The block's controls");
    expect(bodyOf(cardOf(el, "Iris"), "inputs")?.hidden).toBe(true);
    expect(sectionOf(cardOf(el, "Bind"), "inputs")).toBeNull();
    expect(bodyOf(cardOf(el, "Bind"), "outputs")?.hidden).toBe(false);
  });
});

describe("the card's tooltips", () => {
  // The tooltip that shows, which blockr.ui draws at the end of the page's
  // body, or null where none shows.
  const tooltip = () => document.querySelector('[role="tooltip"]');
  // The lines of the tooltip of a block's name, or null where none shows.
  const lines = () => {
    const shown = tooltip();
    return shown === null ? null : [...shown.querySelectorAll(".blockr-dock-tip-line")].map((line) => [line.textContent, line.hasAttribute("data-muted")]);
  };

  test("are blockr.ui's on the toggles, the padlock and the \u2026 button, which show their names as the pointer rests on them and leave as it does", async () => {
    const { el } = await startCards();

    const preview = toolOf(cardOf(el, "Head"), "Preview");
    expect(preview.hasAttribute("data-rac")).toBe(true);
    act(() => {
      pointTo(preview);
    });
    await waitFor(() => {
      expect(tooltip()?.textContent).toBe("Preview");
    }, TIP_SHOWS);

    pointer(preview, "pointerout");
    await waitFor(() => {
      expect(tooltip()).toBeNull();
    }, TIP_SHOWS);
  });

  test("show at once on the keyboard's focus, and leave on Escape", async () => {
    const { el, settled } = await startCards();

    expect(await tipOnFocus(toolOf(cardOf(el, "Head"), "More actions"))).toBe("More actions");
    pressOn(document.body, "Escape");
    await settled();
    expect(tooltip()).toBeNull();
  });

  test("of the name name the gesture that renames it, muted after the whole name where the header cuts the name off, as the pointer rests on it", async () => {
    const { el, settled } = await startCards();

    const name = cardOf(el, "Head").querySelector<HTMLElement>(".blockr-card-name");
    if (name === null) throw new Error("The card shows no name.");
    const enter = (pointerType: string) => {
      act(() => {
        name.dispatchEvent(new PointerEvent("pointerenter", { pointerType }));
      });
    };
    enter("mouse");
    await waitFor(() => {
      expect(lines()).toEqual([["Double-click to edit", false]]);
    }, TIP_SHOWS);
    // A press hides it.
    act(() => {
      name.dispatchEvent(new PointerEvent("pointerdown", { pointerType: "mouse" }));
    });
    await settled();
    expect(tooltip()).toBeNull();

    // The header cuts the name off, and a tooltip shows at once just after
    // another.
    vi.spyOn(name, "scrollHeight", "get").mockReturnValue(80);
    enter("mouse");
    await waitFor(() => {
      expect(lines()).toEqual([
        ["Head", false],
        ["Double-click to edit", true],
      ]);
    });
    pressOn(document.body, "Escape");
    await settled();
    expect(tooltip()).toBeNull();
    // A touch, which has no hover, shows none, though one would show at once.
    enter("touch");
    await settled();
    expect(tooltip()).toBeNull();
  });

  test("of the name show only the whole name on a locked board, where the header cuts it off", async () => {
    const { el, settled } = await startCards(boardWith(shown), true);

    const card = cardOf(el, "Head");
    const name = card.querySelector<HTMLElement>(".blockr-card-name");
    if (name === null) throw new Error("The card shows no name.");
    // Core's block icon shows its tooltip at once on the focus, after which
    // the name's would show at once too.
    await tipOnFocus(blockIconOf(card));
    pressOn(document.body, "Escape");
    await settled();
    act(() => {
      name.dispatchEvent(new PointerEvent("pointerenter", { pointerType: "mouse" }));
    });
    await settled();
    expect(tooltip()).toBeNull();
    act(() => {
      name.dispatchEvent(new PointerEvent("pointerleave", { pointerType: "mouse" }));
    });

    vi.spyOn(name, "scrollWidth", "get").mockReturnValue(400);
    act(() => {
      name.dispatchEvent(new PointerEvent("pointerenter", { pointerType: "mouse" }));
    });
    await waitFor(() => {
      expect(lines()).toEqual([["Head", false]]);
    }, TIP_SHOWS);
  });

  test("of the block icon and the status dot are core's, which show as the keyboard's focus reaches them", async () => {
    const { el } = await startCards();

    const card = cardOf(el, "Head");
    // The block icon's names the block's class, with its package as a badge.
    expect(await tipOnFocus(blockIconOf(card))).toBe("head/tail block blockr.core");
    expect(document.querySelector('[role="tooltip"] span')?.textContent).toBe("blockr.core");
    const dot = dotOf(card);
    if (dot === null) throw new Error("The card has no status dot.");
    expect(await tipOnFocus(dot)).toBe("Up to date");
  });
});
