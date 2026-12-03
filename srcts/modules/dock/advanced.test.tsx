// The options sidebar as the dock's place for advanced actions, on blockr.core's
// CoreApi for tests, with the dock as the app's frontend
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.4#places-besides-the-panel).
// Besides core's plugins and the dock, the app runs a plugin class of a
// package that only the tests know, blockr.test, which registers two board
// actions on a block, Tag block and Mark block. Each has an advanced action
// alone, which says the target that it shows on.
// The buttons of Tag block's end it: Rename runs a batch that names the block
// "Tagged", Add one that adds a head block of the id "added", and Close none.
// Mark block's draws in a React root of its own with flushSync(), as a form of
// core's does, and its Close button ends it.

import type { AdvancedModule, CommandCall, CoreApi, JsonBoard, PluginClass, Target } from "@blockr/core";
import { HELLO, id, stubCore } from "@blockr/core/stubs";
import type { StubMenu } from "@blockr/core/stubs";
import { find } from "@blockr/ui/stubs";
import { act } from "react";
import { flushSync } from "react-dom";
import { createRoot } from "react-dom/client";
import { describe, expect, onTestFinished, test, vi } from "vitest";
import type { DockState } from "../../state/index.ts";
import { showAdvanced } from "./advanced.ts";
import { click, DOCK, drawn, hello, modules, offered, pressFocused, waitFor } from "./testing.ts";

// The board actions of blockr.test, by their Ids.
const TAG = id("blockr.test", "tag_action");
const MARK = id("blockr.test", "mark_action");

// The advanced action of Tag block.
const tagger: AdvancedModule = {
  render({ el, core, target, done }) {
    const doc = el.ownerDocument;
    const shows = doc.createElement("p");
    shows.className = "test-target";
    shows.textContent = JSON.stringify(target);
    const block = "block" in target ? target.block : "";
    const button = (label: string, batch?: readonly CommandCall[]) => {
      const pressed = doc.createElement("button");
      pressed.type = "button";
      pressed.textContent = label;
      pressed.addEventListener("click", () => {
        done(batch).catch(() => undefined);
      });
      return pressed;
    };
    el.append(
      shows,
      button("Rename", [{ id: core.id("blockr.core", "change_block"), args: { id: block, name: "Tagged" } }]),
      button("Add", [{ id: core.id("blockr.core", "add_block"), args: { registry_id: { package: "blockr.core", id: "head_block" }, id: "added" } }]),
      button("Close"),
    );
    return () => {
      el.replaceChildren();
    };
  },
};

// The advanced action of Mark block, which has drawn once render() returns.
const marker: AdvancedModule = {
  render({ el, target, done }) {
    const root = createRoot(el);
    flushSync(() => {
      root.render(
        <>
          <p className="test-target">{JSON.stringify(target)}</p>
          <button
            type="button"
            onClick={() => {
              done().catch(() => undefined);
            }}
          >
            Close
          </button>
        </>,
      );
    });
    return () => {
      root.unmount();
    };
  },
};

// The plugin class of blockr.test, which registers its board actions.
const tags: Omit<PluginClass, "id"> = {
  boardActions: [
    { id: TAG.id, label: "Tag block", on: ["block"], category: "edit", advanced: tagger },
    { id: MARK.id, label: "Mark block", on: ["block"], category: "edit", advanced: marker },
  ],
};

// The dock's state with one view, which shows Head (b) and Merge (c) side by
// side.
const state: DockState = {
  views: {
    main: {
      name: "Main",
      folder: null,
      index: "a0",
      grid: {
        orientation: "horizontal",
        children: [
          { panels: [{ block: "b" }], active: { block: "b" } },
          { panels: [{ block: "c" }], active: { block: "c" } },
        ],
        sizes: [0.5, 0.5],
      },
    },
  },
  folders: {},
  active: "main",
  visible: {},
};

// Starts core with the dock drawing the board of core's fixture, with the
// dock's state above, in an element of the page, beside blockr.test's plugin.
async function startPlace() {
  const board: JsonBoard = {
    ...HELLO.board,
    packages: { ...HELLO.board.packages, "blockr.dock": "0.2.1", "blockr.test": "1.0.0" },
    board: { ...HELLO.board.board, plugins: { [DOCK.package]: { [DOCK.id]: { state, version: 1 } } } },
  };
  const el = document.createElement("div");
  document.body.append(el);
  const s = await stubCore({
    hello: {
      ...hello,
      packages: { ...hello.packages, "blockr.test": "1.0.0" },
      plugins: [...hello.plugins, { package: "blockr.test", id: "tags_plugin", name: "Tags", version: 1, options: [], module: "blockr.test/tags.js" }],
      board,
    },
    modules,
    offered: { ...offered, "blockr.test": { tags_plugin: { api: 1, default: tags } } },
    el,
  });
  onTestFinished(() => {
    s.stop();
    el.remove();
  });
  await s.settled();
  await drawn();
  return { ...s, el };
}

const sidebarIn = (el: HTMLElement): HTMLElement => find(el, ".blockr-dock-sidebar");
const isOpen = (el: HTMLElement): boolean => sidebarIn(el).hasAttribute("data-open");
const titleOf = (el: HTMLElement): string | null => find(sidebarIn(el), "h2").textContent;
const optionsButton = (el: HTMLElement): HTMLElement => find(el, ".blockr-dock-bar-options");
const pinOf = (el: HTMLElement): HTMLElement => find(sidebarIn(el), ".blockr-dock-sidebar-pin");
const moreOf = (el: HTMLElement, name: string): HTMLElement => find(el, `.blockr-card[aria-label="${name}"] .blockr-card-tool[aria-label="More actions"]`);

// The target that the advanced action in the sidebar shows on, as blockr.test's
// advanced action writes it, or undefined where it shows on none.
function targetIn(el: HTMLElement): Target | undefined {
  const shown = sidebarIn(el).querySelector(".blockr-dock-sidebar-advanced .test-target")?.textContent;
  return shown === undefined ? undefined : (JSON.parse(shown) as Target);
}

// Waits for the advanced action in the sidebar to show on the target.
async function showsOn(el: HTMLElement, target: Target): Promise<void> {
  await waitFor(() => {
    expect(targetIn(el)).toEqual(target);
  });
}

// Does what the user does inside React's act(), and lets what it set off run
// there for a few turns of the event loop, as the batch that a done() runs,
// and what follows it.
async function acting(fn: () => void): Promise<void> {
  await act(async () => {
    fn();
    for (let turn = 0; turn < 3; turn += 1) await new Promise((resolve) => setTimeout(resolve, 0));
  });
}

// Clicks the button of blockr.test's advanced action with the label given.
async function press(el: HTMLElement, label: string): Promise<void> {
  const button = [...sidebarIn(el).querySelectorAll("button")].find((each) => each.textContent === label);
  if (button === undefined) throw new Error(`The sidebar has no button "${label}".`);
  await acting(() => {
    button.click();
  });
}

// Triggers the board action on the target as from the element, as a button
// or a gesture does, and gives the promise that resolves once the board action
// ends.
function trigger(core: CoreApi, action: typeof TAG, target: Target, from: HTMLElement): Promise<void> {
  let ended: Promise<void> = Promise.resolve();
  act(() => {
    ended = core.boardActions.trigger(action, target, { el: from });
  });
  return ended;
}

// Whether the promise has settled, after a turn of the event loop.
async function settled(promise: Promise<void>): Promise<boolean> {
  let done = false;
  void promise.then(() => {
    done = true;
  });
  await drawn();
  return done;
}

// The labels of the rows that the menu shows.
const labels = (menu: StubMenu | undefined): string[] => menu?.level()?.rows.map((row) => row.label) ?? [];

describe("the options sidebar as the dock's place for advanced actions", () => {
  test("shows the advanced action that a card's menu opens, titled with its board action's label, in place of the board options", async () => {
    const started = await startPlace();
    const { el } = started;

    const more = moreOf(el, "Head");
    act(() => {
      more.focus();
    });
    click(more);
    await started.settled();
    const menu = started.menu();
    // The card's menu offers the board actions of blockr.test, as every menu
    // of the block does.
    expect(labels(menu)).toEqual(expect.arrayContaining(["Tag block", "Mark block"]));
    await acting(() => {
      void menu?.pick("Tag block");
    });
    await showsOn(el, { block: "b" });

    expect(isOpen(el)).toBe(true);
    expect(titleOf(el)).toBe("Tag block");
    expect(sidebarIn(el).querySelector(".blockr-dock-sidebar-category")).toBeNull();
    expect(sidebarIn(el).querySelector(".blockr-dock-sidebar-expand")).toBeNull();
    expect(optionsButton(el).getAttribute("aria-expanded")).toBe("false");
    expect(sidebarIn(el).contains(document.activeElement)).toBe(true);
    // Core's dialog shows nothing.
    expect(started.advanced()).toBeUndefined();
  });

  test("runs the batch of done() as one undo step, and then closes unpinned, giving the focus back", async () => {
    const { core, el } = await startPlace();

    const more = moreOf(el, "Head");
    act(() => {
      more.focus();
    });
    const ended = trigger(core, TAG, { block: "b" }, more);
    await showsOn(el, { block: "b" });
    await press(el, "Rename");
    await ended;
    await drawn();
    expect(core.store.board().blocks.b?.name).toBe("Tagged");
    expect(isOpen(el)).toBe(false);
    expect(document.activeElement).toBe(more);

    act(() => {
      core.store.undo();
    });
    expect(core.store.board().blocks.b?.name).toBe("Head");
  });

  test("ends the advanced action as the user closes the sidebar with its close button, with Escape or with a press outside it", async () => {
    const { core, el } = await startPlace();
    const more = moreOf(el, "Head");

    const closing: (() => void)[] = [
      () => {
        click(find(sidebarIn(el), 'button[aria-label="Close sidebar"]'));
      },
      () => {
        pressFocused("Escape");
      },
      () => {
        click(find(el, '.blockr-card[aria-label="Merge"]'));
      },
    ];
    for (const close of closing) {
      const ended = trigger(core, TAG, { block: "b" }, more);
      await showsOn(el, { block: "b" });
      close();
      expect(await settled(ended)).toBe(true);
      expect(isOpen(el)).toBe(false);
      expect(core.store.board().blocks.b?.name).toBe("Head");
    }
  });

  test("shows the board options in place of the advanced action from the options button, which ends the advanced action and keeps the pin", async () => {
    const { core, el } = await startPlace();

    const ended = trigger(core, TAG, { block: "b" }, moreOf(el, "Head"));
    await showsOn(el, { block: "b" });
    click(pinOf(el));
    click(optionsButton(el));
    await drawn();
    expect(await settled(ended)).toBe(true);
    expect(titleOf(el)).toBe("Board options");
    expect(targetIn(el)).toBeUndefined();
    expect(sidebarIn(el).querySelector(".blockr-dock-sidebar-category")).not.toBeNull();
    expect(pinOf(el).getAttribute("aria-pressed")).toBe("true");
    expect(optionsButton(el).getAttribute("aria-expanded")).toBe("true");

    // A second press closes the sidebar.
    click(optionsButton(el));
    await drawn();
    expect(isOpen(el)).toBe(false);
  });

  test("shows an advanced action in place of the board options of a pinned sidebar, which stays pinned", async () => {
    const { core, el } = await startPlace();

    click(optionsButton(el));
    await drawn();
    click(pinOf(el));
    await drawn();
    expect(find(el, ".blockr-dock-bar").hasAttribute("data-pushed")).toBe(true);

    void trigger(core, TAG, { block: "b" }, moreOf(el, "Head"));
    await showsOn(el, { block: "b" });
    expect(titleOf(el)).toBe("Tag block");
    expect(pinOf(el).getAttribute("aria-pressed")).toBe("true");
    expect(find(el, ".blockr-dock-bar").hasAttribute("data-pushed")).toBe(true);
  });

  test("stays open once done() runs a batch while pinned, and mounts the advanced action again on the block that the batch added, or else on the same target", async () => {
    const { core, el } = await startPlace();

    const ended = trigger(core, TAG, { block: "b" }, moreOf(el, "Head"));
    await showsOn(el, { block: "b" });
    click(pinOf(el));
    const element = sidebarIn(el).querySelector(".blockr-dock-sidebar-advanced");

    await press(el, "Rename");
    await ended;
    await drawn();
    expect(core.store.board().blocks.b?.name).toBe("Tagged");
    expect(isOpen(el)).toBe(true);
    await showsOn(el, { block: "b" });
    // The sidebar mounts the advanced action again in the same element.
    expect(sidebarIn(el).querySelector(".blockr-dock-sidebar-advanced")).toBe(element);

    await press(el, "Add");
    await showsOn(el, { block: "added" });
    expect(Object.keys(core.store.board().blocks)).toContain("added");

    await press(el, "Rename");
    await waitFor(() => {
      expect(core.store.board().blocks.added?.name).toBe("Tagged");
    });
    await showsOn(el, { block: "added" });

    await press(el, "Close");
    await drawn();
    expect(isOpen(el)).toBe(true);
    await showsOn(el, { block: "added" });
  });

  test("follows a selection of one board object on which the board action applies while pinned, and no other selection", async () => {
    const { core, el } = await startPlace();

    void trigger(core, TAG, { block: "b" }, moreOf(el, "Head"));
    await showsOn(el, { block: "b" });
    // Unpinned, it follows no selection.
    act(() => {
      core.selection.set([{ block: "d" }]);
    });
    await drawn();
    expect(targetIn(el)).toEqual({ block: "b" });

    click(pinOf(el));
    act(() => {
      core.selection.set([{ block: "c" }]);
    });
    await showsOn(el, { block: "c" });

    // Two board objects, and a link, on which Tag block does not apply.
    act(() => {
      core.selection.set([{ block: "a" }, { block: "d" }]);
    });
    await drawn();
    act(() => {
      core.selection.set([{ link: "ab" }]);
    });
    await drawn();
    expect(targetIn(el)).toEqual({ block: "c" });
    expect(titleOf(el)).toBe("Tag block");
  });

  test("says that it has nothing to show where the board no longer holds the target of a pinned advanced action, until a selection moves it on", async () => {
    const { core, el } = await startPlace();

    void trigger(core, TAG, { block: "b" }, moreOf(el, "Merge"));
    await showsOn(el, { block: "b" });
    click(pinOf(el));
    await act(() => core.commands.run(id("blockr.core", "remove_block"), { id: "b" }));
    await waitFor(() => {
      expect(find(sidebarIn(el), ".blockr-dock-sidebar-note").textContent).toBe("Nothing to show here.");
    });
    expect(isOpen(el)).toBe(true);
    expect(titleOf(el)).toBe("Tag block");

    act(() => {
      core.selection.set([{ block: "c" }]);
    });
    await showsOn(el, { block: "c" });
  });

  test("has core render an advanced action once React has drawn the sidebar, so that one that draws with flushSync() has drawn at once", async () => {
    const { core, el } = await startPlace();
    const logged = vi.spyOn(console, "error");

    void trigger(core, MARK, { block: "c" }, moreOf(el, "Merge"));
    await showsOn(el, { block: "c" });
    expect(logged).not.toHaveBeenCalled();
  });

  test("ends the advanced action that it shows as another opens there", async () => {
    const { core, el } = await startPlace();

    const first = trigger(core, TAG, { block: "b" }, moreOf(el, "Head"));
    await showsOn(el, { block: "b" });
    void trigger(core, MARK, { block: "c" }, moreOf(el, "Merge"));
    await showsOn(el, { block: "c" });
    expect(await settled(first)).toBe(true);
    expect(titleOf(el)).toBe("Mark block");
  });

  test("shows the advanced actions of core's board actions, as the form of Edit inputs that a card's menu opens", async () => {
    const started = await startPlace();
    const { core, el } = started;

    click(moreOf(el, "Merge"));
    await started.settled();
    await acting(() => {
      void started.menu()?.pick("Edit inputs");
    });
    const form = await waitFor(() => find(sidebarIn(el), 'form[aria-label="Change inputs"]'));
    expect(titleOf(el)).toBe("Edit inputs");
    expect(started.advanced()).toBeUndefined();
    expect([...form.querySelectorAll("button")].some((button) => button.textContent === "Apply")).toBe(true);
    expect(core.store.board().links).toEqual(HELLO.board.board.links);
  });

  test("leaves an advanced action to core's dialog where the dock draws no board", () => {
    expect(() =>
      showAdvanced({ id: TAG, title: "Tag block", target: { block: "b" }, mount: () => () => undefined, close: () => undefined }),
    ).toThrow("The dock draws no board");
  });
});
