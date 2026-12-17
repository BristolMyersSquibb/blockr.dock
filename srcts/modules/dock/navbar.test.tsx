// The bar across the top of the dock, on blockr.core's CoreApi for tests, from
// the navbar items that R's reply to hello carries, as the method of R's
// frontend_args() for the dock plugin's class returns them
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.5#testing).
// A storage plugin class whose controls hold every kind, and the modules on
// the bar, come from a package that only the tests know, blockr.test.
// The tests give each module to core's test stub by the package and the id
// that R's reply names it under, since core runs only the plugins that the
// reply names.

import type { CoreApi, Json, LogLine, PluginClass, StorageControl } from "@blockr/core";
import { REDO_SHORTCUTS, UNDO_SHORTCUTS } from "@blockr/core/react";
import { HELLO, id, stubCore } from "@blockr/core/stubs";
import { ariaShortcuts, onMac, shortcutLabel } from "@blockr/core/util";
import { ChevronDown, ChevronRight, Lock, TriangleExclamationPoint } from "@blockr/ui/icons";
import { expectedErrors, fieldError, menuItem, menuItems, openMenu, pointerPress, shownIcon, shownTip, tipOnFocus } from "@blockr/ui/stubs";
import { act } from "react";
import { describe, expect, onTestFinished, test } from "vitest";
import * as compactOption from "../compact-option/index.ts";
import * as syncRailsOption from "../sync-rails-option/index.ts";
import * as viewTabsOption from "../view-tabs-option/index.ts";
import * as dock from "./index.tsx";
import { click, drawn, modules, pressOn, TIP_SHOWS, typeInto, waitFor } from "./testing.ts";

// The classes of the dock, of core's basic frontend, which the dock takes the
// place of, of core's storage plugin and of the test's, by their Ids.
const DOCK = id("blockr.dock", "dock_plugin");
const BASIC = id("blockr.core", "basic_frontend_plugin");
const FILE = id("blockr.core", "file_storage_plugin");
const STORAGE = id("blockr.test", "storage_plugin");

interface BarOptions {
  // The navbar items as R writes them, none for the default bar.
  readonly navbar?: readonly Json[];
  // The app's storage plugin: core's, the test's, or none.
  readonly storage?: "file" | "test" | "none";
  // The test storage plugin's class.
  readonly storageClass?: Omit<PluginClass, "id">;
  readonly lock?: { readonly board?: boolean; readonly load?: boolean };
  // Modules that packages offer, by package and then by id, as
  // { "blockr.test": { deck_button: … } }.
  readonly offered?: Readonly<Record<string, Readonly<Record<string, unknown>>>>;
  readonly blockrOptions?: Readonly<Record<string, Json>>;
}

// Starts core with the dock as the app's frontend, which draws the page in an
// element of the document, and stops it as the test finishes.
async function startBar(options: BarOptions = {}) {
  const storage = options.storage ?? "file";
  const plugins = HELLO.plugins.filter((entry) => {
    const cls = id(entry.package, entry.id);
    return cls !== BASIC && (cls !== FILE || storage === "file");
  });
  const frontend: Record<string, Json> = options.navbar === undefined ? {} : { navbar: [...options.navbar] };
  const hello = {
    ...HELLO,
    packages: { ...HELLO.packages, "blockr.dock": "0.2.1", "blockr.test": "1.0.0" },
    plugins: [
      ...plugins,
      {
        package: DOCK.package,
        id: DOCK.id,
        name: "Dock",
        version: 1,
        options: [
          { package: "blockr.dock", id: "compact" },
          { package: "blockr.dock", id: "view_tabs" },
          { package: "blockr.dock", id: "sync_rails" },
          { package: "blockr.core", id: "dark_mode" },
        ],
        frontend: true as const,
        module: "blockr.dock/js/dock.js",
      },
      ...(storage === "test"
        ? [{ package: STORAGE.package, id: STORAGE.id, name: "Test storage", version: 1, storage: true as const, module: "blockr.test/storage.js" }]
        : []),
    ],
    options: {
      ...HELLO.options,
      "blockr.dock": {
        compact: { module: "blockr.dock/compact-option.js", version: 1 },
        view_tabs: { module: "blockr.dock/view-tabs-option.js", version: 1 },
        sync_rails: { module: "blockr.dock/sync-rails-option.js", version: 1 },
      },
    },
    lock: { board: options.lock?.board ?? false, load: options.lock?.load ?? false },
    frontend,
  };
  // The modules of the plugin classes, of the dock's board options and those
  // that the test offers, by package and then by id.
  const offered: Record<string, Record<string, unknown>> = {
    [DOCK.package]: { [DOCK.id]: dock, compact: compactOption, view_tabs: viewTabsOption, sync_rails: syncRailsOption },
  };
  const offer = (pkg: string, byId: Readonly<Record<string, unknown>>) => {
    offered[pkg] = { ...offered[pkg], ...byId };
  };
  if (options.storageClass !== undefined) offer(STORAGE.package, { [STORAGE.id]: { api: 1, default: options.storageClass } });
  for (const [pkg, byId] of Object.entries(options.offered ?? {})) offer(pkg, byId);
  const el = document.createElement("div");
  document.body.append(el);
  const s = await stubCore({ hello, modules, offered, el, blockrOptions: options.blockrOptions ?? {} });
  onTestFinished(() => {
    s.stop();
    el.remove();
  });
  await s.settled();
  await drawn();
  return { ...s, el };
}

function dockBar(el: HTMLElement): HTMLElement {
  const bar = el.querySelector<HTMLElement>(".blockr-dock-bar");
  if (bar === null) throw new Error("The dock draws no bar.");
  return bar;
}

// What each child of the bar is, by its class.
function barItems(el: HTMLElement): string[] {
  const named: readonly (readonly [string, string])[] = [
    ["blockr-dock-logo", "logo"],
    ["blockr-dock-bar-name", "name"],
    ["blockr-dock-bar-storage", "storage"],
    ["blockr-dock-bar-steps", "undo_redo"],
    ["blockr-dock-bar-spacer", "spacer"],
    ["blockr-dock-bar-views", "views"],
    ["blockr-dock-bar-pill", "read_only"],
    ["blockr-dock-bar-options", "options"],
    ["blockr-dock-bar-module", "module"],
    ["blockr-dock-bar-warning", "warning"],
    ["blockr-dock-bar-status", "status"],
  ];
  return [...dockBar(el).children].flatMap((child) => {
    if (child.getAttribute("popover") !== null) return [];
    const name = named.find(([cls]) => child.classList.contains(cls))?.[1];
    if (name !== undefined) return [name];
    return [`${child.tagName.toLowerCase()}:${child.textContent}`];
  });
}

function button(root: ParentNode, name: string): HTMLButtonElement {
  const found = [...root.querySelectorAll<HTMLButtonElement>("button")].find(
    (b) => b.getAttribute("aria-label") === name || b.textContent === name,
  );
  if (found === undefined) throw new Error(`No button "${name}".`);
  return found;
}

// The lines of the tooltip that shows, which blockr.ui draws at the end of the
// page's body, each of them a line of the dock's tooltips.
function tipLines(): string[] {
  return [...document.querySelectorAll('[role="tooltip"] .blockr-dock-tip-line')].map((line) => line.textContent);
}

// Moves the pointer onto the element, as the dock's tooltips that follow the
// pointer hear it (./tip.tsx).
function pointerOn(el: Element): void {
  act(() => {
    el.dispatchEvent(new PointerEvent("pointerenter", { pointerType: "mouse" }));
  });
}

// Hides the tooltip that shows at once, as Escape does, where React Aria
// would hide it only after its delay as the pointer leaves.
function hideTip(): void {
  pressOn(document.body, "Escape");
}

// What the bar shows of each storage control, its label, but for the text
// that only a screen reader hears.
function shownText(el: Element): string {
  const label = el.querySelector(".blockr-dock-bar-label");
  return label === null ? el.textContent : label.textContent;
}

// A storage plugin class whose controls hold every kind, a menu inside a menu
// among them, which records what its buttons run and calls back through its
// subscribe() as the test changes its status.
function everyKind() {
  const runs: string[] = [];
  let saved = "Not saved";
  const listeners = new Set<() => void>();
  const run = (id: string) => () => {
    runs.push(id);
    return Promise.resolve();
  };
  const controls = (): StorageControl[] => [
    {
      kind: "menu",
      id: "workflow",
      label: "Workflow one",
      items: [
        { kind: "button", id: "new", label: "New", run: run("new") },
        { kind: "status", id: "owner", text: "Owned by you" },
        { kind: "menu", id: "recent", label: "Recent", items: [{ kind: "button", id: "open-a", label: "Open A", shortcut: "Mod+O", run: run("open-a") }] },
      ],
    },
    { kind: "status", id: "saved", text: saved, tooltip: "When the board was saved" },
    { kind: "button", id: "save", label: "Save", shortcut: "Mod+S", run: run("save") },
    { kind: "button", id: "share", label: "Share", tooltip: "Save first", shortcut: "Mod+E", disabled: true, run: run("share") },
    { kind: "status", id: "avatar", text: "NJ" },
  ];
  const storageClass: Omit<PluginClass, "id"> = {
    storage: {
      controls,
      subscribe(fn) {
        listeners.add(fn);
        return () => {
          listeners.delete(fn);
        };
      },
    },
  };
  const setSaved = (text: string) => {
    saved = text;
    act(() => {
      for (const fn of [...listeners]) fn();
    });
  };
  return { runs, storageClass, setSaved, listeners };
}

describe("the bar", () => {
  test("draws the dock's own parts of the default bar in their order, where R sends no navbar", async () => {
    const { el } = await startBar();

    expect(barItems(el)).toEqual(["logo", "name", "storage", "undo_redo", "spacer", "views", "options"]);
    // Core's storage plugin gives Save and Open.
    const storage = el.querySelector(".blockr-dock-bar-storage");
    expect([...(storage?.querySelectorAll("button") ?? [])].map((b) => b.textContent)).toEqual(["Save", "Open"]);
    expect(el.querySelector(".blockr-dock-logo")?.classList).not.toContain("is-computing");
  });

  test("draws the navbar items that R sends, in their order: the dock's own parts, links and menus", async () => {
    const navbar: Json[] = [
      { kind: "part", id: "logo" },
      { kind: "link", id: "docs", label: "Docs", href: "https://example.org/docs" },
      {
        kind: "menu",
        id: "help",
        label: "Help",
        items: [
          { kind: "link", id: "issues", label: "Report an issue", href: "https://example.org/issues" },
          { kind: "menu", id: "more", label: "More", items: [{ kind: "link", id: "faq", label: "FAQ", href: "https://example.org/faq" }] },
        ],
      },
      { kind: "part", id: "options" },
    ];
    const { el } = await startBar({ navbar });

    expect(barItems(el)).toEqual(["logo", "a:Docs", "button:Help", "options"]);
    // A link is blockr.ui's, in the look of the bar's buttons.
    const link = dockBar(el).querySelector("a");
    expect(link?.hasAttribute("data-rac")).toBe(true);
    expect(link?.classList).toContain("blockr-dock-bar-button");
    expect(link?.getAttribute("href")).toBe("https://example.org/docs");
    expect(link?.getAttribute("target")).toBe("_blank");
    expect(link?.getAttribute("rel")).toBe("noopener noreferrer");

    // A menu is blockr.ui's, which opens at the end of the page's body.
    const help = button(dockBar(el), "Help");
    expect(help.hasAttribute("data-rac")).toBe(true);
    expect(shownIcon(help.querySelector(".blockr-dock-chevron"))).toEqual(ChevronDown);
    await pointerPress(help);
    expect(help.getAttribute("aria-expanded")).toBe("true");
    const menu = openMenu("Help");
    expect(el.contains(menu)).toBe(false);
    expect(menuItems(menu)).toEqual(["Report an issue", "More"]);
    const issues = menuItem(menu, "Report an issue");
    expect(issues.tagName).toBe("A");
    expect(issues.getAttribute("href")).toBe("https://example.org/issues");
    expect(issues.getAttribute("target")).toBe("_blank");
    expect(issues.getAttribute("rel")).toBe("noopener noreferrer");

    const more = menuItem(menu, "More");
    expect(more.getAttribute("aria-haspopup")).toBe("menu");
    await pointerPress(more);
    expect(menuItems(openMenu("More"))).toEqual(["FAQ"]);
  });

  test("fails to draw, naming the item, where R sends a navbar item that the dock cannot draw", async () => {
    // Core logs that the frontend failed.
    const taken = expectedErrors(/failed in render\(\)/);
    const { el } = await startBar({ navbar: [{ kind: "part", id: "clock" }] });

    expect(el.textContent).toContain('The dock has no part "clock" to draw on the navbar.');
    expect(el.querySelector(".blockr-dock")).toBeNull();
    expect(taken).toHaveLength(1);
  });
});

describe("the storage plugin's controls on the bar", () => {
  test("draw each kind in the bar's look, in the plugin's order", async () => {
    const { storageClass } = everyKind();
    const { el } = await startBar({ storage: "test", storageClass });

    const storage = el.querySelector<HTMLElement>(".blockr-dock-bar-storage");
    if (storage === null) throw new Error("No storage controls.");
    expect([...storage.children].map(shownText)).toEqual(["Workflow one", "Not saved", "Save", "Share", "NJ"]);

    // A button is a quiet button, the Button of blockr.ui, greyed out
    // while it is disabled, with its tooltip where it has one.
    const share = button(storage, "Share");
    expect(share.classList).toContain("blockr-dock-bar-button");
    expect(share.hasAttribute("data-rac")).toBe(true);
    expect(share.disabled).toBe(true);
    expect(button(storage, "Save").getAttribute("aria-keyshortcuts")).toBe("Control+S Meta+S");
    // React Aria shows no tooltip for a disabled button, so the tooltip
    // follows the pointer on the box around it, and describes the button.
    const box = share.parentElement;
    if (box === null) throw new Error("The button sits in no box.");
    expect(box.classList).toContain("blockr-dock-bar-disabled");
    expect(document.getElementById(share.getAttribute("aria-describedby") ?? "")?.textContent).toBe("Save first");
    pointerOn(box);
    await waitFor(() => {
      expect(shownTip()).toBe("Save first");
    }, TIP_SHOWS);
    hideTip();
    expect(shownTip()).toBeNull();

    // A status is text in the muted colour, with its tooltip, which takes the
    // focus as the trigger of its tooltip.
    const saved = storage.querySelector<HTMLElement>(".blockr-dock-bar-status");
    expect(saved?.textContent).toBe("Not saved");
    expect(saved?.getAttribute("role")).toBe("button");
    if (saved === null) throw new Error("No status.");
    expect(await tipOnFocus(saved)).toBe("When the board was saved");

    // A menu opens a menu of blockr.ui that holds its items, in which a
    // status is an item that the user cannot pick, and a menu among those
    // opens beside it.
    const menu = button(storage, "Workflow one");
    expect(shownIcon(menu.querySelector(".blockr-dock-chevron"))).toEqual(ChevronDown);
    await pointerPress(menu);
    const opened = openMenu("Workflow one");
    expect(menuItems(opened)).toEqual(["New", "Owned by you", "Recent"]);
    expect(menuItem(opened, "Owned by you").getAttribute("aria-disabled")).toBe("true");
    const recent = menuItem(opened, "Recent");
    expect(recent.getAttribute("aria-haspopup")).toBe("menu");
    expect(shownIcon(recent)).toEqual(ChevronRight);
    await pointerPress(recent);
    const inner = openMenu("Recent");
    expect(menuItems(inner)).toEqual(["Open A"]);
    // A button's shortcut shows at the item's right, in React Aria's
    // Keyboard.
    expect(menuItem(inner, "Open A").querySelector("kbd")?.textContent).toMatch(/^(Ctrl\+O|⌘O)$/);
  });

  test("run a button as the user picks it, and a pick closes the menus it opened from", async () => {
    const { runs, storageClass } = everyKind();
    const { el } = await startBar({ storage: "test", storageClass });
    const storage = el.querySelector<HTMLElement>(".blockr-dock-bar-storage");
    if (storage === null) throw new Error("No storage controls.");

    // A button runs within the click, which the file picker of core's Open
    // needs.
    click(button(storage, "Save"));
    click(button(storage, "Share"));
    expect(runs).toEqual(["save"]);

    await pointerPress(button(storage, "Workflow one"));
    await pointerPress(menuItem(openMenu("Workflow one"), "Recent"));
    await pointerPress(menuItem(openMenu("Recent"), "Open A"));
    await drawn();
    expect(runs).toEqual(["save", "open-a"]);
    expect(document.querySelector('[role="menu"]')).toBeNull();
    expect(button(storage, "Workflow one").getAttribute("aria-expanded")).toBe("false");
  });

  test("move the focus through a menu's items past a status by the arrows, and open a menu inside it by ArrowRight", async () => {
    const { storageClass } = everyKind();
    const { el } = await startBar({ storage: "test", storageClass });
    const storage = el.querySelector<HTMLElement>(".blockr-dock-bar-storage");
    if (storage === null) throw new Error("No storage controls.");

    const opener = button(storage, "Workflow one");
    act(() => {
      opener.focus();
    });
    pressOn(opener, "ArrowDown");
    await drawn();
    const menu = openMenu("Workflow one");
    expect(document.activeElement).toBe(menuItem(menu, "New"));

    // The arrows pass over the status "Owned by you".
    pressOn(document.activeElement, "ArrowDown");
    await drawn();
    expect(document.activeElement).toBe(menuItem(menu, "Recent"));
    pressOn(document.activeElement, "ArrowRight");
    await drawn();
    const recent = openMenu("Recent");
    expect(document.activeElement).toBe(menuItem(recent, "Open A"));

    pressOn(document.activeElement, "ArrowLeft");
    await drawn();
    expect(document.querySelector('[role="menu"][aria-label="Recent"]')).toBeNull();
    expect(document.activeElement).toBe(menuItem(menu, "Recent"));
    pressOn(document.activeElement, "Escape");
    await drawn();
    expect(document.querySelector('[role="menu"][aria-label="Workflow one"]')).toBeNull();
    expect(document.activeElement).toBe(opener);
  });

  test("place a control apart where a storage item names it, while the storage item draws the rest", async () => {
    const { storageClass } = everyKind();
    const navbar: Json[] = [
      { kind: "part", id: "storage" },
      { kind: "part", id: "spacer" },
      { kind: "part", id: "options" },
      { kind: "storage", id: "avatar" },
      { kind: "storage", id: "nothing" },
    ];
    const { el } = await startBar({ storage: "test", storageClass, navbar });

    expect(barItems(el)).toEqual(["storage", "spacer", "options", "status"]);
    expect(dockBar(el).lastElementChild?.textContent).toBe("NJ");
    expect(el.querySelector(".blockr-dock-bar-storage")?.textContent).not.toContain("NJ");
  });

  test("draw again as the storage plugin's subscribe() calls back", async () => {
    const { storageClass, setSaved } = everyKind();
    const { el } = await startBar({ storage: "test", storageClass });

    setSaved("Saved just now");
    await drawn();
    expect(el.querySelector(".blockr-dock-bar-status")?.textContent).toBe("Saved just now");
  });

  test("bind the shortcut of every button, those in menus too, but not of a disabled one, nor in a text field", async () => {
    const { runs, storageClass } = everyKind();
    const { el } = await startBar({ storage: "test", storageClass });

    pressOn(document.body, "s", { ctrlKey: true });
    pressOn(document.body, "o", { metaKey: true });
    pressOn(document.body, "e", { ctrlKey: true });
    pressOn(document.body, "s", { ctrlKey: true, repeat: true });
    expect(runs).toEqual(["save", "open-a"]);

    const field = document.createElement("input");
    el.append(field);
    act(() => {
      field.dispatchEvent(new KeyboardEvent("keydown", { key: "s", ctrlKey: true, bubbles: true }));
    });
    expect(runs).toEqual(["save", "open-a"]);
  });

  test("bind no shortcut of a control that the bar does not draw", async () => {
    const { runs, storageClass } = everyKind();
    const { el } = await startBar({ storage: "test", storageClass, navbar: [{ kind: "storage", id: "save" }] });

    expect(barItems(el)).toEqual(["button:Save"]);
    pressOn(document.body, "o", { ctrlKey: true });
    pressOn(document.body, "s", { ctrlKey: true });
    expect(runs).toEqual(["save"]);
  });

  test("log a run() that rejects, while the storage plugin tells the user why through a notification of its own", async () => {
    // Core's runButton() logs the run() that rejects.
    const taken = expectedErrors(/HTTP 503/);
    let core: CoreApi | undefined;
    const storageClass: Omit<PluginClass, "id"> = {
      storage: {
        controls: (args) => {
          core = args.core;
          return [
            {
              kind: "button",
              id: "save",
              label: "Save",
              run: () => {
                args.core.notifications.notify(args.plugin, { severity: "error", code: "save_failed", message: "Connect is down." });
                return Promise.reject(new Error("HTTP 503"));
              },
            },
          ];
        },
      },
    };
    const s = await startBar({ storage: "test", storageClass });

    click(button(dockBar(s.el), "Save"));
    await drawn();
    expect(core).toBe(s.core);
    expect(errors(s.logged, "blockr.core")).toContain("HTTP 503");
    const toasts = [...document.querySelectorAll(".blockr-dock-toast")].map((t) => t.textContent);
    expect(toasts.filter((t) => t.includes("Connect is down."))).toHaveLength(1);
    expect(toasts.some((t) => t.includes("HTTP 503"))).toBe(false);
    expect(taken).toHaveLength(1);
  });

  test("leave a warning in their place where controls() throws, which names the plugin and says why", async () => {
    // Core's useStorageControls() logs the controls() that throws.
    const taken = expectedErrors(/No token\./);
    const storageClass: Omit<PluginClass, "id"> = {
      storage: {
        controls: () => {
          throw new Error("No token.");
        },
      },
    };
    const s = await startBar({ storage: "test", storageClass });

    const warning = s.el.querySelector<HTMLElement>(".blockr-dock-bar-warning");
    if (warning === null) throw new Error("No warning.");
    expect(shownIcon(warning)).toEqual(TriangleExclamationPoint);
    // The warning takes the focus as the trigger of its tooltip, and its label
    // holds the message for a screen reader.
    const tip = await tipOnFocus(warning);
    expect(tip).toContain('"Test storage"');
    expect(tip).toContain("No token.");
    expect(warning.getAttribute("aria-label")).toBe(tip);
    expect(barItems(s.el)).toEqual(["logo", "name", "warning", "undo_redo", "spacer", "views", "options"]);
    expect(errors(s.logged, "blockr.core").filter((m) => m.includes("No token."))).toHaveLength(1);
    expect(taken).toHaveLength(1);
  });

  test("draw the first of two controls of one list that share an id, and log the second", async () => {
    // Core's useStorageControls() logs the second control.
    const taken = expectedErrors(/share the ids "save"/);
    const run = () => Promise.resolve();
    const storageClass: Omit<PluginClass, "id"> = {
      storage: {
        controls: () => [
          { kind: "button", id: "save", label: "Save", run },
          { kind: "button", id: "save", label: "Save again", run },
        ],
      },
    };
    const s = await startBar({ storage: "test", storageClass });

    expect(s.el.querySelector(".blockr-dock-bar-storage")?.textContent).toBe("Save");
    expect(errors(s.logged, "blockr.core").filter((m) => m.includes('"save"'))).toHaveLength(1);
    expect(taken).toHaveLength(1);
  });

  test("give way first on a narrow bar, with a label cut short in full as the tooltip, where the control has none", async () => {
    const { storageClass } = everyKind();
    const { el } = await startBar({ storage: "test", storageClass });

    const shrinking = [...dockBar(el).children].filter((c) => c.classList.contains("blockr-dock-bar-shrinks"));
    expect(shrinking.map((c) => c.className.split(" ")[0])).toEqual(["blockr-dock-bar-name", "blockr-dock-bar-storage"]);

    const storage = el.querySelector<HTMLElement>(".blockr-dock-bar-storage");
    if (storage === null) throw new Error("No storage controls.");
    const menu = button(storage, "Workflow one");
    const save = button(storage, "Save");
    const avatar = [...storage.querySelectorAll<HTMLElement>(".blockr-dock-bar-status")].find((s) => s.textContent === "NJ");
    const saved = storage.querySelector<HTMLElement>(".blockr-dock-bar-status");
    if (avatar === undefined || saved === null) throw new Error("No status.");
    // A status with a tooltip of its own keeps it, where the bar cuts it
    // short too.
    cutShort(saved);
    expect(await tipOnFocus(saved)).toBe("When the board was saved");
    hideTip();
    // A label that the bar shows whole has no tooltip, where one would show
    // at once, as just after another.
    pointerOn(avatar);
    await drawn();
    expect(shownTip()).toBeNull();

    for (const [control, label] of [
      [menu, "Workflow one"],
      [save, "Save"],
      [avatar, "NJ"],
    ] as const) {
      cutShort(control);
      pointerOn(control);
      await waitFor(() => {
        expect(shownTip()).toBe(label);
      }, TIP_SHOWS);
      hideTip();
    }
  });
});

describe("a module on the bar", () => {
  test("draws in the item's element with CoreApi, and goes as the bar goes, through its signal and its cleanup", async () => {
    const rendered: { el: HTMLElement; core: CoreApi; signal: AbortSignal }[] = [];
    let cleaned = 0;
    const deck = {
      api: 1,
      default: {
        render(args: { el: HTMLElement; core: CoreApi; signal: AbortSignal }) {
          rendered.push(args);
          args.el.textContent = "Deck";
          return () => {
            cleaned += 1;
          };
        },
      },
    };
    const navbar: Json[] = [
      { kind: "part", id: "logo" },
      { kind: "module", id: "deck", module: { package: "blockr.test", id: "deck_button" } },
    ];
    const s = await startBar({ navbar, offered: { "blockr.test": { deck_button: deck } } });
    await drawn();

    expect(barItems(s.el)).toEqual(["logo", "module"]);
    const slot = s.el.querySelector(".blockr-dock-bar-module");
    expect(slot?.textContent).toBe("Deck");
    // The slot names the module as core's messages name an id.
    expect(slot?.getAttribute("data-module")).toBe("deck_button of blockr.test");
    expect(rendered).toHaveLength(1);
    expect(rendered[0]?.el).toBe(slot);
    expect(rendered[0]?.core).toBe(s.core);
    expect(rendered[0]?.signal.aborted).toBe(false);

    s.stop();
    expect(rendered[0]?.signal.aborted).toBe(true);
    expect(cleaned).toBe(1);
  });

  test("leaves a warning that names the module where it fails to load, declares another major or throws, and the rest of the bar works", async () => {
    // The dock logs each module that cannot draw.
    const taken = expectedErrors(/cannot draw/);
    const navbar: Json[] = [
      { kind: "part", id: "logo" },
      { kind: "module", id: "missing", module: { package: "blockr.test", id: "missing" } },
      { kind: "module", id: "newer", module: { package: "blockr.test", id: "newer" } },
      { kind: "module", id: "broken", module: { package: "blockr.test", id: "broken" } },
      { kind: "part", id: "options" },
    ];
    const offered = {
      "blockr.test": {
        newer: { api: 2, default: { render: () => undefined } },
        broken: {
          api: 1,
          default: {
            render: () => {
              throw new Error("No canvas.");
            },
          },
        },
      },
    };
    const s = await startBar({ navbar, offered });
    await drawn();

    expect(barItems(s.el)).toEqual(["logo", "warning", "warning", "warning", "options"]);
    const warnings = [...s.el.querySelectorAll<HTMLElement>(".blockr-dock-bar-warning")];
    const titles = warnings.map((w) => w.getAttribute("aria-label") ?? "");
    expect(titles[0]).toContain('The navbar item "missing" cannot draw its module missing of blockr.test');
    expect(titles[1]).toContain("newer of blockr.test");
    expect(titles[1]).toContain("major 2");
    expect(titles[2]).toContain("broken of blockr.test");
    expect(titles[2]).toContain("No canvas.");
    // Each tooltip says what the warning's label says.
    const [first] = warnings;
    if (first === undefined) throw new Error("No warning.");
    expect(await tipOnFocus(first)).toBe(titles[0]);
    expect(errors(s.logged, "blockr.dock")).toHaveLength(3);

    click(button(dockBar(s.el), "Options"));
    await drawn();
    expect(button(dockBar(s.el), "Options").getAttribute("aria-expanded")).toBe("true");
    expect(taken).toHaveLength(3);
  });
});

describe("the dock's own parts", () => {
  test("rename the board on a click on its name, through core's command", async () => {
    const { el, core } = await startBar();
    const before = core.store.board().name;

    const name = dockBar(el).querySelector<HTMLButtonElement>("button.blockr-dock-bar-name");
    expect(name?.textContent).toBe(before);
    click(name);
    await drawn();
    const field = dockBar(el).querySelector<HTMLInputElement>(".blockr-dock-bar-field input");
    if (field === null) throw new Error("No field.");
    expect(document.activeElement).toBe(field);
    typeInto(field, "  Quarterly  ");
    act(() => {
      field.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true }));
    });
    await drawn();

    expect(core.store.board().name).toBe("Quarterly");
    expect(dockBar(el).querySelector("button.blockr-dock-bar-name")?.textContent).toBe("Quarterly");
    expect(core.store.canUndo()).toBe(true);
  });

  test("give up a rename on Escape, refuse an empty name on Enter, and give the empty name up when the field loses the focus", async () => {
    const { el, core } = await startBar();
    const before = core.store.board().name;
    const rename = async () => {
      click(dockBar(el).querySelector("button.blockr-dock-bar-name"));
      await drawn();
      const field = dockBar(el).querySelector<HTMLInputElement>(".blockr-dock-bar-field input");
      if (field === null) throw new Error("No field.");
      return field;
    };

    const first = await rename();
    typeInto(first, "Other");
    pressOn(first, "Escape");
    await drawn();
    expect(dockBar(el).querySelector(".blockr-dock-bar-field")).toBeNull();

    const second = await rename();
    typeInto(second, "   ");
    pressOn(second, "Enter");
    await drawn();
    expect(fieldError(dockBar(el))).toBe("A name cannot be empty.");
    expect(second.getAttribute("aria-invalid")).toBe("true");
    act(() => {
      second.blur();
    });
    await drawn();
    expect(dockBar(el).querySelector(".blockr-dock-bar-field")).toBeNull();
    expect(core.store.board().name).toBe(before);
    expect(core.store.canUndo()).toBe(false);
  });

  test("follow the store's history with Undo and Redo, which run on their shortcuts but not in a text field", async () => {
    const { el, core } = await startBar();
    const before = core.store.board().name;
    const undo = button(dockBar(el), "Undo");
    const redo = button(dockBar(el), "Redo");
    // Both show their labels, as the storage plugin's buttons beside them do,
    // and both are the Button of blockr.ui.
    expect([undo.textContent, redo.textContent]).toEqual(["Undo", "Redo"]);
    expect([undo.hasAttribute("data-rac"), redo.hasAttribute("data-rac")]).toEqual([true, true]);
    expect(undo.disabled).toBe(true);
    expect(redo.disabled).toBe(true);
    expect(undo.getAttribute("aria-keyshortcuts")).toBe(ariaShortcuts(UNDO_SHORTCUTS));
    expect(redo.getAttribute("aria-keyshortcuts")).toBe(ariaShortcuts(REDO_SHORTCUTS));

    await act(() => core.commands.run(id("blockr.core", "change_board"), { name: "Renamed" }));
    await drawn();
    expect(undo.disabled).toBe(false);
    // Each tooltip names its shortcut.
    // The focus leaves each button again before the button turns disabled,
    // which React Aria hears through an observer that runs outside act().
    const mac = onMac(window);
    expect(await tipOnFocus(undo)).toBe(`Undo (${shortcutLabel(UNDO_SHORTCUTS[0], mac) ?? ""})`);
    act(() => {
      undo.blur();
    });

    click(undo);
    await drawn();
    expect(core.store.board().name).toBe(before);
    expect(redo.disabled).toBe(false);
    expect(await tipOnFocus(redo)).toBe(`Redo (${shortcutLabel(REDO_SHORTCUTS[0], mac) ?? ""})`);
    act(() => {
      redo.blur();
    });

    pressOn(document.body, "z", { ctrlKey: true, shiftKey: true });
    expect(core.store.board().name).toBe("Renamed");
    pressOn(document.body, "z", { metaKey: true });
    expect(core.store.board().name).toBe(before);
    pressOn(document.body, "y", { ctrlKey: true });
    expect(core.store.board().name).toBe("Renamed");

    const field = document.createElement("input");
    el.append(field);
    act(() => {
      field.dispatchEvent(new KeyboardEvent("keydown", { key: "z", ctrlKey: true, bubbles: true }));
    });
    expect(core.store.board().name).toBe("Renamed");
  });

  test("show under the board lock the name alone, the read-only pill, and Undo and Redo", async () => {
    const { el } = await startBar({ lock: { board: true } });

    expect(barItems(el)).toEqual(["logo", "name", "storage", "undo_redo", "spacer", "views", "read_only", "options"]);
    const name = dockBar(el).querySelector<HTMLElement>(".blockr-dock-bar-name");
    expect(name?.tagName).toBe("SPAN");
    click(name);
    await drawn();
    expect(dockBar(el).querySelector("input")).toBeNull();

    const pill = dockBar(el).querySelector<HTMLElement>(".blockr-dock-bar-pill");
    if (pill === null) throw new Error("No pill.");
    expect(pill.textContent).toBe("Read-only");
    expect(shownIcon(pill)).toEqual(Lock);
    // The pill takes no focus, so its tooltip follows the pointer, and a
    // screen reader hears the tooltip's text as the pill's description.
    expect(pill.getAttribute("aria-description")).toBe("Editing is disabled by this deployment.");
    pointerOn(pill);
    await waitFor(() => {
      expect(shownTip()).toBe("Editing is disabled by this deployment.");
    }, TIP_SHOWS);
    // Core's storage plugin keeps Save under the board lock.
    expect(el.querySelector(".blockr-dock-bar-storage")?.textContent).toBe("SaveOpen");
  });

  test("draw no storage controls in an app without a storage plugin, and core's leave Open out under the load lock", async () => {
    const none = await startBar({ storage: "none" });
    expect(barItems(none.el)).toEqual(["logo", "name", "undo_redo", "spacer", "views", "options"]);
    none.stop();

    const loaded = await startBar({ lock: { load: true } });
    expect(loaded.el.querySelector(".blockr-dock-bar-storage")?.textContent).toBe("Save");
  });

  test("open and close the options sidebar from the options button", async () => {
    const { el } = await startBar();
    const options = button(dockBar(el), "Options");
    expect(options.hasAttribute("data-rac")).toBe(true);
    expect(options.getAttribute("aria-expanded")).toBe("false");

    click(options);
    await drawn();
    expect(options.getAttribute("aria-expanded")).toBe("true");
    click(options);
    await drawn();
    expect(options.getAttribute("aria-expanded")).toBe("false");
  });

  test("take the board's name in full as its tooltip where the bar cuts it short", async () => {
    const { el, core } = await startBar();
    const name = dockBar(el).querySelector<HTMLElement>("button.blockr-dock-bar-name");
    if (name === null) throw new Error("No name.");

    pointerOn(name);
    await waitFor(() => {
      expect(tipLines()).toEqual(["Click to rename"]);
    }, TIP_SHOWS);
    hideTip();
    cutShort(name);
    pointerOn(name);
    await waitFor(() => {
      expect(tipLines()).toEqual([core.store.board().name, "Click to rename"]);
    }, TIP_SHOWS);
  });
});

// Has the element's label measure wider than the room that it has, as where
// the bar cuts it short.
function cutShort(control: HTMLElement): void {
  const label = control.querySelector<HTMLElement>(".blockr-dock-bar-label") ?? control;
  Object.defineProperty(label, "scrollWidth", { configurable: true, value: 120 });
  Object.defineProperty(label, "clientWidth", { configurable: true, value: 40 });
}

// The messages of the errors that the package logged.
function errors(logged: readonly LogLine[], pkg: string): string[] {
  return logged.filter((line) => line.level === "error" && line.package === pkg).map((line) => line.message);
}

