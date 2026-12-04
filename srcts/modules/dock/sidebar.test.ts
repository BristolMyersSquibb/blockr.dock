// What the dock holds about its options sidebar for the page, outside the
// board.

import { describe, expect, test } from "vitest";
import { createSidebar } from "./sidebar.ts";
import type { ShownAdvanced } from "./sidebar.ts";

// An advanced action that the sidebar shows, as the dock's place hands it
// over, which mounts nothing.
const shown = (key: number, title: string): ShownAdvanced => ({ key, title, mount: () => () => undefined });

describe("the state of the options sidebar", () => {
  test("is closed on the board options, with every category collapsed, as the dock starts", () => {
    expect(createSidebar().state()).toEqual({ open: false, expanded: [], advanced: null });
  });

  test("expands several categories at once, in the order in which they expand, and collapses each", () => {
    const sidebar = createSidebar();
    sidebar.set(true);
    sidebar.expand("Theme options", true);
    sidebar.expand("Board options", true);
    expect(sidebar.state().expanded).toEqual(["Theme options", "Board options"]);

    sidebar.expand("Theme options", false);
    expect(sidebar.state().expanded).toEqual(["Board options"]);
  });

  test("keeps its categories expanded as it closes", () => {
    const sidebar = createSidebar();
    sidebar.set(true);
    sidebar.expand("Theme options", true);
    sidebar.set(false);
    expect(sidebar.state()).toEqual({ open: false, expanded: ["Theme options"], advanced: null });

    sidebar.set(true);
    expect(sidebar.state()).toEqual({ open: true, expanded: ["Theme options"], advanced: null });
  });

  test("opens from the options button on the board options, and closes from it where it shows them", () => {
    const sidebar = createSidebar();
    sidebar.options();
    expect(sidebar.state()).toEqual({ open: true, expanded: [], advanced: null });

    sidebar.options();
    expect(sidebar.state().open).toBe(false);
  });

  test("opens on an advanced action in place of what it shows, and shows the board options again from the options button", () => {
    const sidebar = createSidebar();
    const tag = shown(1, "Tag block");
    sidebar.show(tag);
    expect(sidebar.state()).toEqual({ open: true, expanded: [], advanced: tag });

    sidebar.options();
    sidebar.show(tag);
    expect(sidebar.state()).toEqual({ open: true, expanded: [], advanced: tag });
    const edit = shown(2, "Edit inputs");
    sidebar.show(edit);
    expect(sidebar.state().advanced).toBe(edit);

    sidebar.options();
    expect(sidebar.state()).toEqual({ open: true, expanded: [], advanced: null });
  });

  test("drops the advanced action that it shows as it closes", () => {
    const sidebar = createSidebar();
    sidebar.show(shown(1, "Tag block"));
    sidebar.set(false);
    expect(sidebar.state()).toEqual({ open: false, expanded: [], advanced: null });

    sidebar.set(true);
    expect(sidebar.state().advanced).toBeNull();
  });

  test("keeps the same state until it changes, and calls each listener once for each change, until it unsubscribes", () => {
    const sidebar = createSidebar();
    const heard: boolean[] = [];
    const off = sidebar.subscribe(() => {
      heard.push(sidebar.state().open);
    });
    const before = sidebar.state();
    sidebar.set(false);
    sidebar.expand("Theme options", false);
    expect(sidebar.state()).toBe(before);
    expect(heard).toEqual([]);

    sidebar.set(true);
    sidebar.set(true);
    off();
    sidebar.set(false);
    expect(heard).toEqual([true]);
  });

  test("keeps the same state as it shows the advanced action that it shows already", () => {
    const sidebar = createSidebar();
    const tag = shown(1, "Tag block");
    sidebar.show(tag);
    const showing = sidebar.state();
    sidebar.show(tag);
    expect(sidebar.state()).toBe(showing);
  });

  test("gives each sidebar an id of its own", () => {
    expect(createSidebar().id).not.toBe(createSidebar().id);
  });
});
