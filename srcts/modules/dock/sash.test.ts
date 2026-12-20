// How the dock keeps a sash drag from selecting text, with shieldSashDrags()
// on a dock of a sash and a panel.

import { expect, onTestFinished, test } from "vitest";
import { shieldSashDrags } from "./sash.ts";

function setup(): { readonly sash: HTMLElement; readonly panel: HTMLElement } {
  const el = document.createElement("div");
  el.innerHTML = '<div class="dv-sash"></div><div class="panel">Text</div>';
  document.body.append(el);
  const stop = shieldSashDrags(el);
  onTestFinished(() => {
    stop();
    el.remove();
  });
  const [sash, panel] = el.children;
  if (!(sash instanceof HTMLElement && panel instanceof HTMLElement)) throw new Error("no sash or panel");
  return { sash, panel };
}

function selectStart(): boolean {
  return document.dispatchEvent(new Event("selectstart", { cancelable: true }));
}

test("a press on a sash refuses text selection until the pointer goes up", () => {
  const { sash } = setup();
  sash.dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
  expect(document.documentElement.style.getPropertyValue("user-select")).toBe("none");
  expect(selectStart()).toBe(false);
  window.dispatchEvent(new PointerEvent("pointerup"));
  expect(document.documentElement.style.getPropertyValue("user-select")).toBe("");
  expect(selectStart()).toBe(true);
});

test("a press in a panel leaves text selection alone", () => {
  const { panel } = setup();
  panel.dispatchEvent(new PointerEvent("pointerdown", { bubbles: true }));
  expect(document.documentElement.style.getPropertyValue("user-select")).toBe("");
  expect(selectStart()).toBe(true);
});
