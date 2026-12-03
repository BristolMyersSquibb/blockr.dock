// Whether a label is cut short, for the tooltips of the controls whose labels
// the bar or the views menu may cut short (./navbar.tsx, ./views-menu.tsx).
// A label cut short shows in full as the tooltip, where the control has no
// tooltip of its own, as blockr.ui's design system has it.
// A control reads whether its label is cut short as its tooltip shows, since
// the room that it has changes with the window.
//
// The bar's tooltips are blockr.ui's (./tip.tsx).
// The rows of the views menu's manage mode keep the browser's tooltip,
// `title`, which they set as the pointer comes onto them or the focus moves
// into them, since manage mode is a popover in the top layer, which would
// cover a tooltip of blockr.ui, until it moves out of the top layer
// (https://github.com/BristolMyersSquibb/blockr.dock/issues/647).

import type { SyntheticEvent } from "react";

// Whether the element cuts its label short: the text of its part of the class
// blockr-dock-bar-label, or its own text where it has no such part.
export function cutText(el: HTMLElement): boolean {
  const label = el.querySelector<HTMLElement>(".blockr-dock-bar-label") ?? el;
  return label.scrollWidth > label.clientWidth;
}

// Handlers that set an element's browser tooltip as the pointer comes onto it
// or the focus moves into it, from whether its label is cut short, or take
// the tooltip away where `text` gives none.
export function cutTip(text: (cut: boolean) => string | undefined) {
  const tip = (event: SyntheticEvent<HTMLElement>) => {
    const el = event.currentTarget;
    const tooltip = text(cutText(el));
    if (tooltip === undefined) el.removeAttribute("title");
    else el.setAttribute("title", tooltip);
  };
  return { onPointerEnter: tip, onFocus: tip };
}
