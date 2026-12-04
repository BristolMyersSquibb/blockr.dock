// Whether a label is cut short, for the tooltips of the controls whose labels
// the bar or the views menu may cut short (./navbar.tsx, ./views-menu.tsx).
// A label cut short shows in full as the tooltip, where the control has no
// tooltip of its own, as blockr.ui's design system has it.
// A control reads whether its label is cut short as its tooltip shows, since
// the room that it has changes with the window.
// The tooltips are blockr.ui's (./tip.tsx).

// Whether the element cuts its label short: the text of its part of the class
// blockr-dock-bar-label, or blockr-dock-views-label for a name in the views
// menu, or its own text where it has no such part.
export function cutText(el: HTMLElement): boolean {
  const label = el.querySelector<HTMLElement>(".blockr-dock-bar-label, .blockr-dock-views-label") ?? el;
  return label.scrollWidth > label.clientWidth;
}
