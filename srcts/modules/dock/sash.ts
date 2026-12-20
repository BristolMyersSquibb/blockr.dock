// Keeps Safari from selecting the page's text while the user drags a sash
// between two groups.
// Dockview shields its tab drags from text selection, but not its sash drags
// (dockview 8.11.1). WebKit starts a selection from a mousedown on the sash
// although the sash is `user-select: none`, and extends it into every panel
// the pointer crosses. So for as long as the pointer is down on a sash, the
// page is `user-select: none` and a `selectstart` is cancelled, as dockview
// does for a tab.

export function shieldSashDrags(el: HTMLElement): () => void {
  const doc = el.ownerDocument;
  const win = doc.defaultView;
  const root = doc.documentElement;
  const properties = ["user-select", "-webkit-user-select"];
  let release: (() => void) | undefined;

  const onSelectStart = (event: Event) => {
    event.preventDefault();
  };
  const end = () => {
    release?.();
    release = undefined;
  };
  const onPointerDown = (event: PointerEvent) => {
    if (!(event.target instanceof Element) || event.target.closest(".dv-sash") === null) return;
    end();
    const previous = properties.map((name) => [name, root.style.getPropertyValue(name)] as const);
    for (const name of properties) root.style.setProperty(name, "none");
    doc.addEventListener("selectstart", onSelectStart);
    release = () => {
      doc.removeEventListener("selectstart", onSelectStart);
      for (const [name, value] of previous) {
        if (value === "") root.style.removeProperty(name);
        else root.style.setProperty(name, value);
      }
    };
  };

  el.addEventListener("pointerdown", onPointerDown, true);
  win?.addEventListener("pointerup", end, true);
  win?.addEventListener("pointercancel", end, true);
  return () => {
    end();
    el.removeEventListener("pointerdown", onPointerDown, true);
    win?.removeEventListener("pointerup", end, true);
    win?.removeEventListener("pointercancel", end, true);
  };
}
