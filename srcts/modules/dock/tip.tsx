// The dock's tooltips that it cannot hang on their element through a
// TooltipTrigger of blockr.ui, as the element is not a trigger that React Aria
// takes, drawn with blockr.ui's Tooltip
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.1.7#react):
// - The tooltip of an element that takes no focus, such as a block's name on
//   its card, since React Aria's trigger takes the focus.
// - The tooltip of an element that React does not draw, such as the tab that
//   dockview draws around a panel's tab.
// - A tooltip whose text the dock works out as it shows, such as a label in
//   full where the bar cuts it short, or none where the label shows whole.
// The tooltip follows the pointer on the element itself, as blockr.ui's select
// does for the text of a chip that it cuts off.
// It opens and closes as the state of a TooltipTrigger has it, with the
// trigger's delays, as every tooltip of blockr.ui does:
// - It shows once the pointer has rested on the element for 500 milliseconds,
//   or at once while another tooltip shows or has just gone.
// - One tooltip shows at a time.
// - Where the dock asks for it, it also shows at once as the keyboard's focus
//   moves onto the element, which then takes the focus.
// - It goes after React Aria's delay as the pointer leaves the element, and at
//   once as the pointer goes down on the element, as the focus leaves it, on
//   Escape and as the page scrolls.
// - It shows nothing for a touch, which has no hover.
// React Aria names no such tooltip to assistive technology, so the element
// says what a reader needs of the tooltip in another way, as its text, its
// label or its description.

import { Tooltip, TooltipTrigger } from "@blockr/ui";
import { useContext, useEffect, useEffectEvent, useMemo, useState } from "react";
import type { ReactElement } from "react";
import { TooltipTriggerStateContext } from "react-aria-components";

export interface TipLine {
  readonly text: string;
  // Whether the line is muted, as the gesture after a name that is cut off.
  readonly muted?: boolean;
}

// What a tooltip shows: a line of text, or lines.
export type Tip = string | readonly TipLine[];

export interface ElementTooltipProps {
  // The element that the tooltip names, once it is drawn.
  readonly element: HTMLElement | null;
  // What the tooltip shows, worked out for the element as the tooltip shows,
  // or null for no tooltip.
  readonly tip: (el: HTMLElement) => Tip | null;
  // Whether the tooltip shows as the keyboard's focus moves onto the element.
  readonly focus?: boolean;
}

// The tooltip of an element, as the comment at the top of this file says.
export function ElementTooltip(props: ElementTooltipProps): ReactElement {
  return (
    <TooltipTrigger>
      <Following {...props} />
    </TooltipTrigger>
  );
}

// The lines of a tooltip, each a block of its own, a muted line in the muted
// colour (./index.css).
export function TipText({ tip }: { readonly tip: Tip }): ReactElement {
  const lines = typeof tip === "string" ? [{ text: tip }] : tip;
  return (
    <>
      {lines.map((line, i) => (
        <span key={i} className="blockr-dock-tip-line" data-muted={line.muted === true ? "" : undefined}>
          {line.text}
        </span>
      ))}
    </>
  );
}

// The tooltip, which opens and closes as the state of the TooltipTrigger
// around it has it.
function Following({ element, tip, focus = false }: ElementTooltipProps): ReactElement {
  const state = useContext(TooltipTriggerStateContext);
  const [shown, setShown] = useState<Tip | null>(null);
  const anchor = useMemo(() => ({ current: element }), [element]);

  const show = useEffectEvent((el: HTMLElement, immediate: boolean) => {
    const said = tip(el);
    if (said === null || said.length === 0) return;
    setShown(said);
    state?.open(immediate);
  });
  const hide = useEffectEvent((immediate: boolean) => {
    state?.close(immediate);
  });

  useEffect(() => {
    if (element === null) return undefined;
    const onEnter = (event: PointerEvent) => {
      if (event.pointerType !== "touch") show(element, false);
    };
    const onLeave = () => {
      hide(false);
    };
    const onDown = () => {
      hide(true);
    };
    const onFocus = () => {
      // A press focuses a button too, right after its pointerdown hid the
      // tooltip, so only the keyboard's focus shows it.
      if (focus && element.matches(":focus-visible")) show(element, true);
    };
    const onBlur = () => {
      hide(true);
    };
    element.addEventListener("pointerenter", onEnter);
    element.addEventListener("pointerleave", onLeave);
    element.addEventListener("pointerdown", onDown);
    element.addEventListener("focus", onFocus);
    element.addEventListener("blur", onBlur);
    return () => {
      element.removeEventListener("pointerenter", onEnter);
      element.removeEventListener("pointerleave", onLeave);
      element.removeEventListener("pointerdown", onDown);
      element.removeEventListener("focus", onFocus);
      element.removeEventListener("blur", onBlur);
      hide(true);
    };
  }, [element, focus]);

  // React Aria's trigger hides its tooltip on Escape only for an element that
  // it hears itself.
  const open = state?.isOpen === true;
  useEffect(() => {
    if (!open || element === null) return undefined;
    const doc = element.ownerDocument;
    const onKey = (event: KeyboardEvent) => {
      if (event.key === "Escape") hide(true);
    };
    doc.addEventListener("keydown", onKey, true);
    return () => {
      doc.removeEventListener("keydown", onKey, true);
    };
  }, [open, element]);

  return (
    <Tooltip triggerRef={anchor} className="blockr-dock-tip">
      {shown === null ? null : <TipText tip={shown} />}
    </Tooltip>
  );
}
