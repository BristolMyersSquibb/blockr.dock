// A section of a card, which shows as the dock's `visible` says, and holds the
// element in which core mounts the block's UI or its output (../mounted.tsx)
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.7#sections).
//
// A section is a Disclosure of blockr.ui, expanded while `visible` shows it,
// without a header of its own, since the toggles of the card's header show
// and hide it (./header.tsx).
// Its panel names the section by the toggle that shows it, "Controls" or
// "Preview".
// A section folds as it closes and unfolds as it opens, whoever changed
// `visible`, as today's section-toggle.js does, at 655e323:
// - React Aria moves the panel's height between 0 and the height of what it
//   holds, over 0.22s, unless the user's system asks for reduced motion
//   (./card.css).
//   The panel clips what it holds only while it moves, which the section says
//   in `data-moving`, so that the focus outline of a field at the section's
//   edge shows whole while it rests.
// - What a closed section holds is hidden once it has folded (../fold.ts), so
//   that it takes no room and an output in it measures 0 by 0, for which core
//   asks R for no output.
//   React Aria marks a collapsed panel `hidden="until-found"`, which a browser
//   that supports it draws as `content-visibility: hidden` rather than
//   leaving out of the layout, so the section hides what it holds itself.
// - It stays mounted, so that the block's UI keeps what it holds on screen.
// - A section whose content draws nothing, as the inputs of a block whose UI
//   is empty, is hidden at once, and shows at once as it draws. It says so in
//   `data-empty`, so that no rule parts it from the outputs (./card.css).

import { Disclosure, DisclosurePanel } from "@blockr/ui";
import { useRef } from "react";
import type { ReactElement, ReactNode } from "react";
import type { Section as Name } from "../../../state/index.ts";
import { useFold } from "../fold.ts";

// The name of each section's panel, after the toggle that shows it.
const LABELS: Readonly<Record<Name, string>> = { inputs: "Controls", outputs: "Preview" };

export function Section({
  name,
  open,
  empty = false,
  children,
}: {
  name: Name;
  // Whether the dock's `visible` shows the section.
  open: boolean;
  // Whether what the section holds is empty, for which it takes no room.
  empty?: boolean;
  children: ReactNode;
}): ReactElement {
  const body = useRef<HTMLDivElement>(null);
  const fold = useFold(open, body);
  return (
    <Disclosure
      isExpanded={open}
      className="blockr-card-section"
      data-section={name}
      data-moving={fold === null ? undefined : ""}
      data-empty={empty ? "" : undefined}
    >
      <DisclosurePanel className="blockr-card-section-panel" aria-label={LABELS[name]}>
        <div ref={body} className="blockr-card-section-body" hidden={empty || (!open && fold !== "folding")}>
          {children}
        </div>
      </DisclosurePanel>
    </Disclosure>
  );
}
