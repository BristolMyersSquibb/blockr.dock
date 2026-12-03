// How the panel of a Disclosure of blockr.ui moves, for a disclosure of the
// dock that needs to know while the panel moves: a category of the options
// sidebar, which mounts its board options only while it is expanded or folds
// shut (./options-sidebar.tsx), and a section of a card, which is hidden once
// it has folded, and clips what it holds only while it moves
// (./card/section.tsx).
// React Aria moves the height of the panel between 0 and that of what it
// holds as the disclosure collapses and expands, by a transition of the
// panel's stylesheet, which it starts in a layout effect of its own.

import { useEffect, useState } from "react";

// How the panel moves: "folding" from as the disclosure collapses until the
// panel has folded shut, "unfolding" from as it expands until the panel has
// unfolded, and null while it rests.
export type Fold = "folding" | "unfolding" | null;

// How the panel moves, as Fold says.
// A movement takes as long as the transition of the panel's height, or no
// time where the panel moves at once, as under reduced motion.
// The ref `body` holds what the panel holds, whose parent is the panel.
// React Aria's transition is under way by the time an effect runs, since
// React runs every layout effect first.
// A disclosure that turns back before its panel has finished moving takes the
// new movement.
export function useFold(expanded: boolean, body: { readonly current: HTMLElement | null }): Fold {
  const [was, setWas] = useState(expanded);
  const [fold, setFold] = useState<Fold>(null);
  // The disclosure keeps what it holds in the same drawing in which it
  // collapses, so React draws it again at once, before the page shows it.
  if (was !== expanded) {
    setWas(expanded);
    setFold(expanded ? "unfolding" : "folding");
  }
  useEffect(() => {
    if (fold === null) return undefined;
    let current = true;
    const panel = body.current?.parentElement;
    const transitions = typeof panel?.getAnimations === "function" ? panel.getAnimations() : [];
    void Promise.allSettled(transitions.map((transition) => transition.finished)).then(() => {
      if (current) setFold(null);
    });
    return () => {
      current = false;
    };
  }, [fold, body]);
  return fold;
}
