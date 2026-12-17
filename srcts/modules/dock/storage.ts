// The buttons among the storage controls that the bar's items place.
// The dock binds their shortcuts on the page's document with bindShortcuts()
// of core's React SDK (./index.tsx)
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.5#the-storage-plugins-controls).
// The bar draws the controls that useStorageControls() of core's React SDK
// gives (./navbar.tsx).
// On each key press, the dock reads the controls afresh through
// storageControls(), so that it runs what the storage plugin gives at that
// moment.
// If only the storage's subscribe() throws, the bar shows a warning in place
// of the controls. Their shortcuts still run then, as in core's basic
// frontend.

import type { CoreApi } from "@blockr/core";
import { buttonsFromControls, storageControls } from "@blockr/core/react";
import type { StorageButton } from "@blockr/core/react";
import type { NavbarItem } from "./navbar-items.ts";

// The buttons among the storage controls that the bar's items place, those
// inside menus too, in the storage plugin's order: every control if the bar
// holds the `storage` item, and otherwise those that storage items place.
// It gives none if controls() throws.
export function barButtons(core: CoreApi, items: readonly NavbarItem[]): StorageButton[] {
  const all = items.some((item) => item.kind === "part" && item.id === "storage");
  const apart = new Set(items.flatMap((item) => (item.kind === "storage" ? [item.id] : [])));
  const controls = storageControls(core)?.controls ?? [];
  return buttonsFromControls(controls.filter((control) => all || apart.has(control.id)));
}
