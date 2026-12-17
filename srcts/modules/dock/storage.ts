// The buttons among the storage controls that the bar draws, whose shortcuts
// the dock binds on the page's document with bindShortcuts() of core's React
// SDK (./index.tsx)
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.5#the-storage-plugins-controls).
// The bar draws the controls that useStorageControls() of core's React SDK
// gives (./navbar.tsx).
// A key press reads them afresh, through storageControls(), so that it runs
// what the storage plugin gives at that moment.

import type { CoreApi } from "@blockr/core";
import { buttonsFromControls, storageControls } from "@blockr/core/react";
import type { StorageButton } from "@blockr/core/react";
import type { NavbarItem } from "./navbar-items.ts";

// The buttons among the storage controls that the bar draws, those inside
// menus too, in the storage plugin's order: every control where the bar holds
// the `storage` item, and otherwise those that storage items place.
// It gives none where the controls failed.
export function barButtons(core: CoreApi, items: readonly NavbarItem[]): StorageButton[] {
  const all = items.some((item) => item.kind === "part" && item.id === "storage");
  const apart = new Set(items.flatMap((item) => (item.kind === "storage" ? [item.id] : [])));
  const controls = storageControls(core)?.controls ?? [];
  return buttonsFromControls(controls.filter((control) => all || apart.has(control.id)));
}
