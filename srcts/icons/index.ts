// The icons of Lucide that the dock draws, from @blockr/ui/icons
// (https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.7.3#the-icons),
// and the one place in the dock's code that imports them.
// The dock draws each with blockr.ui's Icon.
// The build bundles what this file exports, minified, into the dock's vendor
// file, vendor-<hash>.js, and leaves each import of this file an import of
// the vendor file (../build/build.ts).
// So the dock's own files hold none of the icons, as the vendor check asks,
// and the vendor file holds these icons alone, of the 2,100 or so that the
// entry offers.
//
// - ChevronDown on a menu's button, a folder's tab, a fold and a category of
//   the options sidebar, and ChevronRight on a row that opens a menu beside
//   it.
// - TriangleExclamationPoint in place of an item of the bar that cannot draw.
// - Lock on the read-only pill and over an empty view of a locked board, and
//   Lock and LockOpen on a card's padlock.
// - Check on a row of a menu that is on, as "Show views as tabs".
// - SlidersHorizontal on "Manage views" and on a card's Controls toggle, and
//   Eye on its Preview toggle.
// - GripVertical, the grip of a row in the views menu's manage mode, X, its
//   cross, and Plus, on "New view" and "New folder".
// - Plus on the "+" of a tab group as well, and CirclePlus over an empty view.
// - Pin and X on the pin and the close button of the options sidebar.
// - Ellipsis on a card's "…" button, and Trash on Remove block in its menu.
// An icon that the dock starts to draw goes here.

export {
  Check,
  ChevronDown,
  ChevronRight,
  CirclePlus,
  Ellipsis,
  Eye,
  GripVertical,
  Lock,
  LockOpen,
  Pin,
  Plus,
  SlidersHorizontal,
  Trash,
  TriangleExclamationPoint,
  X,
} from "@blockr/ui/icons";
export type { IconNode } from "@blockr/ui/icons";
