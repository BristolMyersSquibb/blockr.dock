// The rows of the dock's "+" menu, which Append block opens from the "…"
// button, as the design system's "Picking a block" has it
// (https://github.com/BristolMyersSquibb/blockr.ui/blob/e14e8310481e98b156871bf96669b41cb88c8435/vignettes/articles/design-system.Rmd#L1197-L1214):
// one row per block class, with core's block icon of the class at 24px, its
// name and its package as a badge, under the title of its category.
// The block icon names the class in no tooltip, since the row shows its name.
// The rows carry no description.
// The menu lists the classes that take a link, as a block appended to another
// takes the other's result.
// The categories come by name, but for the classes without one, which come
// last, and the classes by name within each, as core's picker orders them.
// The search finds a class by its name, its id and package, its category and
// its keywords.
// A row's key names the class's package beside its id, since two packages may
// give classes of one id.
// The design system's tool "Open in the sidebar" is left out, since the dock
// has no block browser for it to open.

import type { CoreApi, RegistryEntry, RegistryId } from "@blockr/core";
import { BlockIcon } from "@blockr/core/components";
import { idText } from "@blockr/core/ids";
import type { PickerGroup } from "../picker.tsx";

// The category of a class that gives none, as R's registry names it.
const UNCATEGORIZED = "uncategorized";

// A block class, by its registry id and its entry in the block registry, as
// core.blockRegistry() gives them.
type BlockClass = readonly [RegistryId, RegistryEntry];

// The rows of the classes given, by category, each of which picks its class.
// Core's block icon of a class finds the class in core's block registry by its
// registry id.
export function classGroups(
  core: Pick<CoreApi, "blockRegistry">,
  classes: readonly BlockClass[],
  pick: (entry: RegistryEntry) => void,
): PickerGroup[] {
  const groups = new Map<string, BlockClass[]>();
  for (const [registryId, entry] of classes) {
    const category = entry.category === "" ? UNCATEGORIZED : entry.category;
    groups.set(category, [...(groups.get(category) ?? []), [registryId, entry]]);
  }
  const last = (category: string) => (category === UNCATEGORIZED ? 1 : 0);
  return [...groups]
    .sort(([a], [b]) => last(a) - last(b) || a.localeCompare(b))
    .map(([category, list]) => ({
      key: category,
      title: category,
      rows: list
        .sort(([, a], [, b]) => a.name.localeCompare(b.name))
        .map(([registryId, entry]) => {
          const pkg = entry.package;
          return {
            key: idText(entry),
            label: entry.name,
            lead: <BlockIcon core={core} registryId={registryId} size={24} />,
            ...(pkg === null ? {} : { badge: pkg }),
            search: [idText(entry), entry.category, ...entry.keywords].join(" "),
            onPick: () => {
              pick(entry);
            },
          };
        }),
    }));
}
