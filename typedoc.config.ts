// TypeDoc writes the reference of the dock's TypeScript into
// vignettes/articles/typescript, as Markdown pages.
// Then pkgdown builds those pages into articles of the dock's site.
// TypeDoc runs with the options of `@blockr/ui/docs`, which blockr.ui offers
// every package.
// Run: npm run docs

import { typedocOptions } from "@blockr/ui/docs";

// The dock does not offer an entry that another package imports, so the
// reference documents its modules alone, each by the name of its folder in
// srcts/modules.
// Each page documents related modules, each in a section of its own, as a page
// of the R reference documents related functions.
// TypeDoc warns about a module that no page holds, and about a module here
// that it does not find in srcts/modules.
export default typedocOptions({
  reference: {},
  modules: {
    title: "The dock's modules",
    description:
      "The modules of the dock's plugin class and board options, which core mounts, " +
      "each with the major of core's JS API that it was built against and its default export, " +
      "and the module that blockr.assistant loads to describe the dock's views to its model.",
    pages: [
      {
        title: "Dock plugin",
        description: "The module of the dock plugin's class, whose frontend draws the page.",
        modules: ["dock"],
      },
      {
        title: "Board options",
        description: "The modules of the dock's board options.",
        modules: ["compact-option", "view-tabs-option", "sync-rails-option"],
      },
      {
        title: "Views for the assistant",
        description: "The module that blockr.assistant loads to describe the dock's views to its model.",
        modules: ["assistant"],
      },
    ],
  },
  // The default of the dock's state has the type of the state, `DockState`.
  // The dock's modules do not export that type, since other packages do not
  // import it.
  // The client guide describes the state instead.
  intentionallyNotExported: ["DockState"],
});
