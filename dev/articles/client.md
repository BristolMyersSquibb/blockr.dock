# The client of blockr.dock

The client of blockr.dock is the TypeScript in `srcts/`. It holds the
dock plugin’s class, whose frontend draws the page: the bar across the
top, the active view with its panels, and the options sidebar. It also
holds the dock’s state, the commands that change it, the dock’s board
options, and the module that tells blockr.assistant’s model about the
dock’s views. Its build writes into `inst/js` the modules that core
loads.

This guide maps the source and follows how the frontend starts on a
board, how it draws a view, how it writes into the dock’s state what the
user changes with a gesture, and where it shows what other plugins give
it. The guide names each module’s entry point, the data that the module
holds, the modules that it calls and the tests that show how it behaves.
It describes the dock alone. Core’s guides describe what the dock builds
on, such as how the page starts, how the store applies a step and how
core mounts a module. [The client of
blockr.core](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/client.html)
lists those guides. The vignettes [Views and
grids](https://bristolmyerssquibb.github.io/blockr.dock/dev/articles/layouts.md)
and [How a plugin uses the dock’s
panels](https://bristolmyerssquibb.github.io/blockr.dock/dev/articles/plugins.md)
show the dock from an app script and from a plugin’s package. The
[TypeScript
reference](https://bristolmyerssquibb.github.io/blockr.dock/dev/articles/typescript/index.md)
holds the signatures of the dock’s modules.

The rewrite’s part [Client-drawn
dock](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2)
gives what the dock is in the new stack. The design pages of that part
give [the dock’s
state](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.1),
[the places that the dock offers
plugins](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.4),
[the dock’s
bar](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.5)
and [the dock’s
cards](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.7).
This guide takes the code and the tests as its source for what the dock
does.

## The source

Each directory of `srcts/` is a module. A lint rule in
[`eslint.config.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/eslint.config.ts)
has every file outside a module import it through its `index.ts`, so the
`index.ts` of a module names what it offers. The directory `modules/`
holds the modules that core loads, each in a directory of its own, which
the build bundles into a file of `inst/js`.

| Directory | What it holds |
|----|----|
| [`modules/dock/`](https://github.com/BristolMyersSquibb/blockr.dock/tree/js-state/srcts/modules/dock) | The module of the dock plugin’s class, whose frontend draws the bar, the views menu, the active view with dockview, the cards of the blocks, the panels of the plugins, the options sidebar and the toasts. |
| [`modules/compact-option/`](https://github.com/BristolMyersSquibb/blockr.dock/tree/js-state/srcts/modules/compact-option), [`modules/view-tabs-option/`](https://github.com/BristolMyersSquibb/blockr.dock/tree/js-state/srcts/modules/view-tabs-option), [`modules/sync-rails-option/`](https://github.com/BristolMyersSquibb/blockr.dock/tree/js-state/srcts/modules/sync-rails-option) | The modules of the dock’s three board options. |
| [`modules/assistant/`](https://github.com/BristolMyersSquibb/blockr.dock/tree/js-state/srcts/modules/assistant) | The module that blockr.assistant loads to describe the dock’s views to its model. |
| [`state/`](https://github.com/BristolMyersSquibb/blockr.dock/tree/js-state/srcts/state) | The dock’s state: its types, its default, the `update` of the dock plugin’s class, and the helpers for a view’s grid and for the order of the navigation, which the commands share with the `update`. |
| [`commands/`](https://github.com/BristolMyersSquibb/blockr.dock/tree/js-state/srcts/commands) | The dock’s commands, the schemas of their args, and what the commands share, such as how they read the dock’s state and what a locked board keeps. |
| [`layout/`](https://github.com/BristolMyersSquibb/blockr.dock/tree/js-state/srcts/layout) | The conversions between a view’s grid and dockview’s layout, the ids by which dockview knows the panels, the narrow column, and what the dock runs after a gesture. |
| [`options/`](https://github.com/BristolMyersSquibb/blockr.dock/tree/js-state/srcts/options) | The dock’s board options, with the schemas of their values and their UI module. |
| [`icons/`](https://github.com/BristolMyersSquibb/blockr.dock/tree/js-state/srcts/icons) | The icons of Lucide that the dock draws. |
| [`build/`](https://github.com/BristolMyersSquibb/blockr.dock/tree/js-state/srcts/build) | The build. |

### What the build writes

The build, `npm run build`, runs
[`srcts/build/build.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/build/build.ts).
It writes into `inst/js`, which git keeps, since `R CMD check` and CRAN
do not run Node. CI fails if a rebuild changes a file there.

| File | What the build writes it from | Who reads it |
|----|----|----|
| `dock.js` | `srcts/modules/dock/index.tsx`, unminified, through core’s build preset | Core, which loads it as the module of the dock plugin’s class |
| `dock.css` | `srcts/modules/dock/index.css`, unminified | The page |
| `dock.schema.json` | The type `DockState` in `srcts/state/types.ts` | The dock’s module, as the schema of its state, and R, which writes a board with it |
| `compact-option.js`, `view-tabs-option.js`, `sync-rails-option.js` | The modules of the board options | Core, which loads each as the module of its board option |
| `compact-option.schema.json`, `view-tabs-option.schema.json`, `sync-rails-option.schema.json` | `srcts/options/schemas.ts` | R, which writes the value of a board option that an app script gives |
| `assistant.js` | `srcts/modules/assistant/index.ts` | The assistant, through core |
| `vendor-<hash>.js` | Dockview, fractional-indexing and the icons that `srcts/icons/` lists, minified | The modules |
| `vendor-<hash>.css` | The stylesheet of dockview, minified | `dock.css` |
| `preload.json` | What each file imports up front | Core’s R code, which names those files in the head of the page |
| `LICENSES` | The npm packages whose code the vendor files hold | The readers of the package |

Each module imports React, React Aria, blockr.ui’s components and core’s
React SDK by name. The page resolves those names through its import map,
so no bundle holds them. Core’s guide [The build and the
tests](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html)
describes the build preset and the import map.

The npm scripts `typecheck`, `lint`, `test`, `build` and `docs` first
run
[`blockr.core::install_js_types()`](https://bristolmyerssquibb.github.io/blockr.core/reference/install_js_types.html).
It installs the types of core, `@blockr/core`, and those of blockr.ui,
`@blockr/ui`, from the installed R packages into `node_modules`. The
script `docs` writes the TypeScript reference into
`vignettes/articles/typescript`, which git ignores. TypeDoc writes the
reference from the `/** */` comments of the modules in `srcts/modules/`,
and fails on an export without one.

## The dock’s state

The dock keeps its state on the board, as the plugin state of the dock
plugin’s class, at `/plugins/blockr.dock/dock_plugin` ([A plugin’s
state](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#a-plugins-state)).
So undo, saving and other plugins see each change, and a change of
arrangement does not reach R. The state holds four properties:

- The property `views` holds every view by its id, with its name, the
  folder that it sits in, the key in `index` that orders it in the
  navigation, and its grid.
- The property `folders` holds every folder by its id, with its name,
  its folder and its key.
- The property `active` names the view that the board opens on.
- The property `visible` holds the sections that a block’s card shows,
  for each card that hides one.

A grid holds splits of tab groups, each child with its share of its
split, and a rail on each side. A rail holds its panels, the panel that
it shows, its width and whether it is collapsed. A panel names a block
by its id, or a plugin by the id of its class, as
`{ "plugin": { "package": "blockr.core", "id": "edit_board_plugin" } }`.
The vignette [Views and
grids](https://bristolmyerssquibb.github.io/blockr.dock/dev/articles/layouts.md)
builds the same state in R.

The build generates the state’s JSON Schema from the type `DockState`,
with the comment on each type and property as its description, which a
model reads too. The class’s `state` gives core that schema, the default
of the state and the `update`. The store checks the state against the
schema after every change. The default holds no view, since one default
serves every board and so cannot name a board’s blocks. The dock adds
the first view as it starts on a board ([Starting on a
board](#starting-on-a-board)).

### The `update`

The store calls the `update` with every change that it applies, undos
included, and adds the patches that the `update` returns to the same
step ([What follows from a
step](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#what-follows-from-a-step)).
The `update` keeps the dock’s state in step with the rest of the board:

1.  It takes each removed block’s panel out of every grid, and drops the
    block’s entry in `visible`.
2.  It moves each view and folder that sat in a removed folder up, into
    the folder that held the removed one.
3.  If `active` does not name a view, it makes the first view of the
    navigation active.
4.  It places the panel of each added block in the active view, at the
    default place, unless a view places it already.

It reads only the delta and the board, never the screen
([`update.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/state/update.ts)).

### The commands

The dock changes its state only through its commands. The class gives
core the commands, which core registers under the package of the class,
as `core.id("blockr.dock", "add_view")` names one ([The command
registry](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/command-registry.html)).
Each command returns one delta of patches inside the dock’s state. Each
is one undo step, except the four commands that change only what the
user looks at.

| Commands | What they do | Undo step |
|----|----|----|
| `add_view`, `remove_view`, `rename_view`, `move_view` | Add, remove, rename and move a view in the navigation | Yes |
| `add_folder`, `remove_folder`, `rename_folder`, `move_folder` | Add, remove, rename and move a folder | Yes |
| `activate_view` | Makes a view the active one | No |
| `add_panel`, `remove_panel`, `move_panel`, `resize_panel` | Add, remove, move and resize a panel in a view’s grid | Yes |
| `set_grid` | Replaces a view’s grid, as after a gesture | Yes |
| `activate_panel` | Has the tab group or rail that holds a panel show it | No |
| `collapse_rail` | Collapses a rail, or opens it | No |
| `show_panel` | Has the active view show a panel, and places the panel in the view if the view lacks it | No |
| `set_sections` | Sets the sections that a block’s card shows | Yes |

While the board option `sync_rails` is on, a command that collapses or
opens a rail, `collapse_rail` or `show_panel`, does so on every view
that has a rail on that edge. The descriptions of the commands and the
schemas of their args describe them to menus and to the assistant’s
tools. The skill `layout`, in
[`inst/assistant/skills/layout/SKILL.md`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/inst/assistant/skills/layout/SKILL.md),
teaches the assistant’s model the commands and the grids. Its test fails
if a command that it names goes or is renamed.

On a locked board, the store still applies a patch inside the dock’s
state, and the dock’s commands decide what the lock keeps ([The board
lock](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/store.html#the-board-lock)).
A reader still switches views and panels. The dock’s commands do not
add, rename, move or remove a view or a folder, add or remove a panel,
or set a card’s sections. The blockr options `lock_rearrange` and
`lock_resize`, each true unless set, say whether the lock also keeps
where each panel sits and the sizes of the splits and rails.

## Starting on a board

Core calls the frontend’s `render()` with the page’s element as the page
starts, and again as each later board opens ([Starting the
page](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/starting-the-page.html),
[The
frontend](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#the-frontend)).
Core awaits `render()` before it starts the scheduler.

``` mermaid
sequenceDiagram
    participant C as Core
    participant F as The dock's render()
    participant St as The store
    participant Sch as The scheduler
    participant P as The page
    C->>F: render() with the page's element and the navbar items
    F->>C: Reads the blockr options that the dock reads
    F->>St: The step on starting, as one delta that undo does not take back
    F->>Sch: Demands the blocks whose cards are on screen
    F->>C: Sets onScreen
    F->>P: Draws the bar, the active view, the options sidebar and the toasts
    F->>C: Returns the cleanup
    C->>Sch: start()
```

1.  The frontend reads the navbar items from `args`. R makes `args` with
    the method of
    [`frontend_args()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html)
    for the dock plugin’s class ([The bar](#the-bar)). It reads the
    blockr options that the dock reads as it draws: `narrow_breakpoint`,
    `narrow_group_fraction`, `spinner_delay_ms`, `dock_grid_size_tol`,
    `lock_resize` and `lock_rearrange`. If one of these blockr options
    has a value that the option does not take, `render()` fails with a
    message that names the value. Only `spinner_delay_ms` falls back to
    its default instead.
2.  It takes the step on starting, as one delta with the origin of the
    dock plugin’s class and `undo: false`
    ([`start.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/start.ts)):
    - If the dock’s state holds no view, it adds the view “Page”, with
      the id `page`, and makes it active. The view’s left rail holds the
      panels of the app’s plugins whose class has a `ui`, and one tab
      group holds the panel of each of the board’s blocks.
    - It removes from every view each panel of a plugin that the app
      does not run or whose class has no `ui`, since the dock cannot
      draw it.
    - If the URL’s query parameter `view` names a view by its id, it
      makes that view active.

    So undo never takes the user back to an empty page.
3.  It demands the blocks whose cards are on screen, at the evaluation
    priority 1, so that the scheduler evaluates the blocks of the
    opening view first ([Demands and one-time
    evaluations](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/evaluating-a-block.html#demands-and-one-time-evaluations)).
    It sets `onScreen` of `CoreApi` to those blocks and to the plugins
    whose panels are on screen
    ([`demand.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/demand.ts)).
4.  It starts to follow whether the logo on the bar turns, and makes the
    options sidebar its place for advanced actions ([Advanced
    actions](#advanced-actions)).
5.  It starts the toasts, and binds the shortcuts of the bar on the
    page’s document.
6.  It draws the page with React, on the one copy of React that core
    puts on the page: the bar, the active view with dockview, the
    options sidebar and the toasts.

The cleanup that `render()` returns undoes each of these steps except
the step on starting, which stays on the board. The demand is a function
of the board, which the scheduler calls again after every change. So the
demand follows the active view and its grid without a subscription of
its own. The dock holds what only the page needs outside the board, such
as whether the options sidebar is open and which folders are open in the
views menu. So nothing saves or undoes those values.

## Drawing a view

The dock draws the active view alone, with dockview, from the view’s
grid ([Drawing a
view](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.1#drawing-a-view)).
Nothing mirrors the layout in R.

1.  The function `gridToLayout()` turns the grid into the layout that
    dockview draws
    ([`layout.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/layout/layout.ts)).
    A tab group becomes a dockview group, a rail a dockview edge group,
    and a panel a dockview panel, whose tab shows the block’s name or
    the plugin’s.
2.  Dockview’s `fromJSON()` draws the layout, with
    `reuseExistingPanels`. Dockview then moves each panel that stays, so
    that what core mounted in it stays mounted, and disposes of the
    panels that leave.
3.  When the active view changes, the dock draws again
    ([`drawing.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/drawing.ts)).
    When the active view’s grid changes in another way, as after an undo
    or a command that another plugin runs, the dock compares the grid
    with what dockview shows. It draws again if the panels, the
    arrangement or a share differ. Otherwise it has dockview show the
    panels and open or collapse the rails that the grid says.

Under the board lock, the dock has dockview keep the sizes while
`lock_resize` is on, and turns dragging off while `lock_rearrange` is
on.

### A gesture

When the user drags a tab or a sash, dockview changes its layout first,
and the dock then writes the change into its state:

``` mermaid
sequenceDiagram
    actor U as The user
    participant D as Dockview
    participant Dr as The dock's drawing
    participant R as The command registry
    participant St as The store
    U->>D: Drags a sash, and lets go
    D->>Dr: The layout changed
    Dr->>Dr: layoutToGrid(), then gestureRuns()
    Dr->>R: set_grid
    R->>St: The command's delta
    St->>Dr: The board changed
    Dr->>D: Brings dockview to the stored grid
```

1.  While a pointer is down in the dock, the dock waits, so that it
    commits each gesture once, when the user lets go.
2.  The dock reads dockview’s layout back into a grid with
    `layoutToGrid()`.
3.  The function `gestureRuns()` compares that grid with the one that
    dockview showed before the gesture, and gives the command to run
    ([`gestures.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/layout/gestures.ts)):
    - The command `activate_panel`, if a tab group or rail shows another
      panel and nothing else changed.
    - The command `collapse_rail`, if a rail was collapsed or opened and
      nothing else changed.
    - The command `set_grid`, if anything else changed.
    - No command, if nothing changed.

    A split keeps the shares that dockview showed before, unless one of
    them changed by more than the blockr option `dock_grid_size_tol`
    during the gesture. Dockview derives its shares from whole pixels,
    and the shares move a little when the user resizes the window.
4.  The dock runs the command through core’s command registry, and the
    store applies its delta, with the patches of the `update`.
5.  While the store has not yet applied a command that the dock ran for
    a gesture, the dock leaves dockview as the user left it. Once the
    store has applied or refused every such command, the dock brings
    dockview to the stored grid.

If the board refuses a command, core tells the user why, through its
notification `board_edit_failed`. The dock does not raise a notification
of its own. The dock compares the new grid with what dockview showed,
rather than with the stored grid. So the dock does not run a command
when it draws dockview itself.

### Rails

Dockview always holds the edge groups of both rails, and the dock shows
a rail only while it holds panels. During a drag towards an edge, the
dock reveals the hidden rail there, collapsed, after a short wait, so
that a tab can be dropped onto it. The rail opens once a panel lands in
it. Dockview narrows a rail that a narrow dock cannot hold. So the dock
gives each rail its stored width back whenever the dock’s own size
changes.

### The narrow column

In a window narrower than the blockr option `narrow_breakpoint`, the
dock draws the narrow column in place of the grid
([`stack.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/layout/stack.ts)):

- The column stacks the view’s tab groups in reading order, and then its
  rails, one per row.
- Each row of a tab group is as tall as the wide grid makes the tab
  group, as a share of the window’s height. No row is taller than the
  share that the blockr option `narrow_group_fraction` gives.
- Dragging and resizing are off.

The dock follows the window as it is resized, and switches between the
grid and the column whenever the window crosses the breakpoint. In the
column, only two things count: which panel a row shows, and which panels
the row holds. So after a gesture there, the dock runs `activate_panel`
or `remove_panel`, as `columnRuns()` gives them.

## Panels

A panel shows the card of a block or the UI of a plugin ([A plugin’s
panel](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.4#a-plugins-panel),
[Block cards in the
dock](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.7)).

### A block’s card

The card holds a header, the errors about the block, and two sections,
`inputs` above `outputs`
([`card.tsx`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/card/card.tsx)):

- The header holds core’s block icon of the block’s class with its
  status dot, the block’s name, the toggles of the sections, and the “…”
  button. The “…” button opens core’s menu of board actions on the block
  ([Board
  actions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html)).
- Core mounts the block’s UI with `mountBlock()` in the section
  `inputs`, and the block’s output with `mountOutput()` in the section
  `outputs` ([Mounting
  modules](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html)).
  The card mounts both as dockview creates the panel, and ends both as
  dockview disposes of it. So both stay mounted while the panel sits
  behind another tab.
- The toggles show and hide the sections through the command
  `set_sections`, and the property `visible` of the dock’s state keeps
  which sections the card shows.
- The card sets how the output looks from the block’s status. A stale
  block’s output fades, and the output of a waiting or an invalid block
  gives way to one line that says why. The warnings and the messages
  about the block fold under the output.
- When the user clicks into the card, the card gives the block focus in
  `CoreApi`, so that a plugin such as the assistant knows which block
  the user is looking at.
- The board option `compact` turns the header into an eyebrow over the
  block’s content.

Under the board lock, the card mounts the UI only of a block that the
board lock leaves open.

### A plugin’s panel

The dock places each plugin whose class has a `ui` in a panel of its own
([`dock.tsx`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/dock.tsx)):

- When dockview draws the panel, the dock mounts the plugin’s UI in the
  panel’s frame with `mountPlugin()`.
- The dock gives dockview the renderer “always”, under which dockview
  keeps the content of every panel on the page. So a panel behind
  another tab, or on a collapsed rail, stays mounted, and its UI keeps
  what it holds, such as a scroll position.
- Dockview drops the panel when the user closes its tab, when the active
  view changes to one that does not show the panel, or when another
  board opens. The dock then ends the mount.

### Adding a panel

The panel picker lists the board’s blocks and the app’s plugins with a
`ui` that the active view does not show
([`panel-picker.tsx`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/panel-picker.tsx)).
The “+” in the header of each tab group opens the panel picker, and so
does the button “Add panel” of an empty view. When the user picks a
block or a plugin, the picker runs the command `add_panel` on the active
view. From a tab group’s “+”, the panel becomes a new tab in that group.
From an empty view, the panel goes to the default place. Under the board
lock, the dock does not draw the “+”, the close button on a tab or the
picker, and an empty view says “This view is empty”.

## The places that the dock offers plugins

A plugin reaches the dock through core’s `CoreApi` alone, and never
imports the dock’s code ([What a frontend offers other
plugins](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#what-a-frontend-offers-other-plugins)).
Core hands the dock what a plugin asks to show, and the dock decides
where it shows. The vignette [How a plugin uses the dock’s
panels](https://bristolmyerssquibb.github.io/blockr.dock/dev/articles/plugins.md)
shows the same places from a plugin’s package.

### Showing a block or a plugin

A plugin asks core to show a block or a plugin through `show()` of
`CoreApi`. Core then calls the frontend’s `show()` with the board object
([Showing a block or a
plugin](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/plugins.html#showing-a-block-or-a-plugin)).
The dock’s `show()` runs its command `show_panel`, which has the active
view show the panel:

- If the view holds the panel, the tab group or rail that holds it shows
  it, and a collapsed rail opens.
- If the view does not hold the panel, the command places it at the
  default place.
- The command never switches views, and does not take an undo step.

On a locked board whose active view lacks the panel, the command fails
its preflight. Then `show()` shows nothing. For a block, core has given
the block focus all the same.

### Notifications

The dock shows each notification of `CoreApi` in one place
([`notifications.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/notifications.ts)):

| A notification about | Where it shows |
|----|----|
| A block | On the block’s card, whoever raised it: the errors above the sections, and the warnings and the messages folded under the output |
| A plugin with a panel in the active view | In the plugin’s panel, which the plugin draws. The panel’s tab shows a dot while a warning or an error about the plugin holds, and the tab’s tooltip holds their messages |
| A plugin with a `ui` but without a panel in the active view | A toast with the link “Show panel”. The link makes the first view that holds the panel the active one and shows the panel there. If no view holds the panel, the link adds it to the active view |
| Anything else: the board, a link, a stack, a board option, or a plugin without a `ui` | A toast |

The toasts are those of blockr.ui, in the window’s bottom right corner
([`toasts.tsx`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/toasts.tsx)).
A message’s toast fades after five seconds, while a warning’s or an
error’s toast stays until the user closes it. A toast goes as soon as
core withdraws its notification.

### Advanced actions

Core calls the frontend’s `advanced()` to show an advanced action that a
menu or a trigger opens, unless the caller of `menu()` or `trigger()`
shows it in a place of its own ([Advanced
actions](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/board-actions.html#advanced-actions)).
The dock shows the advanced action in its options sidebar
([`advanced.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/advanced.ts)):

``` mermaid
sequenceDiagram
    actor U as The user
    participant C as Core
    participant A as The dock's advanced()
    participant SB as The options sidebar
    U->>C: Opens an advanced action from a menu
    C->>A: advanced() with the title, the target, mount() and close()
    A->>SB: Opens the sidebar on the advanced action
    SB->>C: mount() into the sidebar's body
    U->>C: Applies the advanced action, which calls done()
    C->>A: Calls the function that advanced() returned
    A->>SB: Closes the sidebar
```

1.  The sidebar opens on the advanced action, titled with the board
    action’s label, in place of what it showed.
2.  The sidebar has core render the advanced action through `mount()`.
3.  Once `done()` ends the advanced action, core calls the function that
    `advanced()` returned, and the sidebar closes.

When the user closes the sidebar, or the options button shows the board
options in place of the advanced action, the dock calls `close()`, which
ends the advanced action. Without a board that the dock draws,
`advanced()` throws, so that core shows the advanced action in its
dialog.

### Board options in the options sidebar

The options button on the bar opens the options sidebar on the board
options
([`options-sidebar.tsx`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/options-sidebar.tsx)).
The sidebar shows each board option that the board holds, under its
category. Those are the board options of the dock plugin’s class, of
every other plugin class that runs, of the renderers whose outputs show
and of the blocks’ UIs. A category mounts the UI of each of its board
options with `mountOption()`, and only while the category is expanded
([Mounting a board option’s
UI](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/mounting-modules.html#mounting-a-board-options-ui)).
A Reset button by a board option sets its default again, since undo
never takes back the value of a board option. The sidebar shows the
board options on a locked board too, since the board lock leaves them
open.

### The storage controls

The bar draws the storage controls that the app’s storage plugin gives
([What a storage plugin gives a
frontend](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/storage.html#what-a-storage-plugin-gives-a-frontend)).
The dock calls `controls()` afresh each time it draws the bar and each
time the user presses a key. So it draws and runs what the plugin gives
at that moment
([`storage.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/storage.ts)).
When the user presses a key, the dock runs the first button whose
shortcut matches the key, unless the button is disabled. If `controls()`
throws, a warning that names the plugin’s package takes the place of the
controls.

### A module on the bar

A module item on the bar loads a module that a package offers, by the
package and the id that the item holds, through `module()` of `CoreApi`
([A module on the
bar](https://github.com/BristolMyersSquibb/blockr/wiki/Rewrite-1.2.5#a-module-on-the-bar)).
The module declares the major of core’s JS API that it was built
against. Its default export has a `render()`, which the dock calls with
the item’s element, `CoreApi` and a signal. If the module fails to load
or to draw, a warning takes its place, and the rest of the bar works.

## The bar

The bar across the top draws the navbar items in one row, in their order
([`navbar.tsx`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/navbar.tsx)).
An app script gives them to
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/reference/serve.html)
in `navbar`, and the method of R’s
[`frontend_args()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html)
for the dock plugin’s class checks them as the app starts. R’s reply to
`hello` carries them, and core passes them to the frontend’s `render()`
in `args`. So no board and no file holds the bar.

R writes each item as an object of its kind
([`navbar-items.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/navbar-items.ts)):

- A part is one of the dock’s own parts, by its id.
- A storage item draws one of the storage plugin’s controls, by the
  control’s id.
- A link has its label and its URL.
- A menu has its label and the links and menus that it holds.
- A module item names the package and the id of a module ([A module on
  the bar](#a-module-on-the-bar)).

The dock’s own parts are these:

| Part | What it does |
|----|----|
| The logo | Turns while a block that the dock demands reads stale or unevaluated, once the delay of the blockr option `spinner_delay_ms` is up ([`busy.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/busy.ts)) |
| The board’s name | Turns into a field when the user clicks it, and the field runs core’s command `change_board` with the name that the user gives |
| The storage controls | Draw the controls of the storage plugin, except those that a storage item places apart |
| Undo and Redo | Run the store’s `undo()` and `redo()`, which take back and apply again the board’s last step, whoever took it |
| The spacer | Takes the free space, so that what follows it sits at the right end |
| The views menu | Lists the views and folders, and adds, renames, moves and removes them in its manage mode, through the dock’s commands ([`views-menu.tsx`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/views-menu.tsx)) |
| The read-only pill | Shows while the board lock is on |
| The options button | Opens the options sidebar on the board options |

The views menu lists the views and folders of the navigation in a tree
of blockr.ui. Each folder lists its views and folders in the order of
their keys in `index`. When the user presses a view’s item, the views
menu runs `activate_view`, under every lock. While the board option
`view_tabs` is on, the views menu draws a line of tabs under the bar’s
row instead, with a tab for each view and folder at the top of the
navigation. The dock binds the shortcuts of the bar on the page’s
document: undo on Mod+Z, redo on Mod+Shift+Z or Mod+Y, and the shortcut
of each button among the storage controls
([`shortcuts.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/shortcuts.ts)).

## Board options

The dock defines three board options, each the default export of its
module in `srcts/modules/`
([`options.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/options/options.ts)):

| Board option | What it turns on | Default |
|----|----|----|
| `compact` | A compact header on each block’s card, an eyebrow over the block’s content | `false` |
| `view_tabs` | The views as a line of tabs under the bar | `false` |
| `sync_rails` | Collapsing and opening a rail on every view at once | `true` |

Each default is a function of `CoreApi` that reads the blockr option of
the board option’s name through `blockrOption()`, so that a deployment
still sets the default. If nothing sets that blockr option, the default
is the value in the table. Each UI is a checkbox of blockr.ui, bound to
the board option’s value through core’s `useValue()`. The build writes
the schema of each board option’s value beside the board option’s
module. R reads that schema to write the value that an app script gives
a board option. The method of R’s
[`plugin_options()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html)
for the dock plugin’s class names the three and core’s `dark_mode`, and
R sends their ids in its reply to `hello`. So core gives each board that
lacks a value for one of them its default as the board opens, before the
dock draws it. Core’s guide [The UI modules of block classes and board
options](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/ui-modules.html#cores-board-options)
describes how core defines board options and mounts their UIs.

## The module `assistant`

The module `assistant` tells blockr.assistant’s model what the dock’s
state holds now. The package lists it in R, in the `modules` of its
`._BLOCKR_MODULES_`, so that its id is `assistant` within blockr.dock.
Each time the assistant calls its model, it loads the module through
`module()` of `CoreApi`. It calls `describe()` of the module’s default
export with the id of the plugin’s class and the plugin’s state. For the
dock’s class, `describe()` returns a line that names the active view,
and then a line for each view, in the order of the navigation, with the
panels that its grid places:

``` text
The active view is Analysis (id: v1).
- Analysis (id: v1): iris, head, plot, blockr.assistant::assistant_plugin, blockr.core::edit_board_plugin
- Overview (id: v2): empty
```

It returns no lines for another plugin class, and none if the board
holds no state for the dock. It throws if the state does not have the
shape of the dock’s state, and the assistant then raises the error and
leaves the lines out. The dock needs no dependency on blockr.assistant
for the module, as for its skill `layout`.

## The modules

### The dock’s frontend

- **Entry point:**
  [`srcts/modules/dock/index.tsx`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/index.tsx),
  which the build bundles into `inst/js/dock.js`.
- **Data:** the state of the options sidebar, the folders that are open
  in the views menu, and the toasts that faded or that the user closed,
  each for the page and outside the board. The board holds the dock’s
  state.
- **Calls:** the state, the commands, the layout, the board options and
  the icons, core’s `CoreApi`, its React SDK and its components, such as
  the block icon and the status dot, blockr.ui’s components, and
  dockview.
- **Tests:**
  [`index.test.tsx`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/index.test.tsx),
  [`commands.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/commands.test.ts),
  [`drawing.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/drawing.test.ts),
  [`start.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/start.test.ts),
  [`card.test.tsx`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/card/card.test.tsx),
  [`navbar.test.tsx`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/navbar.test.tsx),
  [`views-menu.test.tsx`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/views-menu.test.tsx),
  [`options-sidebar.test.tsx`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/options-sidebar.test.tsx),
  [`advanced.test.tsx`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/advanced.test.tsx),
  [`toasts.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/toasts.test.ts),
  and the tests beside the module’s other files. The tests start the
  dock through
  [`testing.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/testing.ts),
  on core’s `CoreApi` for tests, with R played from the fixtures of
  core’s wire protocol, so that they need neither R nor a browser ([The
  CoreApi for
  tests](https://bristolmyerssquibb.github.io/blockr.core/dev/articles/build-and-tests.html#the-coreapi-for-tests)).
- **Reference:** [Dock
  plugin](https://bristolmyerssquibb.github.io/blockr.dock/dev/articles/typescript/Dock-plugin.md).

### The state

- **Entry point:**
  [`srcts/state/index.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/state/index.ts).
- **Data:** none of its own. It defines the dock’s state, which the
  board holds.
- **Calls:** core’s ids, from `@blockr/core/ids`, and
  fractional-indexing, for the keys in `index`.
- **Tests:**
  [`grid.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/state/grid.test.ts),
  [`update.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/state/update.test.ts),
  [`navigation.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/state/navigation.test.ts)
  and
  [`json.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/state/json.test.ts).

### The commands

- **Entry point:**
  [`srcts/commands/index.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/commands/index.ts).
- **Data:** none.
- **Calls:** the state, and the board options, for `logicalOption()` and
  `numericOption()`, which read a blockr option.
- **Tests:**
  [`commands.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/dock/commands.test.ts),
  which runs the commands on the dock that the tests start, and
  [`layout-skill.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/commands/layout-skill.test.ts),
  which checks the skill `layout` against the commands.

### The layout

- **Entry point:**
  [`srcts/layout/index.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/layout/index.ts).
- **Data:** none.
- **Calls:** the state, and dockview, for its `Orientation` and the
  types of its layout.
- **Tests:**
  [`layout.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/layout/layout.test.ts),
  [`gestures.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/layout/gestures.test.ts)
  and
  [`stack.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/layout/stack.test.ts).

### The board options

- **Entry points:**
  [`srcts/options/index.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/options/index.ts),
  and the modules
  [`compact-option`](https://github.com/BristolMyersSquibb/blockr.dock/tree/js-state/srcts/modules/compact-option),
  [`view-tabs-option`](https://github.com/BristolMyersSquibb/blockr.dock/tree/js-state/srcts/modules/view-tabs-option)
  and
  [`sync-rails-option`](https://github.com/BristolMyersSquibb/blockr.dock/tree/js-state/srcts/modules/sync-rails-option),
  which the build bundles into `inst/js`.
- **Data:** none.
- **Calls:** core’s React SDK, for `useValue()`, and the checkbox of
  blockr.ui.
- **Tests:**
  [`options.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/options/options.test.ts).
- **Reference:** [Board
  options](https://bristolmyerssquibb.github.io/blockr.dock/dev/articles/typescript/Board-options.md).

### The module `assistant`

- **Entry point:**
  [`srcts/modules/assistant/index.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/assistant/index.ts),
  which the build bundles into `inst/js/assistant.js`.
- **Data:** none.
- **Calls:** the state.
- **Tests:**
  [`index.test.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/modules/assistant/index.test.ts).
- **Reference:** [Views for the
  assistant](https://bristolmyerssquibb.github.io/blockr.dock/dev/articles/typescript/Views-for-the-assistant.md).

### The icons

- **Entry point:**
  [`srcts/icons/index.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/icons/index.ts),
  the one place in the dock’s code that imports the icons of Lucide,
  from `@blockr/ui/icons`.
- **Data:** none.
- **Calls:** no other module.
- **Tests:** none of their own.

### The build

- **Entry point:**
  [`srcts/build/build.ts`](https://github.com/BristolMyersSquibb/blockr.dock/blob/js-state/srcts/build/build.ts),
  which `npm run build` runs.
- **Data:** none.
- **Calls:** core’s build preset and `typeSchemas()`, from
  `@blockr/core/build`, the vendor check, `staticImports()`,
  `bundledPackages()`, `licenses()` and `themeCheck()`, from
  `@blockr/ui/build`, and esbuild.
- **Tests:** none of its own. CI fails if a rebuild changes a file in
  `inst/js`.
