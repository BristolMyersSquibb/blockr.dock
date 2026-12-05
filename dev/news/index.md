# Changelog

## blockr.dock 0.2.1

- The views menu, the menus of the folders’ tabs and the views menu’s
  manage mode list the views and folders in a tree of blockr.ui, in a
  popover of blockr.ui
  ([\#647](https://github.com/BristolMyersSquibb/blockr.dock/issues/647)).
  React Aria opens each popover in a portal at the end of the page’s
  body, rather than in the browser’s top layer.

  - As the views menu opens, the keyboard’s focus goes to the active
    view, which shows in weight 600. The arrow keys move through the
    views and folders and open and close a folder, and Tab moves on to
    “Manage views” and “Show views as tabs”.
  - In manage mode, the button at the start of each row drags its view
    or folder, with the pointer or the keyboard. A line between two
    rows, or a ring around the folder that it would go into, shows where
    it would land. The tree offers no drop that leaves a view or folder
    where it is, and no drop of a folder into itself.
  - The name, the field that renames it, the cross and the question that
    the cross asks stay in the row, with blockr.ui’s buttons and
    tooltips.

- A card’s “…” button opens core’s menu of board actions on the block,
  in place of the dock’s own menu
  ([\#713](https://github.com/BristolMyersSquibb/blockr.dock/issues/713)).
  So the menu offers what every menu of the block offers, the board
  actions that other plugins register included. Rename, Append block,
  Copy block ID and Remove block come from core now, beside its other
  board actions that apply to the block, such as Create link and Edit
  inputs. The dock’s “+” menu for Append block goes, since core draws
  Append block’s quick action in the menu. A double-click on the block’s
  name still renames the block in place.

- The dock shows the advanced actions of board actions in its options
  sidebar, in place of core’s dialog
  ([\#713](https://github.com/BristolMyersSquibb/blockr.dock/issues/713)).
  The sidebar shows one thing at a time: an advanced action, titled with
  its board action’s label, or the board options, which the options
  button shows again in its place. The sidebar closes once the advanced
  action has run its edit.

- The options sidebar has no pin any more
  ([\#713](https://github.com/BristolMyersSquibb/blockr.dock/issues/713)).
  It lies over the page, and Escape or a press outside it closes it.

- The dock draws its tooltips, the bar’s menus and links, its folds, its
  toggles, the line of views as tabs and its toasts with blockr.ui’s
  components
  ([\#646](https://github.com/BristolMyersSquibb/blockr.dock/issues/646)).
  React Aria opens each overlay among them in a portal at the end of the
  page’s body, rather than in the browser’s top layer. So an overlay of
  blockr.ui that opens from one of them shows above it.

  - Each tooltip is blockr.ui’s, which shows after its delay of 500 ms.
    The tooltip of what takes no focus, such as a block’s name on its
    card, the logo and the read-only pill, follows the pointer on it. So
    does a tooltip that names a label in full where the bar cuts it
    short.
  - The bar’s menus, among them the storage plugin’s, are blockr.ui’s
    menus. A link in them opens in a tab of its own, and a menu in them
    opens beside its row. A button’s shortcut shows at the item’s right,
    its tooltip, such as why it is disabled, shows as a muted line below
    it, and the arrows pass over a status.
  - A card’s sections and the fold of its warnings and messages are
    disclosures of blockr.ui, and so are the categories of the options
    sidebar, of which several may be expanded at once. A folded section
    still hides what it holds, so that core asks R for no output there.
  - The card’s toggles and padlock are toggle buttons of blockr.ui.
  - A link of the bar is blockr.ui’s link, and the line of views as tabs
    is a toolbar of blockr.ui, through which the arrow keys move the
    focus.
  - The toasts are blockr.ui’s, which sit above every other overlay, so
    that a modal that a plugin opens covers none. React Aria pauses the
    five seconds of every message’s toast while the pointer rests on the
    toasts or the keyboard’s focus is in them. The vignette “How a
    plugin uses the dock’s panels” now tells a plugin to open what needs
    more room in an overlay of blockr.ui, rather than in the top layer.

- The dock draws its icons with blockr.ui’s `Icon`, from Lucide’s icons
  that `@blockr/ui/icons` offers, in place of SVG of its own
  ([\#674](https://github.com/BristolMyersSquibb/blockr.dock/issues/674)).
  Each icon is Lucide’s shape, drawn in the stroke of blockr.ui’s icons.
  So the padlock on the read-only pill and over a locked board’s empty
  view is an outline where it was filled, and short bars cross the lines
  of the sliders where round knobs sat.

- A block’s card draws core’s block icon and status dot, in place of the
  dock’s copies of them
  ([\#675](https://github.com/BristolMyersSquibb/blockr.dock/issues/675)).
  So the card draws them as core’s cards and the DAG’s nodes do. The dot
  sits on the block icon’s lower right corner. Each names what it shows
  in a tooltip of blockr.ui, which shows after 1.5 seconds. The block
  icon and the dot take the focus, so that the keyboard reaches their
  tooltips too. The rows of the “+” menu and of the panel picker draw
  core’s block icon as well.

- The dock draws with blockr.ui’s components and takes its look from
  blockr.ui’s theme variables
  ([\#673](https://github.com/BristolMyersSquibb/blockr.dock/issues/673)).
  Its pickers, the block’s menu, its buttons and the checkbox of its
  board options are blockr.ui’s, where they were core’s React SDK’s. Its
  cards, its bar, its options sidebar, its toasts and the frame of
  dockview’s panels take each colour, face, size of text, radius and
  shadow from a theme variable, such as `--bk-color-card`, and keep
  blockr.ui’s defaults. So they wear the colours of the menus, lists and
  fields that open in the dock, in dark mode too. Dark mode follows the
  attribute `data-bk-mode`, which core’s board option `dark_mode` sets.
  Secondary and disabled text take the one muted grey, a disabled button
  draws at half its opacity, and the logo takes the brand colour,
  `primary`. Each padding, margin and gap, and the height of each
  control and row, is a multiple of the unit `--bk-spacing`, out of a
  few steps that fold sizes a pixel or two apart: at the default unit,
  the rows of a menu are 32 pixels high, the icon buttons 24 and the
  badges 20.

- The dock describes its views and the active view to blockr.assistant’s
  model, through a module named `assistant`
  ([\#687](https://github.com/BristolMyersSquibb/blockr.dock/issues/687)).
  The package offers the module in the `modules` of its
  `._BLOCKR_MODULES_`, so that its id is `assistant` within blockr.dock.
  As each call of the model goes out, the assistant calls the module’s
  `describe()` with the dock’s state. The lines that it returns name the
  active view. Then they list each view in the order of the navigation,
  with the panels that its grid places. So the assistant need not know
  the shape of the dock’s state.

- The panel picker and the “+” menu of a card draw with core’s React SDK
  ([\#630](https://github.com/BristolMyersSquibb/blockr.dock/issues/630)).
  Each opens below its button in React Aria’s portal at the end of the
  page’s body, with its caption, a search field and a menu. They list
  the same rows as before, and the search still keeps the rows that hold
  every word typed. Append block opens the “+” menu at once, and the “+”
  of a tab group and the “Add panel” button of an empty view are the
  SDK’s Button. The keys are React Aria’s. Enter picks the row that the
  arrows moved to, or once the user has typed, the first row that the
  search keeps. Escape clears the search before it closes the picker.

- The block’s menu of a card and the dock’s buttons draw with core’s
  React SDK
  ([\#645](https://github.com/BristolMyersSquibb/blockr.dock/issues/645)).
  The menu opens below the “…” button in React Aria’s portal at the end
  of the page’s body, and holds Rename, Append block, Copy block ID and
  Remove block, as before. The storage plugin’s buttons, Undo, Redo and
  Options on the bar, and Close, Expand all and Reset in the options
  sidebar, are the SDK’s Button, in the dock’s look. The options sidebar
  no longer closes as the user picks from an overlay that a board
  option’s UI opened, such as the list of a select, which React Aria
  draws outside the sidebar.

- The dock shows the notifications about a plugin by the plugin’s panel
  ([\#637](https://github.com/BristolMyersSquibb/blockr.dock/issues/637)).
  The panel’s tab shows a dot while a warning or an error about the
  plugin holds, in the danger colour for an error and in amber for a
  warning. The dot shows on a tab behind another and on a collapsed rail
  too. The tab’s tooltip holds their messages, the errors first, and a
  screen reader reads them as the tab’s description. Where the active
  view holds no panel of the plugin, each notification about the plugin
  shows as a toast, whose link “Show panel” makes the first view that
  holds the panel the active one, or adds the panel to the active view
  where no view holds it. The toast goes once the active view holds the
  panel, and comes back where the active view changes to one that holds
  none. A block’s card now shows what a plugin raises about the block
  too.

- The examples in `inst/examples` are back for the new stack, each
  changed as the migration notes say
  ([\#587](https://github.com/BristolMyersSquibb/blockr.dock/issues/587)).
  Beside `empty`, eight come back: `edit-board`, `locked-dock`,
  `narrow-stack`, `navbar`, `rails`, `serdes`, `views` and `view-tabs`.
  The example `narrow-stack` takes in `sized-grid`, and `rails` takes in
  `rail-sync`. Each runs as
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/reference/serve.html)
  serves it, and core’s Edit board plugin takes the place of the Edit
  board extension. The `views` example places that plugin where it
  placed the DAG, since blockr.dag has no plugin yet. The examples of
  what the new stack drops are gone: `edit-add`, `panel-ops`,
  `sidebar-inputs`, `sidebar-menus`, `sidebar-owner` and
  `static-widget`. So are `block-status`, `multi-view` and
  `single-page`, since other examples and the tests cover what they
  showed.

- A block’s card shows the block’s status, the look of its output by
  status and the notifications about the block
  ([\#579](https://github.com/BristolMyersSquibb/blockr.dock/issues/579)).
  The status dot on the block icon shows each of the six statuses, and
  reads failed while an error about the block’s output holds, unless the
  block is stale. The output fades while the block is stale, takes no
  room while it failed, and gives way to the status note while it waits
  or is invalid. The note says in one line what the block lacks. The
  card shows every notification about the block, whatever its severity.
  Errors show above the sections, and warnings and messages fold under
  the output behind their counts, as in blockr.dock 0.2.0. Each shows as
  text, without the ANSI escapes of cli’s styling.

- The options button on the bar opens the dock’s options sidebar
  ([\#583](https://github.com/BristolMyersSquibb/blockr.dock/issues/583)).
  The sidebar lists the categories of the board options that the board
  holds as an accordion, whose categories the user expands in place,
  several at once. Each category is a card, as each section of core’s
  Edit board plugin is. An expanded category shows the UI of each of its
  board options, which core mounts, on a row of its own, with a rule
  between rows. Each category shows how many board options it holds. A
  Reset button by the UI of a board option whose value differs from its
  default sets the default again, which undo cannot do. A button in the
  sidebar’s header expands every category, or collapses them all, and
  the summary of an expanded category stays in view as the sidebar
  scrolls. The categories come in alphabetical order, and so do the
  board options in a category, by their labels. A category that the user
  expanded stays expanded as the sidebar closes and opens again. The
  sidebar shows the board options on a locked board too, since the board
  lock leaves them open. The sidebar lies over the page, and Escape or a
  press outside it closes it. Tab and Shift+Tab keep the focus inside
  the sidebar. The sidebar holds no field for the board’s name, which
  the bar shows, and no code export, which becomes blockr.code’s plugin.

- The bar’s views menu lists the views and folders of the board in the
  order of the navigation, with what each folder holds below it
  ([\#582](https://github.com/BristolMyersSquibb/blockr.dock/issues/582)).
  A folder opens and closes in the menu. Which folders are open stays on
  the screen, and the board does not keep it. As the menu opens, the
  folders that hold the active view open with it. A pick of a view makes
  it the active view, under every lock too. On a board without the board
  lock, “Manage views” adds, renames, moves and removes views and
  folders: a drag by a row’s grip moves a view or a folder, into a
  folder where it lets go over the folder’s row. The row “Show views as
  tabs” turns the board option `view_tabs` on and off. While `view_tabs`
  is on, the views show as a line of tabs under the bar, with a tab for
  each view and folder at the top, and a folder’s tab opens a menu of
  what the folder holds.

- The dock draws a card in each block’s panel
  ([\#578](https://github.com/BristolMyersSquibb/blockr.dock/issues/578)).
  Its header holds the block’s mark, its name, the Controls and Preview
  toggles, the padlock and the “…” button. A double-click on the name
  renames the block, the toggles run the dock’s command `set_sections`,
  and the padlock sets the block’s lock through core’s `change_block`.
  The menu holds Rename, Append block, which opens the dock’s “+” menu
  of block classes, Copy block ID and Remove block. Core mounts the
  block’s UI and its output in the card’s two sections, which fold as
  they close and stay mounted while closed. The Controls toggle shows
  once the block’s UI has drawn anything. The board option `compact`
  turns each header into an eyebrow. A block takes focus in
  `CoreApi.focus` as the user clicks into its card or onto its tab, or
  moves the keyboard’s focus into its card. On a locked board, the card
  has no toggle, no padlock and no rename, its menu holds Copy block ID
  alone, and it mounts the UI only of a block that the board lock leaves
  open. The card’s menus, the panel picker and the bar’s menus are one
  kind of menu, a popover below its button, or beside its row for a menu
  inside a menu. Each keeps the focus in its search, or on itself where
  it has none, while the arrows move the active row, and the panel
  picker lists each block with the mark of its class.

- The dock plugin prints the views menu as a tree, and then each view
  with its grid, in the order of the menu
  ([\#603](https://github.com/BristolMyersSquibb/blockr.dock/issues/603)).
  In the tree, each folder shows its name, with what it holds below it,
  and each view its id, with “(active)” for the active view. The print
  marks the panel of each block whose card hides a section with the
  sections that the card shows: “i” for its inputs, “o” for its outputs
  and “n” for neither. A board that holds the plugin prints it the same
  way.

- The print of a grid shows each tab group and each rail on one line,
  with the share of each child of a split before it, as
  `30%: a (active), b`
  ([\#603](https://github.com/BristolMyersSquibb/blockr.dock/issues/603)).
  It leaves out the orientation of a split with fewer than two children,
  and the share of an only child, since neither says anything of the
  layout. The print of a view says on its first line how its grid’s top
  split divides, in place of the grid’s own first line.

- The dock draws the bar across its top, from the navbar items that R
  hands its frontend
  ([\#581](https://github.com/BristolMyersSquibb/blockr.dock/issues/581)).
  By default, the bar holds the logo, the board’s name, the controls of
  the app’s storage plugin, Undo and Redo, the read-only pill under the
  board lock, and the options button. The logo turns while R evaluates a
  block that the dock demands, once the delay of the blockr option
  `spinner_delay_ms` is up. A click on the board’s name renames the
  board, but not under the board lock. Undo and Redo follow the board’s
  history, and run on Mod+Z, and on Mod+Shift+Z or Mod+Y, outside text
  fields. The dock draws every kind of storage control in the bar’s
  look, binds the shortcut of each button, and logs a button whose
  `run()` rejects. A
  [`navbar_storage()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/navbar.md)
  item draws one control apart from the rest. Links open in a new tab,
  and menus hold links and further menus. A
  [`navbar_item()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/navbar.md)
  loads a module that a package offers, which draws the item, and a
  module that cannot draw leaves a warning in its place. On a narrow
  bar, the board’s name and then the storage controls cut their labels
  short, and show them in full as the tooltip.

- The dock gives the assistant’s model its guidance on arranging views,
  as the skill `layout` in `inst/assistant/skills`
  ([\#597](https://github.com/BristolMyersSquibb/blockr.dock/issues/597)).
  The assistant lists the skill in the catalogue of its system prompt in
  every app that runs the dock, and the model reads it before it
  arranges a view. The skill teaches the dock’s views and folders, its
  grids and the commands that change them. It takes the place of the
  skill of that name that blockr.assistant gave for its view tools. A
  deployment’s own skill named `layout` takes the place of the dock’s.

- The dock carries out core’s `show()`, through which a plugin shows a
  block or a plugin under every frontend
  ([\#599](https://github.com/BristolMyersSquibb/blockr.dock/issues/599)).
  The dock’s frontend runs its command `show_panel` with what `show()`
  was given. The command has the active view show the panel, and adds
  the panel at the default place where the view lacks it. It never
  switches views. Where the panel sits on a collapsed rail, it opens the
  rail, on every view that has a rail on that edge while the board
  option `sync_rails` is on. It takes no undo step, even where it adds
  the panel, so the next Undo takes back the user’s last edit, and the
  redo steps stay as they were. On a locked board, it adds no panel,
  while the block still takes focus. The dock also sets
  `CoreApi.onScreen` to the blocks and the plugins whose panels are on
  screen, by the rule of its demand: the panel that each tab group of
  the active view shows, and that of each open rail.

- The dock places each plugin whose class has a `ui` in a panel of its
  own, and mounts the plugin’s UI there with core’s `mountPlugin()`
  ([\#584](https://github.com/BristolMyersSquibb/blockr.dock/issues/584)).
  The UI fills the panel’s body. It stays mounted behind another tab and
  on a collapsed rail. Dockview hides it there, and the UI keeps what it
  holds, such as a scroll position. The dock runs the UI’s cleanup once
  the panel goes. A “+” in the header of each tab group opens the panel
  picker. The picker lists the blocks that the active view does not
  show, then, under “Plugins”, each plugin with a `ui` that the view
  does not show. A search field at its top, which has the focus as the
  picker opens, filters them. A pick from a tab group’s “+” adds the
  panel as a new tab of that group. An empty view says “Start by adding
  a panel”, with a button that opens the picker, whose pick goes to the
  default place. Under the board lock, the dock draws no “+”, and an
  empty view says “This view is empty”. A rail is 500 pixels wide unless
  a grid gives its width, rather than 260, so that a plugin’s UI has
  room, and
  [`rail()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md)
  takes 500 unless given. The dock draws in the face of core’s UIs, so
  its tabs match them.

- The dock shows as a toast every notification of `CoreApi` that no card
  shows
  ([\#580](https://github.com/BristolMyersSquibb/blockr.dock/issues/580)).
  It leaves a notification about a block to the block’s card. Every
  other notification shows as a toast, such as the error that core
  raises for a refused gesture. The toasts stack in the window’s bottom
  right corner, and each names what its notification concerns. A
  message’s toast fades after five seconds, but not while the pointer
  rests on it, and a warning’s or an error’s stays until the user closes
  it. A toast shows its message as text, without the ANSI escapes of
  cli’s styles.

- The dock draws the active view with dockview, from the board in the
  client
  ([\#577](https://github.com/BristolMyersSquibb/blockr.dock/issues/577)).
  Each tab group of the view’s grid becomes a dockview group, each rail
  an edge group, and each panel a dockview panel, whose tab shows the
  block’s name or the plugin’s. After each gesture, the dock reads
  dockview’s layout back into a grid, once, as the user lets go. Where
  only the shown tab or a rail’s collapse changed, it runs
  `activate_panel` or `collapse_rail`, and where anything else changed,
  `set_grid`. As the grid changes through an undo or another origin’s
  command, dockview moves its panels, so that what core mounted in them
  stays mounted. In a window narrower than the blockr option
  `narrow_breakpoint`, the dock stacks the view’s tab groups and rails
  in one column. A board without views opens on the view “Page”, with
  the panels of the app’s plugins on its left rail and the blocks in one
  tab group. The dock demands the blocks whose cards are on screen.

- The dock plugin’s class registers the dock’s 18 commands
  ([\#573](https://github.com/BristolMyersSquibb/blockr.dock/issues/573)).
  They add, rename, move and remove views and folders, and switch the
  active view. They place, move, remove, resize and show panels, set a
  view’s grid, collapse or open a rail, and set the sections of a
  block’s card. Each command returns one delta of patches inside the
  dock’s state. Core registers them under blockr.dock, as
  `core.id("blockr.dock", "add_view")` names one. Each is one undo step,
  except `activate_view`, `activate_panel`, `show_panel` and
  `collapse_rail`. On a locked board, a reader can still switch views,
  show another tab, and collapse or open a rail. No command adds,
  renames, moves or removes a view or folder there, or adds or removes a
  panel. A command moves or resizes a panel only where the blockr
  options `lock_rearrange` or `lock_resize` are `FALSE`. A command that
  refuses to run names each failure on a line of its own, as core’s
  commands do
  ([\#615](https://github.com/BristolMyersSquibb/blockr.dock/issues/615)).
  Core logs no error for such a refusal.

- The vignette “Migration notes for app scripts” lists each change that
  an app script of blockr.dock 0.2.0 needs to run on version 0.2.1
  ([\#585](https://github.com/BristolMyersSquibb/blockr.dock/issues/585)).
  It is written so that an AI can apply it to a script. It says how a
  board that version 0.2.0 saved converts through blockr.convert, and
  what takes the place of each function that goes. Two readers join
  [`board_views()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/dock.md)
  and
  [`active_view()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/dock.md),
  for a script that builds a board from another. The function
  [`view_blocks()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/view.md)
  reads the ids of the blocks whose panels a view shows, in place of
  `view_members()`. The function
  [`board_visible()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/dock.md)
  reads the sections of each card that hides one.

- An app script writes the dock’s state with
  [`new_dock_plugin()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/new_dock_plugin.md),
  which it gives core’s
  [`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_board.html)
  in `plugins`
  ([\#574](https://github.com/BristolMyersSquibb/blockr.dock/issues/574)).
  The script writes each view with
  [`dock_view()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/view.md),
  which takes the view’s grid or the panels of its default grid, and
  each folder with
  [`dock_folder()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/view.md).
  A grid, written with
  [`dock_grid()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md),
  [`panels()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md),
  [`group()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md)
  and
  [`rail()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md),
  names a block’s panel by the block’s id or
  [`blk()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md),
  and a plugin’s panel with
  [`plg()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md),
  by the name that the script gives the plugin in `plugins` or by its
  class, as `plg("edit_board_plugin", package = "blockr.core")`. The
  constructor turns them into the state as the script runs. It draws
  each id that the script leaves out, names a view without a name after
  its id, writes each `index`, and makes the first view active where the
  script names none. It refuses, naming each, a grid that places a panel
  twice, a share that is not positive, and a folder that sits in itself.
  It also refuses an `active` view or a `folder` that the script does
  not give, and a card section other than `"inputs"` and `"outputs"`. As
  [`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_board.html)
  builds the board, the dock’s method of core’s
  [`complete_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html)
  turns each name of a plugin in a grid into the package and the id of
  the plugin’s class. It then refuses, naming each, a grid that places a
  panel twice, a
  [`plg()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md)
  without a package that names no plugin of the board, and a grid or an
  entry of `visible` that names a block that the board lacks. The
  argument `visible` takes the place of a block’s `visible` attribute.
  The readers
  [`board_views()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/dock.md),
  [`active_view()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/dock.md)
  and
  [`view_name()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/view.md)
  read the dock’s state of a board. The functions of the panel ids
  `block_panel-<id>`, such as `as_block_panel_id()`, go, since a grid
  names each panel by an object, and so does `as_dock_grid()`.

- The dock plugin’s class keeps the dock’s state
  ([\#570](https://github.com/BristolMyersSquibb/blockr.dock/issues/570)):
  the views, the folders that group them in the navigation, the grid of
  each view, the active view and the sections that each block’s card
  shows. The build generates the schema of the state from its types and
  writes it beside the module, as `js/dock.schema.json`. When a block is
  removed, the class’s `update` takes its panel out of every grid, and
  when a block is added, it places the block’s panel in the active view.

- The dock takes the items of its navbar from the `navbar` of
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/reference/serve.html),
  through its method of
  [`frontend_args()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html)
  ([\#576](https://github.com/BristolMyersSquibb/blockr.dock/issues/576)).
  Where a script passes no `navbar`, the method takes
  [`default_navbar()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/navbar.md).
  The method checks every item as the app starts. If the dock cannot
  draw an item, the method stops the app with an error that names the
  item. It returns the items for the client. An item is one of the
  dock’s own parts, from
  [`default_navbar()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/navbar.md),
  a link from
  [`navbar_link()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/navbar.md),
  a menu from
  [`navbar_menu()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/navbar.md),
  one of the storage plugin’s controls from
  [`navbar_storage()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/navbar.md),
  or a module that a package offers, from
  [`navbar_item()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/navbar.md),
  by the module’s id and the package that offers it. The argument
  `navbar` takes the items themselves. In blockr.dock 0.2.0, it took a
  function of the board and its plugins. So the function
  `custom_navbar()` goes
  ([\#703](https://github.com/BristolMyersSquibb/blockr.dock/issues/703)).
  A script builds its bar from
  [`default_navbar()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/navbar.md):
  `c()` appends items of its own, and `[` picks the dock’s own parts by
  id.

- The client defines the dock’s board options, `compact`, `view_tabs`
  and `sync_rails`, each in a module of its own, with a checkbox as its
  UI
  ([\#571](https://github.com/BristolMyersSquibb/blockr.dock/issues/571)).
  Each takes its default from the blockr option of its name, and where
  that is unset, `compact` and `view_tabs` are off and `sync_rails` is
  on. The package lists them in `._BLOCKR_MODULES_`, with the schema of
  each value beside its module. Core registers them under blockr.dock,
  as `core.id("blockr.dock", "compact")` names one. The dock plugin’s
  class requires them, with core’s `dark_mode`, so that a board that
  opens without a value of one of them takes its default.

- The dock has a client of its own, which draws the page as an empty
  dockview, in dockview’s dark theme while the board option `dark_mode`
  is dark
  ([\#569](https://github.com/BristolMyersSquibb/blockr.dock/issues/569)).
  The constructor
  [`new_dock_plugin()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/new_dock_plugin.md)
  makes the dock plugin, a frontend of the plugin class `dock_plugin` of
  blockr.dock. The package lists the class in `._BLOCKR_MODULES_`, so
  that
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/reference/serve.html)
  runs the dock in place of core’s basic frontend wherever blockr.dock
  is available.

- R no longer draws the dock, which the client draws from here on
  ([\#568](https://github.com/BristolMyersSquibb/blockr.dock/issues/568)).
  The board server, the page, the block cards with their menus and
  sidebars, the actions, the extension API and the Edit board extension
  are gone. So are dock stacks, `new_dock_board()` with
  [`dock_view()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/view.md)
  and the readers of a board’s views, the navbar items with
  [`navbar_item()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/navbar.md)
  and `custom_navbar()`, the serializer and the `blockr_deser()`
  methods, and the examples in `inst/examples`. What stays is what app
  scripts keep: the functions that write a grid,
  [`dock_grid()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md),
  [`panels()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md),
  [`group()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md),
  [`rail()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md)
  and
  [`blk()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md),
  with their checks, and the constructors of the dock’s board options.
  Each board option constructor takes its value alone, and
  [`blk()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md)
  takes no placement hint. The package requires blockr.core 0.2.0 and no
  longer imports dockViewR, shiny, shinyjs, bslib, bsicons, htmltools,
  reactives or blockr.ui.

## blockr.dock 0.2.0

- The busy logo and the issues list under a card no longer key their CSS
  off `:has()`
  ([\#565](https://github.com/BristolMyersSquibb/blockr.dock/issues/565)).
  On a page of 21,000 elements, those selectors made Chrome restyle the
  whole page four times over in one recompute, about 340 ms of style; it
  now restyles 36 elements in 4 ms (headless Chrome, same page A/B). The
  logo animates while it carries a class that the browser sets on
  Shiny’s busy and output events, and the issues list stays hidden until
  the server writes `data-issues` onto it.

- The first group of a view can hold focus
  ([\#462](https://github.com/BristolMyersSquibb/blockr.dock/issues/462)).
  A click into it used to read as no focus, so a consumer of `view_data`
  could not move focus back into that group, and on a single-group view
  never saw focus at all. A view without focus now opens with no group
  active, where it used to open with the first group drawn as active.

- `views$rename` and `views$add` reject empty or whitespace-only display
  names before applying an update
  ([\#517](https://github.com/BristolMyersSquibb/blockr.dock/issues/517)).

- The navbar is drawn from a list of items, the dock’s own controls
  included, which an app adds to, reorders or drops from through
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/reference/serve.html),
  as it does plugins and options. An item, made by
  [`navbar_item()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/navbar.md),
  has a UI and may have a server, which runs once per session under the
  item’s namespace. The call
  `serve(board, navbar = custom_navbar(item))` appends one to the
  default, and `navbar` takes any function of the board and its plugins
  that returns items, such as one that reorders or drops from
  `default_navbar_items()` with `[`. The defaults are the blockr logo,
  the plugin’s piece, placed by `plugin_navbar_item()`, a spacer, the
  view menu, now set apart by a short rule, the read-only indicator and
  the board options. On a narrow bar the plugin’s piece gives way first
  and the rest keeps its width. An item whose output renders nothing
  leaves no gap. The view menu’s button shows the current view’s name
  and a chevron, and the board options button the side panel it opens
  rather than a gear
  ([\#529](https://github.com/BristolMyersSquibb/blockr.dock/issues/529)).

- The blockr logo leads the navbar and is the board’s busy indicator, in
  place of the spinner ring
  ([\#530](https://github.com/BristolMyersSquibb/blockr.dock/issues/530)).
  While blocks compute, its seven squares fade and fill again in the
  order the R is drawn, and the moment the work ends the logo is whole
  again. As the ring did, it waits the `spinner_delay_ms` option first,
  slows rather than stops under reduced motion, and leaves a bare panel
  switch alone. While it is busy, its “Computing” label is blockr.ui’s
  light tooltip.

- The default Import and Export are one row of quiet 30px buttons, the
  size the design spec gives a toolbar
  ([\#531](https://github.com/BristolMyersSquibb/blockr.dock/issues/531)).
  Import opens the browser’s file chooser, without the field label, text
  field and progress bar of Shiny’s `fileInput()`. On a narrow bar the
  names of both are cut short.

- **Breaking:** the navbar’s `.blockr-navbar-left` and
  `.blockr-navbar-right` groups are gone, and the plugin’s piece no
  longer takes up the free space, so a spacer inside it has nothing to
  push against. Since
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/reference/serve.html)
  hands `blockr_app_ui()` the server’s arguments as well, the dock’s
  method appends only its unnamed `...` to the page.

- The views can show as a line of tabs under the navbar, one per view,
  with the “Views as tabs” board option under “Theme options”
  ([`new_view_tabs_option()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/new_view_tabs_option.md))
  or the “Show views as tabs” row at the foot of the view menu, which
  sets the same option
  ([\#555](https://github.com/BristolMyersSquibb/blockr.dock/issues/555)).
  The option is off by default and saved with the board, which then
  shows the tabs from its first paint. A tab switches views as a pick in
  the menu does, and the menu, reduced to its chevron at the end of the
  line, stays for managing them.

- The block card no longer uses Bootstrap
  (BristolMyersSquibb/blockr.ui#85). Its sections (control, inputs,
  preview) fold in the browser on the toggle’s click instead of through
  a server round trip to bslib’s accordion, so the preview’s eye answers
  in a few milliseconds instead of 50 to 150. The cards of views not on
  screen wait in plain divs off the page instead of Bootstrap
  offcanvases, the warnings and messages under the preview fold in a
  native `<details>`, and the card is the dock’s own
  `.blockr-block-card` instead of Bootstrap’s `.card`. Bootstrap stays
  on the page for now.

- A locked board can leave parts of its layout to the reader. With the
  `lock_resize` blockr option set to `FALSE`, a reader can resize panels
  by dragging the borders between them, to make room for a wide table,
  and with `lock_rearrange` set to `FALSE`, rearrange them by dragging
  their tabs. Nothing a reader changes is saved: reloading the board
  brings back the layout it was deployed with. Closing and adding panels
  stay off, and by default both stay locked as before
  ([\#421](https://github.com/BristolMyersSquibb/blockr.dock/issues/421)).
  The border of a rail can be dragged either way, as dockview’s lock
  does not reach it (dockview/dockview#1671).

- The card’s preview toggle and “…” button and the Edit board
  extension’s buttons draw blockr.ui’s small icons instead of Font
  Awesome’s, through `blockr.ui::small_icon()` in place of
  [`shiny::icon()`](https://rdrr.io/pkg/shiny/man/icon.html)
  (BristolMyersSquibb/blockr.ui#85). The “…” button’s dots are
  horizontal, as the design system draws them.

- The dock draws a block’s mark as blockr.ui’s, in the sizes the spec
  gives it
  ([\#495](https://github.com/BristolMyersSquibb/blockr.dock/issues/495)).
  The block header calls `blockr.ui::block_mark()` at 32px, which the
  compact header shows at 20px, and the cards of the link and stack
  menus call it at 24px. The rows of the “+” and “Add panel” menus give
  blockr.ui’s menu the block’s category, from which it draws the same
  mark at 24px, and so does the block picker of `board_block_select()`,
  in its list and in its field. The picker no longer draws tiles of its
  own, and no longer reads the `icon_style` option. Each mark takes its
  colour from its category’s token. The dock’s own `.blockr-block-mark`
  rules and their `--blockr-dock-cat` property are gone, as are the
  cards’ tinted tiles and their copy of the palette. The rules also
  matched the menus’ marks, which came out as 32px squares on a grey
  tint. The header’s glyph is 18px, up from 16px.

- Both `blk_color()` and `blk_icon_data_uri()` are deprecated
  ([\#495](https://github.com/BristolMyersSquibb/blockr.dock/issues/495)).
  The category colours are blockr.ui’s, and
  `blockr.ui::category_color()` looks them up. The deprecated
  `blk_color()` calls it, so its colours now come in lower case. For the
  mark as an image, `blockr.ui::block_mark_svg()` draws it from a
  block’s glyph and category. The `color` column of `blks_metadata()`
  stays, now from `blockr.ui::category_color()`.

- Renaming a block sends the new name to the server on Enter or when the
  field loses focus, not on every keystroke. Each keystroke was a board
  update, and while typing those piled up on the server.

- The rails of a board’s views open and close together. Collapsing or
  expanding the rail on one edge of a view does the same on every other
  view, and a view visited for the first time opens with its rails the
  way the views already visited show theirs. Only a rail holding panels
  takes part. The “Sync rails across views” board option
  ([`new_sync_rails_option()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/new_sync_rails_option.md),
  in `dock_board_options()`, on unless the `sync_rails` blockr option
  says otherwise) turns this off, and switching it back on brings every
  view to the one on screen. A board saved before this release has no
  such option, so its views keep their rails as they were left
  ([\#480](https://github.com/BristolMyersSquibb/blockr.dock/issues/480)).

- The block’s “…” menu is blockr.ui’s `Blockr.menu`, driven from the
  keyboard: the Controls toggle, then Rename, Append block and Copy
  block ID, and Remove block after a divider. The preview and a block’s
  own control keep their buttons in the header. A control’s button shows
  its icon, or its label where it has none, and is named by its
  `ctrl_label` (“Control” without one); the dock no longer applies a
  control’s `ctrl_class` to it. The dock no longer depends on
  shinyWidgets.

- Adding, appending, prepending and inserting a block open one menu in
  place, with a filter box and one row per block type, instead of the
  block browser sidebar. “Add panel” is the same menu over the board’s
  blocks not in the view, and its dialog is gone. An action’s trigger
  can name where its gesture happened (`at`, see `new_action()`): the
  menu opens there, and under the navbar when nothing is named.

- “Manage views” turns the views menu into an editor: drag a view by its
  grip to reorder, click a name to rename it, remove a view after a
  question in its row, and add an empty “View N” with “New view”, all
  without a dialog.

- The board options sidebar lists the option categories, and a row opens
  that category’s page. The header then shows a back arrow and the
  category’s name, and the arrow or Escape returns to the list. The
  Bootstrap accordion and the rule above it are gone; “Show code” is the
  list’s last row.

- A “Compact” board option
  ([`new_compact_option()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/new_compact_option.md),
  in `dock_board_options()`, off by default) turns every block header
  into an eyebrow line: a small tinted mark and the name in muted
  capitals.

- A first visit to a view no longer re-checks every block’s frozen state
  per card mount. A card’s reported sections depended on the session’s
  whole input name set, so every new input on the board woke every
  block’s `visible`, and `freeze_hidden_inputs()` re-read all of them:
  21 to 43 runs over ~90 blocks per first visit. The key test now runs
  under `isolate()`; reading the section input itself already fires when
  the card first reports.

- Testing a block for controls renders their markup without resolving
  their html dependencies, which cost more than the markup once every
  control carried its own set (`resolveDependencies` 1.4 s to 0.8 s over
  a short session).

- Cards and extensions parked off screen (views you have left) are no
  longer styled or laid out by the browser (`content-visibility: hidden`
  on the closed offcanvas pools). On a 90-block board they are half the
  document; one DOM insertion goes from 106 to 11 ms and a return view
  switch spends 0.8 s instead of 2.1 s on style (loaded container, same
  page A/B).

- The dock reads its colours, radii and surfaces from blockr.ui’s design
  tokens, so a board follows blockr.ui’s dark scheme: the dockview frame
  and tabs, block headers, sidebars, the block browser and the block
  menu. Font sizes, weights and families read the type tokens. The
  options of `dock_board_options()` now include the light/dark switch,
  light by default, and core’s thematic switch, off by default, which
  lets plots take the board’s colours.

- The block header drops its subtitle: a 32px mark in the block’s
  category colour carries the status dot, and the block type, with the
  package as a badge, is the mark’s tooltip. The title is 16px and wraps
  to two lines. The controls sit just under the header with no rules
  around them; one rule separates them from the preview while both are
  open.

- The dock’s chrome (block header, navbar, view menu, sidebars) shows
  blockr.ui’s light-card tooltip (`Blockr.tooltip`) in place of the
  browser’s native one. The “…” menu and the board options gear have
  one. The markup carries each tooltip as `data-blockr-tooltip` rather
  than as a `title`, and an icon-only button is named by an
  `aria-label`. Markup an app adds to the chrome gets the light card the
  same way; a `title` there stays native.

- A parked block’s status badge is drawn from the status blockr.core now
  reports for it in place of `dormant`: the outcome of the block’s last
  check, `stale` once that is out of date, or `unevaluated` without one.
  The `block_status_badge()` helper no longer returns `NA`, which it
  gave for `dormant` to tell a persistent renderer such as the
  blockr.dag node to keep the badge it drew last. A parked block that
  failed shows the failed badge without being visited, and
  `unevaluated`, like `ready`, carries none. Requires blockr.core with
  the `unevaluated` status
  ([\#485](https://github.com/BristolMyersSquibb/blockr.dock/issues/485)).

- The dock now states its evaluation demand as the blocks it holds
  eager, in place of the per-block `required` channel blockr.core has
  retired. Its board callback makes the board lazy by returning
  `eager()` with the active view’s front panels, which core seeds as the
  dock’s eager set before the first flush. From there, what the dock has
  on screen travels as an `eager` update under the same owner label –
  one payload per view switch where the retired channel took a write per
  slot, and a card that leaves the screen is released by its absence
  from the set rather than by a second write. Requires blockr.core with
  `eager()`
  ([\#417](https://github.com/BristolMyersSquibb/blockr.dock/issues/417)).

- A card the dock has built but is not showing no longer carries
  construction demand of its own. The retired `required` channel had a
  third state for it, which paced those blocks into core’s priority
  construction lane; nothing replaces it, so the blocks behind an
  unvisited tab are built by core’s background pass in its own order and
  fronting one holds it eager. First paint therefore waits on fewer
  blocks than before
  ([\#417](https://github.com/BristolMyersSquibb/blockr.dock/issues/417)).

- A new `insert_block_action` puts a block into an existing link
  ([\#459](https://github.com/BristolMyersSquibb/blockr.dock/issues/459)).
  Triggered with a link id, it offers the same block browser as the add
  and append flows; committing a block C for `A -> B` drops that link
  and wires `A -> C -> B` in one update. The far end takes the split
  link’s place, not merely its slot, which is what makes this an
  insertion rather than a rewire. Position is what matters, for named
  and blank entries alike: `sync_dot_args()` drops every key and re-adds
  them in the board’s link order, so a link merely appended lands last
  and slides every sibling after the split one up a place.
  `rbind(first = a, second = z)` came back as
  `rbind(second = z, first = c)`, rows swapped, even though the name was
  preserved. The far end is therefore placed with the `before` component
  `blockr.core` gained for this, and it keeps inheriting the split
  link’s input on top, which preserves a named entry’s binding as well
  as its position. The near end lands on a free slot of the new block,
  with the usual picker when there is more than one to choose from.
  Candidates are filtered as for append, since the new block has to be
  able to receive from the source, and both new links offer an id field
  with an auto default, as the add, append and prepend flows do. Unlike
  append, the panel closes even when pinned: the gesture consumes the
  link it was triggered with, so there is nothing left to repeat it
  against.

- A grid that places the same panel more than once is now rejected when
  validated, rather than surviving to the render cast. A grid says where
  each panel goes, so two spots for one panel express nothing, and the
  check spans both halves of one: twice in the tree, twice inside a
  single rail, or once in each of two rails. The tree/rail overlap that
  canonicalisation prunes has a principled winner – the rail claims the
  panel – while two such spots have none, so this rejects rather than
  quietly dropping one. Previously the duplicate reached the render cast
  and aborted with blockr.core’s “Block IDs are required to be unique.”,
  which names blocks rather than the layout and fires far from whatever
  wrote the grid. Every producer routing through the views delta – a
  hand-written grid, a restored board, a `views$grid` write, a
  `views$add` entry – inherits the check
  ([\#464](https://github.com/BristolMyersSquibb/blockr.dock/issues/464)).

- The
  [`blk()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md)
  / `ext()` placement hint gained a `rail` key, so the `add` and `move`
  panel-op verbs can park a panel on a view’s left or right edge. A rail
  used to be authorable only as a view’s birth geometry, through
  [`rail()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md)
  inside a
  [`dock_grid()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md),
  which left the user’s own drag as the only route into one on a view
  already on screen. The key names an edge rather than an anchor, so it
  excludes `near` / `side`: a `side` is a direction relative to a `near`
  anchor *inside* the splitview while a rail position is an edge of the
  whole view, and both spell `left` and `right`
  ([\#461](https://github.com/BristolMyersSquibb/blockr.dock/issues/461)).

- A block panel opened from an extension – a node click in the DAG, a
  row click in an outline – no longer lands as a tab on top of the
  extension it was opened from. An add that carries no placement hint
  now reserves every group holding an extension panel, read off the
  panel id rather than off the hardcoded `dag` key behind the
  undocumented `blockr.visible_extensions` option, so an extension
  mounted under any other key is reserved too. The reservation tests
  membership rather than the front tab, which is what made the
  misplacement look intermittent – the same click placed correctly or
  not depending on which tab of the extension’s group happened to be
  open. The option is gone, and nothing has to opt in
  ([\#250](https://github.com/BristolMyersSquibb/blockr.dock/issues/250)).

- A rail’s width now survives a viewport too narrow to render it. A rail
  is sized in pixels and is the low-priority view of dockView’s shell
  splitview, so a dock that cannot fit it squeezes the rail rather than
  the centre – and hands the space back to the centre, not the rail,
  once there is room again. The settled-echo mirror used to commit that
  width, which left the board holding the narrowest viewport it had ever
  been opened at, and every later restore came back at that. It now
  takes a rail’s width from the client only across an echo that left the
  dock’s own width alone – a rail sash moves the boundary between the
  rail and the centre and leaves that total untouched, while a viewport
  change moves it – so a sash drag still persists and a resize no longer
  rewrites what the user set.

  The mirror also ignores the empty dock a view echoes before its
  restore reaches it. That echo places nothing, and committing it
  blanked the view’s stored geometry, leaving the arrangement to be
  rebuilt from whatever the client rendered next – which for a rail is a
  width, not the same width back
  ([\#457](https://github.com/BristolMyersSquibb/blockr.dock/issues/457)).

- On a narrow viewport, a view’s nested grid now flattens into a single
  vertical stack: every tab group survives as its own row, railed ones
  included, and the page scrolls from one to the next instead of columns
  running off-screen. A row keeps the height the wide layout gave it –
  so a group the author sized down stays short rather than being padded
  out – capped at `blockr.narrow_group_fraction` of the viewport (0.8 by
  default, a fraction in (0, 1\]). The width is read once, at startup,
  so reflowing takes a reload.

  The collapse is opt-in and off until a deployment sets
  `blockr.narrow_breakpoint`. Setting it to `Inf` collapses at every
  width, which is how a board meant only for phones asks to always
  stack. An unusable value aborts rather than falling back to a default
  – anything under 50 px, `NA`, or a string that is not a number – since
  a deployment that sets a breakpoint has an intent, and silently
  rendering the other layout would hide the typo until someone opened
  the board on a phone.

  The stack is a render and nothing more: a narrow session writes no
  geometry back, so the board keeps the layout a wide viewport restores
  to and a save from a phone still persists it
  ([\#413](https://github.com/BristolMyersSquibb/blockr.dock/issues/413)).

- Blocks and extensions can now sit in a **rail** – a tab group pinned
  to one edge of a view, out of the splitview, rather than a grid cell
  competing with the panels for width. Every board offers a left and a
  right edge; a rail is written among a view’s grid children with
  [`rail()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md),
  and the default board parks the extensions on the left. Which rails a
  dock *offers* is a constant, so a grid only records which are
  *populated* – an empty rail is invisible, and a board stored before
  rails existed offers the same edges as any other. A railed panel is
  absent from the grid tree, so the placement walks are untouched and a
  view’s members are the union of the two, with membership still
  authoritative for which panels exist while the tree and the rails only
  say where. Dragging a panel into or out of a rail is stock dockview,
  and the arrangement rides the settled-echo mirror and `save_dock()` /
  `restore_dock()` like the rest of the grid does
  ([\#431](https://github.com/BristolMyersSquibb/blockr.dock/issues/431)).

  A rail’s visibility is derived rather than stored: a rail holding
  panels is shown, an empty one is hidden. That rule replaces a pin
  concept and a persisted flag, and it matches the invariant the grid
  already keeps. Since a hidden rail has no hit area, dragging toward
  its edge reveals it – collapsed, so an empty rail shows its bare strip
  rather than a full-width empty pane – and the drop expands it. A drag
  that ends anywhere else leaves the derived rule to hide it again.
  Whether a rail is collapsed *is* stored, since unlike visibility it
  cannot be derived – an expanded rail and a collapsed one hold the same
  panels – so a board comes back the way it was left.

- The `--blockr-*` design tokens and the host-app-wide theme layer now
  live in blockr.ui, which this package imports and attaches through
  `blockr.ui::theme_dep()`. Nine other packages style themselves from
  that vocabulary, two of them without declaring a dependency here, and
  the theme layer restyled the whole Bootstrap surface – typography,
  labels, form controls, selectize, buttons, tooltips, popovers and the
  DataTables chrome – of every app that loaded a docking layout manager.
  Neither the vocabulary nor the theme is this package’s to own. What
  stays is the docking chrome, every rule of it scoped to markup
  generated here
  ([\#407](https://github.com/BristolMyersSquibb/blockr.dock/issues/407)).

- Block card chrome that was built on every render and then hidden by
  the stylesheet is gone: the icons and titles fed into the block card’s
  accordion headers, which `display: none` also keeps out of the
  accessibility tree, and the export button’s icon in the board
  offcanvas. Dropped with them is a `.popover-header` rule that hid a
  header no popover here renders – and, the stylesheet being
  host-app-wide, any header a consumer’s own popover rendered too. The
  companion `.popover .btn-close` rule stays: bslib injects that button
  into any popover whose trigger does not include “focus”, so it is
  built on the client and cannot be dropped at the source
  ([\#72](https://github.com/BristolMyersSquibb/blockr.dock/issues/72)).

- Removing blocks that are on screen no longer kills the session with
  “attempt to apply non-function”. Cutting a whole stack hit it every
  time. The visible-axis observer drove both card axes straight off the
  client’s layout echo, which still names a panel for a tick after core
  has dropped its block, and `mark_cards_rendered()` called the dropped
  slot. The echo is now reconciled against core’s visibility slots once,
  where it is read, so no consumer sees a block the server has already
  dropped
  ([\#387](https://github.com/BristolMyersSquibb/blockr.dock/issues/387)).

- A block card whose sections the user has all hidden now comes back
  hidden, and freezes while its controls are off screen. The toggle
  widget reports `NULL` for an empty selection, which is the same value
  the server holds before the card has reported at all, so “the user hid
  everything” was stored as – and read back as – “nothing saved”: the
  card reopened both sections. The same conflation left the block
  unfrozen, since the freeze gate reads a non-`NULL` report to mean the
  card has landed. The card now reports an empty selection as
  `character()`, telling it from a card that has yet to report, and both
  halves follow. A board saved before this change carries a genuine
  `NULL` and still restores with both sections open
  ([\#426](https://github.com/BristolMyersSquibb/blockr.dock/issues/426)).

- A restored block card paints its saved sections open straight away,
  instead of opening every section and collapsing the hidden ones a
  moment later. The card rendered its accordion open unconditionally and
  left a server observer to correct it, which it could only do once the
  client had reported the toggle widget’s value back – on a four-block
  board that correction landed some five seconds after the card
  appeared, so the user watched the board settle into its saved shape
  rather than opening in it. A locked dock now renders no toggle widget
  at all: it was there purely to drive that correction, hidden behind
  `display: none` yet still a live input a client could set
  ([\#418](https://github.com/BristolMyersSquibb/blockr.dock/issues/418)).

- Two selectize widgets that had lost their callers are gone. Adopting
  blockr.ui’s link-menu module in the add-link flow deleted the only
  call to `board_select()`, and `block_registry_selectize()` had no
  caller either. Exported in their place is `board_block_select()`, the
  block picker the board itself uses wherever a block is chosen – the
  rich selectize listing each block by icon, name, ID and defining
  package – returned with the styling its option rendering requires
  already attached. Every board-block picker in the package now builds
  through that one function, so a consumer outside it gets the widget
  the product uses rather than a reconstruction of it
  ([\#427](https://github.com/BristolMyersSquibb/blockr.dock/issues/427)).

- Switching to a view before the board has settled no longer leaves it
  hopping between views for good. The nav reported the server’s own
  `sendInputMessage("view_nav", ...)` straight back as a gesture, and
  with two switches in flight the first push’s echo landed after the
  second had been applied, missed `switch_view_observer()`’s
  `client_active` guard and was taken for a fresh switch – whose push
  echoed in turn. Every hop re-evaluated and repainted the whole view,
  so the board looked like it was reloading itself and only a page
  reload got out of it. The nav no longer reports a programmatic update
  at all: it forgets Shiny’s cached input value instead, so a later
  click on the view the server pushed away from is still reported. A
  newly added view is no longer marked active on the client either,
  which the echo was the only thing correcting: an add whose delta does
  not ask to navigate – an extension creating a view in the background –
  now leaves the active view alone
  ([\#424](https://github.com/BristolMyersSquibb/blockr.dock/issues/424)).

- A block with nothing to configure no longer carries an empty “Block
  inputs” section, nor the toggle that opens it. Core’s `new_block()` ui
  default renders no markup at all, so a card for a block configured
  entirely by its links – `rbind_block`, say – offered a control that
  opened onto a blank panel
  ([\#69](https://github.com/BristolMyersSquibb/blockr.dock/issues/69)).

- Extension state now reaches the saved board. Every extension
  serialized an empty payload while still writing its object and
  constructor, so a save looked complete yet carried none of its
  extensions’ state and a restore rebuilt each extension from
  constructor defaults. An outline came back with no annotations, so
  every block fell to the `report = TRUE` default – a board saved with
  one block in the report came back with all of them in – and a
  hand-arranged dag lost its node positions
  ([\#386](https://github.com/BristolMyersSquibb/blockr.dock/issues/386)).

- The stack sidebar picks a colour with a native `<input type="color">`
  beside the hex field, in place of the hand-rolled hue / lightness
  sliders. The sliders reached only a fixed-saturation slice of the
  colour space – no black, no white, nothing muted or fully saturated –
  and a hex value typed from outside that slice was accepted but then
  silently rewritten by the next drag. The native input gives the full
  gamut, plus the platform’s own dialog, eyedropper and keyboard
  handling
  ([\#396](https://github.com/BristolMyersSquibb/blockr.dock/issues/396)).

- A block whose inputs changed while it was parked now carries a muted
  grey status badge instead of none. Core’s sixth eval status, `stale`,
  fell through `block_status_badge()` to “no badge”, so a block holding
  an out-of-date result looked identical to a healthy one on both the
  dock card icon and the blockr.dag node. A stale block also drops the
  red `failed` badge it would otherwise keep from error conditions
  recorded before the change: those describe inputs it no longer has,
  and it has not re-run since, so the upstream edit may equally have
  fixed the failure as caused it
  ([\#408](https://github.com/BristolMyersSquibb/blockr.dock/issues/408)).

- New export `sidebar_owned_by()`, which reports whether a given action
  currently holds one of the board’s sidebar panels – `NULL` when it
  does not, otherwise the panel plus whether it is open and pinned. It
  composes the ownership stamp itself, so a consumer that re-fires an
  action on a new selection can ask “is the form I opened still on
  screen?” without knowing which panel that action fills, which panels a
  board mounts, or how a stamp is spelled. Previously the only way in
  was to read the panel’s input value directly, which meant naming
  dock’s panels in the consumer
  ([\#399](https://github.com/BristolMyersSquibb/blockr.dock/issues/399)).

- A sidebar panel now reports which module wrote the body it is showing.
  Every `show_sidebar()` stamps the writing module’s namespaced id on
  the panel – `NS(<board id>, <action id>)` for a board action – taken
  from the session the call runs in, so the stamp follows the write
  rather than the gesture and covers paths no consumer can observe, such
  as a holder of the trigger bundle firing a shared-panel action
  directly. It comes back as `owner` beside `open` and `pinned` in the
  panel’s input value, letting a consumer that re-fires an editor on a
  selection tell whether the content it put there is still on screen.
  Filling a panel takes it over, so nothing has to declare which panel
  it writes to release it. dock’s own auto-close handlers (edit stack /
  link / inputs, which close when their target leaves the board) now
  gate on this, and no longer close a form another action has since
  written into the shared panel
  ([\#391](https://github.com/BristolMyersSquibb/blockr.dock/issues/391)).

- A pinned stack / link sidebar now refreshes in place after a commit
  rather than being torn down and rebuilt, so search text, scroll
  position and anything the user entered that the commit did not consume
  survive it. The stack menu’s name / colour / id form is
  server-rendered against the board to make that possible – it still
  offers a fresh stack id after each create – and with nothing left to
  rebuild, none of the four post-commit paths defers its close to
  `session$onFlushed()`
  ([\#393](https://github.com/BristolMyersSquibb/blockr.dock/issues/393)).

- A `select` verb in a view’s `views$mod` update is now applied when
  that view’s dock is built for the first time in the same update that
  carries the select – for instance an update that activates a
  never-opened view. Previously the panel-op observer took the select as
  its `ignoreInit` value and dropped it, so the board switched to the
  view but the requested tab was not brought to the front. The pending
  select is now folded into the grid the fresh dock restores from, so
  the tab is fronted on first paint
  ([\#324](https://github.com/BristolMyersSquibb/blockr.dock/issues/324)).

- New exports for downstream consumers that translate between bare block
  / extension ids and dock’s panel-id scheme: the class predicates
  `is_dock_panel_id()`, `is_block_panel_id()` and `is_ext_panel_id()`,
  and `as_panel_ref()`, which resolves a bare id (or an already
  wire-prefixed one) to a
  [`blk()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md)
  / `ext()` ref against a board’s block / extension id sets, block-first
  with a hard error on a cross-namespace clash
  ([\#374](https://github.com/BristolMyersSquibb/blockr.dock/issues/374)).

- “Show code” on a deferred board
  (`background_construction_delay = Inf`) no longer permanently blanks
  the cards of a view first visited after it. The exporter marks every
  block required so the script covers the whole board, and the dock’s
  card ledger – read off that same `required` channel – mistook the
  export’s demand for a built card, so the first visit to the view
  skipped the build and left its panels empty. The dock now reads its
  build ledger off core’s `visible` channel, which blockr.core makes a
  logical three-state axis (`NA` never built / `FALSE` built off screen
  / `TRUE` painted), so a `required` write can no longer masquerade as a
  built card
  ([\#377](https://github.com/BristolMyersSquibb/blockr.dock/issues/377)).

- New `edit_inputs_action`: a per-block sidebar listing every incoming
  link as an ordered list, so a block’s inputs can be managed together
  rather than one edge at a time. For a variadic block each row is a
  positional slot - drag to reorder (each row’s source and name move
  together to its new slot via `links$mod`, so `...args` comes out in
  the new order), rename inline (positional \<-\> named), or remove; an
  “Add input” block picker below the list appends another positional
  slot when a source is chosen. A finite block’s rows are its declared
  ports, each a block-browser selectize that picks, redirects or
  disconnects that port’s source. Reorder keeps every link’s id, so
  there is no id churn and no new core verb. Surfaces such as blockr.dag
  can trigger it for a selected node.

- A panel id in a
  [`dock_grid()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md)
  or view that resolves to no block or extension on the board now aborts
  at `new_dock_board()` rather than being dropped in silence. Such an id
  – a typo, or an extension’s old class-derived name (extensions are
  keyed by their mount name since the ids became container-owned) – used
  to empty the view, booting the board blank with no error, warning, or
  log entry. Restoring a saved board is unchanged: a member or grid leaf
  whose block is genuinely gone still self-heals
  ([\#375](https://github.com/BristolMyersSquibb/blockr.dock/issues/375)).

- Block card sections (inputs / outputs / control) are styled from the
  stylesheet, keyed on each panel’s stable `data-value`, rather than
  rebuilt per card with
  [`htmltools::tagQuery()`](https://rstudio.github.io/htmltools/reference/tagQuery.html)
  at UI-build time. The markup renders identically but the cards build
  about a third faster – a cost that scales with the number of blocks on
  the active view, so it cuts noticeably into the initial app render
  ([\#214](https://github.com/BristolMyersSquibb/blockr.dock/issues/214)).

- Closing a dock panel no longer aborts the board update when the same
  tab is closed twice in quick succession. The manual-close plugin
  leaves a tab’s `x` in place until the server round-trip removes it, so
  a rapid double click re-fires the close for a panel that is already
  gone; that stale removal is now dropped rather than failing
  view-membership validation
  ([\#362](https://github.com/BristolMyersSquibb/blockr.dock/issues/362)).

- Blocks on a dock group’s background tabs render again. dockView mounts
  a group’s non-front tabs lazily, so a block card’s `move-element`
  could arrive before its panel existed and be dropped, stranding the
  card in the offcanvas; and a bare tab switch did not mark the
  newly-fronted block visible. Both left non-front tabs blank. A dropped
  move is now stashed and replayed when dockView reports the panel
  active (dockViewR’s `dockview:active-panel` event), and the visible
  mark follows the client’s live active-panel signal, so selecting a tab
  paints its block
  ([\#361](https://github.com/BristolMyersSquibb/blockr.dock/issues/361)).

- Dock extensions can now carry structured, model-facing metadata: the
  `description` argument of `new_dock_extension()` accepts a
  `new_ext_meta()` object documenting each externally controllable
  variable (with an optional type schema and worked examples) and how to
  drive the extension, read back with `ext_meta()` and the per-component
  `ext_desc()`, `ext_args()`, `ext_examples()` and `ext_guidance()`
  accessors. A bare string keeps working as the free-text summary; the
  earlier `extension_description()` accessor is deprecated in favour of
  `ext_desc()`
  ([\#359](https://github.com/BristolMyersSquibb/blockr.dock/issues/359)).

- The navbar busy spinner keeps turning when the browser reports
  `prefers-reduced-motion: reduce`, at a slower 1.6s turn instead of
  0.7s. It previously dropped the animation entirely, which left a fully
  styled ring frozen in the navbar and reading as a hung session.
  Windows maps its “Animation effects: off” setting (a common managed /
  VDI default) onto that preference, so on those machines the spinner
  never moved.

- Idle, the navbar busy spinner is now a faint, closed ring rather than
  a gapped three-quarter circle that read as an oversized “C” wherever
  it sits. The darker arc that signals motion is painted on only while
  the board is busy; at rest the ring is a single muted colour and
  recedes into the navbar.

- Views can now be reordered from the nav dropdown: each item carries up
  / down controls beside its rename and remove actions. Order is board
  content, so the move travels through the update lifecycle as a new
  `views$order` delta (a total permutation of the view ids) and survives
  save / restore; the server applies it and pushes the settled order
  back to the nav
  ([\#351](https://github.com/BristolMyersSquibb/blockr.dock/issues/351)).

- A served board now honours a `?view=<id>` URL query parameter: it
  opens on the named view instead of the board’s default active view
  (matching by stable view id, the immutable handle). An absent or
  unknown id falls back to the default, so existing links are unaffected
  ([\#323](https://github.com/BristolMyersSquibb/blockr.dock/issues/323)).

- New `edit_link_action`: a sidebar editor for a single existing link.
  It can rename the link’s input (turning an unnamed positional slot
  into a named one, or changing an existing name), switch the input slot
  on a finite target, and redirect the link’s source or target - under
  the same acyclicity, eligibility and input-name uniqueness rules the
  “Connect …” menu enforces, with the block pickers rendered like the
  add-panel picker. The link keeps its id across the edit. Surfaces such
  as blockr.dag can trigger it for a selected edge.

- The “Connect …” sidebar and the block browser’s append / prepend forms
  now let a link into a variadic block carry a name: an optional “Input
  name” field appears for variadic targets (leave it blank for a
  positional slot). A supplied name must be unique among the target’s
  inputs, per blockr.core’s name-or-position model.

- `resolve_free_input()` now resolves a variadic link target to an empty
  (positional) slot instead of a generated `"1"`, `"2"`, … name,
  aligning the “Connect …” sidebar with blockr.core’s name-or-position
  variadic model (and with blockr.ui’s link menu). An integer input name
  is treated by core as a *named* argument, and downstream consumers
  such as blockr.io’s Download/Export blocks name files and Excel sheets
  by the link input verbatim, which surfaced as `1.csv` / `2.csv`
  exports.

- Off-screen views’ block cards – built on first visit rather than at
  startup
  ([\#272](https://github.com/BristolMyersSquibb/blockr.dock/issues/272))
  – are now built with the plugin set passed to
  [`serve()`](https://bristolmyerssquibb.github.io/blockr.core/reference/serve.html),
  not the board default
  ([\#331](https://github.com/BristolMyersSquibb/blockr.dock/issues/331)).
  `ensure_block_ui()` re-derived the edit / control UI from
  [`board_plugins()`](https://bristolmyerssquibb.github.io/blockr.core/reference/board_blocks.html),
  which omits any custom `ctrl_block`, so a block’s control toggle (the
  AI “sparkle” when the served plugin is `blockr.ai::ai_ctrl_block`)
  showed on the initially-active view but was absent on every other
  view’s cards. The served plugin set now rides `active_dock` alongside
  the visibility channel, so the deferred build – the view switch and
  the add-panel path – sees the served `ctrl_block`.

- Locked mode is now a server-side trust boundary, not just UI hiding
  ([\#127](https://github.com/BristolMyersSquibb/blockr.dock/issues/127),
  [\#135](https://github.com/BristolMyersSquibb/blockr.dock/issues/135),
  [\#136](https://github.com/BristolMyersSquibb/blockr.dock/issues/136)).
  `is_dock_locked()` reads blockr.core’s `blockr.locked` option (renamed
  from `blockr.dock_is_locked`), so one flag drives both core’s update /
  option gate and dock’s UI hides; a deployment setting the old option
  must switch to `blockr.locked`. Hiding a block’s input section – and
  every block on a locked board – now drives core’s per-block `frozen`
  channel: the block’s expression is pinned and its inputs are no longer
  consumed, so a forged `Shiny.setInputValue` behind the hidden or
  read-only controls reaches nothing (upstream data still flows, and
  showing the section again thaws it). View switching on a locked board
  is driven client-side, as core’s gate rejects the active-view update;
  the board-options accordion
  ([\#135](https://github.com/BristolMyersSquibb/blockr.dock/issues/135))
  and the empty view’s “Add panel” prompt
  ([\#136](https://github.com/BristolMyersSquibb/blockr.dock/issues/136))
  are dropped when locked.

- At startup the board now builds only the active view’s dockView;
  off-screen views’ docks are created on first visit rather than all up
  front
  ([\#304](https://github.com/BristolMyersSquibb/blockr.dock/issues/304)),
  mirroring the card deferral below. Building every view’s dockView left
  the active group pointing at an off-screen view during the startup
  restore burst, transiently dropping the visible view’s blocks and
  starving first paint. `reconcile_views()` now builds only the active
  view’s dock and defers the rest; a view without a live dock
  contributes its board-stored grid to `view_data()` rather than
  blocking it.

- A view’s `visible`-axis mark – the client-confirmed paint
  blockr.core’s background-construction gate waits for – now rides the
  active view’s live dockView layout echo, the same signal the
  `required` axis already tracks, rather than a one-shot snapshot of the
  grid’s stored active tab
  ([\#304](https://github.com/BristolMyersSquibb/blockr.dock/issues/304),
  [\#328](https://github.com/BristolMyersSquibb/blockr.dock/issues/328)).
  A group’s front tab is client-owned (the last-added tab wins) and can
  disagree with the grid, so marking the snapshot left the on-screen
  block suspended and blank on first load while a hidden back tab was
  marked painted. Sourcing the mark from the painted layout follows
  whichever tab dockView actually fronts and re-marks on a tab switch,
  so the on-screen block renders.

- At startup the board now builds only the active view’s block cards;
  off-screen views’ cards are built on first visit rather than all up
  front
  ([\#272](https://github.com/BristolMyersSquibb/blockr.dock/issues/272)).
  `board_ui()` rendered an edit card for every block across every view
  into the static offcanvas mount, so first paint scaled with the total
  block count, not with what is on screen (~20s of `renderTags` on a
  99-block, 12-view board). It now renders only the active view’s cards
  and defers the rest; `switch_active_view()` (and the active-dock
  panel-op path) inserts a view’s cards the first time it is shown, and
  core’s `required` channel doubles as the build ledger so a revisit
  never doubles a card.

- Block visibility is coordinated with blockr.core (\>= 0.1.4) over its
  two-channel `visibility` interface: a per-block `required` channel the
  dock drives (`TRUE` on screen, `FALSE` built but off screen) and a
  `visible` channel it writes with a view id once the client has painted
  that view. This gives blockr.core an explicit “the initial view is
  painted” signal to gate its background block-server construction on,
  instead of inferring readiness from result-quiescence.

## blockr.dock 0.1.2

CRAN release: 2026-07-13

- The block-browser, link-menu, stack-menu and sidebar UI components are
  now bundled directly into blockr.dock instead of imported from the
  (non-CRAN) blockr.ui package, so blockr.dock installs from CRAN with
  no remote dependencies.
- Panel operations are now first-class verbs in the `views$mod` update
  payload (`add` / `rm` / `move` / `select`), with panels named by the
  new typed references
  [`blk()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md)
  / `ext()` instead of wire-id prefixes. **Breaking:** the old
  set-replace membership form is retired.
- The `views$mod` grammar gains a `resize` verb –
  `resize = list(blk("a", size = 0.3))` sets a panel’s group size along
  its splitview axis (a ratio in `(0, 1)`), delivered through
  dockViewR’s `set_size` proxy. Like `move` / `select` it is
  client-owned geometry: pure delivery, captured by the grid mirror, no
  board write
  ([\#320](https://github.com/BristolMyersSquibb/blockr.dock/issues/320)).
- A saved dock layout now round-trips exactly through an export / import
  cycle – the reloaded board re-exports the same tab groups, active tabs
  and sizes. Previously a transient frame the client reports while a
  restore is still settling could be captured into the stored geometry,
  flattening a tab group to separate leaves or emptying a view
  ([\#343](https://github.com/BristolMyersSquibb/blockr.dock/issues/343)).
- **Breaking:** an extension’s id is now owned by its container
  (mirroring blocks), serving as its single identity everywhere – the
  wire panel id, DOM handle, module namespace and `ext()` target.
- **Breaking (extension authors):** an extension’s live result now
  reaches actions, callbacks and peer extensions as an `extensions`
  bundle keyed by extension id; the new exported `extension_ids()`
  resolves a class to the runtime id(s) the container assigned.
- A dock extension opens a block’s panel through the `views` grammar
  (compose `active` + `select`) rather than the retired live `dock`
  handle; the exported `show_panel()` is removed.
- The block status badge is now one exported helper,
  `block_status_badge()`, shared with blockr.dag so the dock card icon
  and the DAG node badge render identically; the dock dot now also
  reflects render-phase errors.
- Renaming a block no longer crashes a board where that block is absent
  from some view – placed in only one view, or parked in the offcanvas
  with no panel.
- A board’s per-view layout splits into two independent slots: a
  server-authoritative `dock_views` structure collection (read with
  [`board_views()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/dock.md))
  and a separate `NULL`-valid `dock_grids` geometry slot
  (`board_grids()`), each grid validated as a subset of its view’s
  membership.
- Block eval status is now a first-class panel affordance: a `waiting`
  or `unset` block shows a dedicated placeholder instead of a generic
  warning, and a colour-coded dot in the card header marks `waiting`,
  `unset` and `failed` blocks at a glance.
- Per-block condition UI (warnings, messages, errors) is updated
  surgically by the stable condition id, so a persistent warning no
  longer flashes on every re-evaluation.
- The intrusive page-wide busy pulse is replaced by a small, unobtrusive
  spinner in the navbar, just left of the board-options gear. It always
  occupies its slot as a dim, static ring and, while the session does
  real block evaluation, rises to full contrast and spins – scoped (as
  the pulse was) to a genuinely recomputing output in the visible view,
  so startup and block evaluation liven it while a bare panel switch
  does not. Because it is always present it never shifts its neighbours
  and never blinks in or out; a configurable minimum-busy delay
  (`blockr.spinner_delay_ms`, default 200 ms; `0` to disable) holds the
  transition to the busy state so a sub-threshold flush no longer
  flashes it
  ([\#345](https://github.com/BristolMyersSquibb/blockr.dock/issues/345),
  [\#355](https://github.com/BristolMyersSquibb/blockr.dock/issues/355),
  [\#360](https://github.com/BristolMyersSquibb/blockr.dock/issues/360)).
- The “Edit board” extension no longer churns on a board re-emit – it
  re-syncs its staged working copy only when links or stacks actually
  change, stops flickering the manage-links cell inputs, and overlays
  half-finished staged edits instead of clobbering them.
- Dock extensions now receive `view_data`, the live all-views layout
  reactive that serialization also reads (`NULL` until every view has
  reported once, so `req()` it); the active-view `dock` handle is
  retired from the extension surface.
- Multi-view boards no longer emit a burst of redundant board updates at
  startup; the fold that mirrored every dockview focus tick back into
  `board_layouts` is removed, and the live layout is read on demand
  instead.
- The dock no longer loops or tears its panels down on a slow client: a
  view’s arrangement is now client-owned and flows dock -\> board only,
  removing the reconcile push whose echo could restore an impoverished
  layout.
- Live panel rearrangements are no longer lost on save – `view_data()`,
  the live layout serialization reads, no longer stays stuck at `NULL`
  for the whole session.
- Adding a block before the dock view has finished initialising no
  longer throws `argument is of length zero`.
- The block, link and stack action handlers now mount the corresponding
  `blockr.ui` menu modules (card-list pickers with search and inline
  editing), replacing every per-field Shiny input; the link menu adds
  bidirectional source / target picking and the stack menu an inline
  colour picker. The block browsers are pre-rendered and toggled rather
  than rebuilt on each open, and the dock-side `*_sidebar_body()` bodies
  and spec helpers are removed.
- Layout deserialization now routes on the producing blockr.dock version
  (read off `constructor$version`) rather than sniffing the payload
  shape, keeping shape discrimination only as the fallback for
  version-less payloads.
- The dock “manager” object is gone: `apply_board_update.dock_board()`
  is a pure reducer and all live view surgery runs in one reconcile pass
  driven by the committed board. `augment_board_update.dock_board()` is
  now idempotent, fixing a view-add loop.
- Views now carry a stable, immutable id decoupled from their editable
  display name (mirroring blocks): `dock_layouts` is keyed by id, the
  name is read and written via
  [`view_name()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/view.md)
  / `view_name<-()`, and the `views` delta gains a `rename` slot. In
  `new_dock_board(layouts = list(...))` the list name is the view’s id,
  so producers that addressed views by name (e.g. blockr.assistant) must
  switch to ids.
- A `dock_layout` now has `format()` / `print()` methods that render its
  arrangement as an indented tree; panel ids print without their wire
  prefixes unless `bare = FALSE`.
- The `views` slot of the `board_update` payload is a structured delta
  (`add` / `mod` / `rm` / `active`) instead of a wholesale
  `dock_layouts` replacement, composing atomically with `blocks` /
  `links` / `stacks`. UI-driven layout changes (panel close / add,
  drag-resize, view CRUD) route through this lifecycle and are debounced
  (250 ms), and removing a block drops its panel surgically rather than
  clearing the active view. Requires `blockr.core (>= 0.1.3)`.

## blockr.dock 0.1.1

CRAN release: 2026-04-29

- Added prepend block action.

- Define multi-view boards by passing a named list to
  `new_dock_board(layouts = ...)`:

  ``` r

  layouts = list(
    Analysis = list("block_1", "block_2"),
    Overview = list("dag_extension")
  )
  ```

  Mark an arrangement as initially active with
  `dock_layout(..., active = TRUE)`:

  ``` r

  layouts = list(
    Analysis = list("block_1", "block_2"),
    Overview = dock_layout("dag_extension", active = TRUE)
  )
  ```

  If none is marked, the first one is used. The board’s
  `initialise_layout` normalises each slot to a `dock_layout` (storing
  the arrangement only), and stores the result as a `dock_layouts`
  collection.

- **Breaking changes** to the layout API:

  - Renamed `new_dock_board()`’s `layout` parameter to `layouts` (and
    the corresponding board field), since boards now hold a
    `dock_layouts` collection.
  - Renamed the board accessor `dock_layout(brd)` (and setter
    `dock_layout(brd) <-`) to `active_layout(brd)` /
    `active_layout(brd) <-`.
  - Renamed `board_views(brd)` to `board_layouts(brd)`, and the
    corresponding setter `dock_layouts(brd) <- value` to
    `board_layouts(brd) <- value`.
  - `dock_layout` is now the per-view arrangement type.
    `dock_layout(...)` constructs one from a nested list of block /
    extension IDs and accepts `orientation`, `sizes`, and `active`
    arguments. The previously-exported “fully-resolved” `dock_layout`
    (grid + panels wire shape) is gone — panel content is derived from
    the board’s blocks and extensions on demand at the dockview
    boundary, so per-view storage shrinks to just the arrangement and
    panel definitions no longer duplicate across views.
  - Added `panels(..., active = NULL)` for tabbed leaves with an
    explicit open tab, and `group(..., sizes = NULL)` for nested
    branches with explicit ratios. `dock_layout()` itself also accepts
    `sizes =` for root-level ratios and `orientation =` for the
    top-level split direction.
  - Removed
    [`dock_view()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/view.md),
    [`dock_grid()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md),
    [`is_dock_grid()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/dock-grid.md),
    and `as_dock_grid()`. Use `dock_layout(...)` (or the new
    [`panels()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md)
    /
    [`group()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md))
    for the per-view spec.
  - Renamed `default_layout()` → and kept the name `default_layout()`.
    It now returns a `dock_layout` (arrangement only) — the
    previously-exported `default_grid()` (panel-ID form) is gone.
  - Unexported the high-level resolver `create_dock_layout()` (renamed
    internally to `resolve_dock_layout()`).
  - Unexported the `dock_layouts()` constructor. The user-facing input
    shape for `new_dock_board(layouts = ...)` is a plain named list —
    the `dock_layouts` type is the resolved collection that the board
    holds internally. `is_dock_layouts()`, `as_dock_layouts()`, and
    `validate_dock_layouts()` remain exported.
  - Unexported `new_dock_layout()`; use `dock_layout()` instead.
  - Unexported `view_ids()` and `view_can_crud()`. Both were internal
    helpers exposed by accident; renamed to `layout_ids()` and
    `views_can_crud()` respectively to align with what they operate on.
  - Wire format for serialised `dock_layout` decoupled from dockview’s
    internal tree. The persisted shape is a flattened recursive spec:
    the top object carries `orientation`, `children`, optional `sizes`,
    and optional `focus` (the panel with current focus); a child is a
    bare string (single-panel leaf), a `{panels, active?}` object
    (tabbed leaf), or a `{children, sizes?}` object (nested branch).
    Sizes are ratios (auto-normalised from dockview’s pixel sizes); even
    splits omit `sizes`; the default open tab omits `active`; focus on
    the first leaf omits `focus`. `focus` round-trips the focused group
    (dockview’s `activeGroup`) by naming a stable panel rather than the
    regenerated group id. Legacy payloads (with the dockview-shape
    `grid` field) load via a shape-discriminated reader.
    Producer-version routing is tracked in
    [\#153](https://github.com/BristolMyersSquibb/blockr.dock/issues/153)
    (depends on blockr.core forwarding `...` in `blockr_deser.list`).
  - Layout conversion API split by boundary. The R object ↔︎ R list
    boundary uses coercion: `as_dock_layout()` coerces a `dock_layout`
    (identity), a `board` (its active layout), or a spec list to a
    `dock_layout`; `as.list()` of a `dock_layout` returns that spec
    list. The R object ↔︎ JSON string boundary uses explicit verbs:
    `layout_to_json()` / `layout_from_json()`. Both
    `as_dock_layout(<list>)` and `layout_from_json()` take optional
    `blocks` / `extensions` to resolve bare IDs and validate.
    `layout_panel_ids()` / `panel_obj_ids()` inspect the panel / object
    IDs a layout references. The dockview wire format and its converters
    are not part of the public API — only the `dock_layout` object, our
    JSON, and the spec list are; `as_dock_layout()` rejects a dockview
    grid-shaped list.

## blockr.dock 0.1.0

CRAN release: 2025-12-11

- Initial CRAN submission
