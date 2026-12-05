# The dock plugin

The dock is a frontend, the plugin that draws the page. Its client draws
the page as a React app, with dockview for the layout. The constructor
`new_dock_plugin()` makes the dock plugin, of class
`c("dock_plugin", "frontend_plugin", "plugin")`, whose plugin class has
the id `dock_plugin` within blockr.dock (see
[`blockr.core::new_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html)).
The dock keeps its state in the board: its views, the folders that group
them, the active view and the sections that each block's card shows. The
schema of that state ships beside the class's module, as
`js/dock.schema.json`, and R writes the state by it.

## Usage

``` r
new_dock_plugin(
  views = NULL,
  folders = list(),
  active = NULL,
  visible = list()
)
```

## Arguments

- views:

  The views, each written with
  [`dock_view()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/view.md),
  by id, or `NULL` for none.

- folders:

  The folders, each written with
  [`dock_folder()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/view.md),
  by id.

- active:

  The id of the view that the board opens on, or `NULL` for the first
  view of the views menu.

- visible:

  The sections that each block's card shows, by the block's id, as
  `list(a = "outputs")`.

## Value

A `plugin` object, as
[`blockr.core::new_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html)
returns it.

## Details

The constructor writes the state that an app script gives, once, as the
script runs, and the script gives the plugin to
[`blockr.core::new_board()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_board.html)
in `plugins` (see
[`board_views()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/dock.md)):

- Each view in `views`, written with
  [`dock_view()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/view.md),
  gets its grid, or the default grid over the panels that it is given. A
  view's id is its name in the list, and R draws the id of each view
  that the list leaves unnamed, in the shape that the blockr option
  `rand_id` names (see
  [`blockr.core::rand_names()`](https://bristolmyerssquibb.github.io/blockr.core/reference/rand_names.html)).
  A view without a name is named after its id.

- Each folder in `folders`, written with
  [`dock_folder()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/view.md),
  has its name in the list as its id, or an id that R draws.

- Each view and folder gets an `index`, which orders it among the views
  and folders of the folder that holds it. In each folder, and at the
  top, the views come first and the folders after them, each in the
  order that the script gives.

- The view that `active` names is the one that the board opens on. Where
  `active` names none, it is the first view of the views menu.

- The argument `visible` gives the sections that a block's card shows,
  by the block's id: `"inputs"`, `"outputs"` or neither. A card without
  an entry shows both, so R drops an entry that names both.

Where the script gives no views, folders or `visible`, the plugin holds
no state, and a board that holds it holds none for the dock. The client
then gives the board the class's default, which holds no view, and the
dock adds a view as it starts. In a grid, a bare id names a block, and
[`plg()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md)
names a plugin by the name that the script gives it in the board's
`plugins`, or by its class's package and id.

The constructor refuses, naming each, a grid that places a panel twice.
A panel on a rail and in a tab group counts as twice. It also refuses a
view or folder that names a folder that `folders` lacks, and a folder
that sits in itself, through the folders that hold it. Last, it refuses
an `active` that names a view that `views` lacks, and a section other
than `"inputs"` and `"outputs"`. It knows nothing of the board that
holds it, so the dock completes its state as
[`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_board.html)
builds the board, and refuses there what only the board can tell, such
as a grid that names a block that the board lacks (see
[`board_views()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/dock.md)).

The plugin prints the views menu as a tree, in which each folder shows
its name, with what it holds below it, and each view its id, with
"(active)" for the active view. Each view follows, after its id, with
its grid, in the order of the menu. The print marks the panel of each
block whose card hides a section with the sections that the card shows,
"i" for its inputs, "o" for its outputs and "n" for neither, and its
first line explains the marks. A card that no view places, as where the
script gives `visible` and no views, comes on the last line, with its
mark. A board that holds the plugin prints it the same way.

The package lists the class in the `._BLOCKR_MODULES_` that it exports,
with its name, "Dock", and its module, `js/dock.js` (see
[`blockr.core::read_blocks_yml()`](https://bristolmyerssquibb.github.io/blockr.core/reference/read_blocks_yml.html)).
So
[`blockr.core::available_plugins()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html)
gives the class wherever blockr.dock is available, and
[`blockr.core::serve()`](https://bristolmyerssquibb.github.io/blockr.core/reference/serve.html)
runs the dock in place of core's basic frontend. An app script gives the
items of the dock's navbar to
[`serve()`](https://bristolmyerssquibb.github.io/blockr.core/reference/serve.html)
in `navbar`. The dock takes them through its method of
[`blockr.core::frontend_args()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html)
(see
[`default_navbar()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/navbar.md)).

The dock draws its cards, its navbar, its options sidebar and the frame
of its panels with the theme variables of blockr.ui, and keeps the
default of each, since its look is blockr.ui's. So the class has no
method of
[`blockr.core::frontend_theme()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html),
and takes core's, which returns a theme with no values.

The dock reads four board options: its own, `compact`, `view_tabs` and
`sync_rails` (see
[`new_compact_option()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/new_compact_option.md)),
and core's `dark_mode`. The class names them through its method of
[`blockr.core::plugin_options()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html),
by their constructors. R sends their ids in its reply to `hello`. So the
client gives every board that lacks a value of one of them its default
as the board opens, before the dock draws it. The package lists each of
its own board options in `._BLOCKR_MODULES_` too, with its module, as
`js/compact-option.js`, beside which the schema of its value ships, as
`js/compact-option.schema.json`.

The package also offers blockr.assistant a module named `assistant`, in
the `modules` of its `._BLOCKR_MODULES_`, so that the module's id is
`assistant` within blockr.dock. As each call of the assistant's model
goes out, the module tells the model what the dock's state holds. It
names the active view, and lists each view in the order of the views
menu, with the panels that its grid places. The dock needs no dependency
on blockr.assistant for this, as for its skill `layout`, which it ships
in `inst/assistant/skills`.

## Examples

``` r
new_dock_plugin()
#> <dock_plugin> dock_plugin of blockr.dock

dock <- new_dock_plugin(
  views = list(
    overview = dock_view(dock_grid("a", "b"), name = "Overview"),
    ae = dock_view("c", folder = "safety")
  ),
  folders = list(safety = dock_folder("Safety")),
  visible = list(b = "outputs")
)

dock
#> <dock_plugin> dock_plugin of blockr.dock (sections: i inputs, o outputs, n neither, unmarked both)
#> ├─ overview (active)
#> └─ <dock_folder> Safety
#>    └─ ae
#> overview<dock_view> Overview (horizontal)
#> ├─ 50%: a
#> └─ 50%: b (o)
#> ae<dock_view> Ae
#> └─ c

names(blockr.core::plugin_state(dock))
#> [1] "views"   "folders" "active"  "visible"
```
