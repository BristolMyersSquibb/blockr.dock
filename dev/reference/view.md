# Views and folders

The dock shows one view of the board at a time, a grid of panels, and
its views menu lists every view, grouped in folders (see
[`new_dock_plugin()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/new_dock_plugin.md)).
The function `dock_view()` writes a view, and `dock_folder()` a folder.

## Usage

``` r
dock_view(grid, name = NULL, folder = NULL)

dock_folder(name, folder = NULL)

view_name(x)

view_blocks(x)
```

## Arguments

- grid:

  The view's grid, as
  [dock_grid()](https://rdrr.io/r/graphics/layout.html) writes it, or
  the panels that its default grid places.

- name:

  The name of the view or folder, which the user sees. It is a string
  that holds more than spaces, and a view without one is named after its
  id.

- folder:

  The id of the folder that the view or folder sits in, or `NULL` for
  the top.

- x:

  A view, as `dock_view()` writes it.

## Value

The function `dock_view()` returns a `dock_view`, `dock_folder()` a
`dock_folder`, and `view_name()` the name of the view, a string, or
`NULL` for a view without one. The function `view_blocks()` returns the
ids of the blocks, a character vector.

## Details

A view takes its grid, as
[dock_grid()](https://rdrr.io/r/graphics/layout.html) writes it, which
says which panels the view shows, and where. In place of a grid, it may
take the panels that it shows, as bare ids, panel references (see
[`blk()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md)),
or a list of them. R then gives the view the default grid over those
panels: the plugins' panels in one tab group, beside the blocks' panels
in another. A view without a name is named after its id, as "Adverse
events" for `adverse_events`.

A folder groups views and other folders in the views menu, at any depth,
and does not change what a view shows. A view or folder sits in the
folder whose id it names in `folder`, which is the folder's name in the
`folders` of
[`new_dock_plugin()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/new_dock_plugin.md),
and at the top where it names none.

The function `view_name()` reads the name of a view, such as one that
[`board_views()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/dock.md)
reads from a board. The function `view_blocks()` reads the ids of the
blocks whose panels a view shows. It reads them from the view's grid, or
from the panels that the view is given in place of a grid. The ids come
in the order of the grid: first those of its tab groups, depth first,
then those of its rails, left before right.

## Examples

``` r
dock_view(dock_grid("a", "b"), name = "Overview")
#> <dock_view> Overview (horizontal)
#> ├─ 50%: a
#> └─ 50%: b
dock_view(c("a", "b"), folder = "safety")
#> <dock_view> (in safety)
#> panels: a, b
dock_folder("Safety")
#> <dock_folder> Safety

view_name(dock_view("a", name = "Overview"))
#> [1] "Overview"

view_blocks(
  dock_view(
    dock_grid(
      panels("a", "b"),
      rail(plg("edit_board_plugin", package = "blockr.core"))
    )
  )
)
#> [1] "a" "b"
```
