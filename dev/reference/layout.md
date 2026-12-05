# Writing a grid

A view's grid says which panels the view shows, and where. Its top split
divides the view into tab groups and splits, which divide the other way,
each with its share. A rail on the left or right edge of the view holds
panels outside the splits. Each tab group and each rail holds panels,
the cards of blocks and the UIs of plugins, with a tab for each panel.
The functions here write a grid, which
[`dock_view()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/view.md)
takes:

## Usage

``` r
dock_grid(..., orientation = c("horizontal", "vertical"), sizes = NULL)

panels(..., active = NULL)

group(..., sizes = NULL)

rail(
  ...,
  position = c("left", "right"),
  active = NULL,
  collapsed = FALSE,
  size = 500
)
```

## Arguments

- ...:

  For `dock_grid()` and `group()`, what the split holds: panel
  references, bare ids, character vectors, lists, `panels()` and
  `group()`, and for `dock_grid()` alone, `rail()`. For `panels()` and
  `rail()`, the panels, as panel references or bare ids.

- orientation:

  How the top split divides the view: `"horizontal"`, the default, puts
  its children side by side, and `"vertical"` one above the other.

- sizes:

  The share of each child of the split, positive numbers, one for each
  child.

- active:

  For `panels()` and `rail()`, the panel that it shows, which is its
  first where `active` is `NULL`.

- position:

  For `rail()`, the edge of the view that it sits on, `"left"`, the
  default, or `"right"`.

- collapsed:

  For `rail()`, whether it shows its tabs alone.

- size:

  For `rail()`, its width in pixels while it is open, 500 unless given,
  which fits a row of core's Edit board plugin on one line.

## Value

The function `dock_grid()` returns a `dock_grid`. The function
`panels()` returns a tab group, `group()` a split and `rail()` a
`dock_rail`, which `dock_grid()` takes.

## Details

- The function `dock_grid(...)` writes the grid. Its `...` are what its
  top split holds, in order, and its rails. A panel reference or a bare
  id is a tab group of that panel alone, and a character vector a tab
  group with a tab for each of its ids. A list is a split, which gives
  each of its children an equal share.

- The function `panels(..., active = NULL)` writes a tab group of the
  panels given. It shows `active`, or its first panel where `active` is
  `NULL`.

- The function `group(..., sizes = NULL)` writes a split, which divides
  the other way from the split that holds it, with the share of each
  child in `sizes`.

- The function `rail(..., position = "left")` writes a rail, which holds
  the panels given on the edge of the view that `position` names. The
  grid takes it among the children of `dock_grid()`, but it is none of
  them, so it takes no share in `sizes`.

A grid names each panel by a panel reference, as
[`blk()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md)
and
[`plg()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md)
write them, or by a bare id, which names a block. It keeps each
reference as written, and the dock turns the name of a plugin into the
package and the id of the plugin's class as
[`blockr.core::new_board()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_board.html)
builds the board (see
[`board_views()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/dock.md)).

The shares in `sizes` are positive numbers, which need not sum to 1,
since the grid scales them to ratios that do. A split without `sizes`
gives each of its children an equal share. The grid drops a tab group,
split or rail that holds no panel, and the share of the one it drops
goes to its siblings, in proportion. The functions refuse a share that
is not positive, and a rail's width that is below 0.

## Examples

``` r
# A tab group of a and b, which shows b, beside c
dock_grid(panels("a", "b", active = "b"), "c", sizes = c(0.3, 0.7))
#> <dock_grid> horizontal
#> ├─ 30%: a, b (active)
#> └─ 70%: c

# The block a above a split of b and c
dock_grid("a", group("b", "c"), orientation = "vertical")
#> <dock_grid> vertical
#> ├─ 50%: a
#> └─ 50%: group (horizontal)
#>    ├─ 50%: b
#>    └─ 50%: c

# The block a, with core's Edit board plugin on a rail on the left edge
dock_grid(blk("a"), rail(plg("edit_board_plugin", package = "blockr.core")))
#> <dock_grid>
#> └─ a
#> left rail: edit_board_plugin of blockr.core (plugin)
```
