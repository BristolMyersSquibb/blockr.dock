# The dock's state on a board

An app script builds its board with
[`blockr.core::new_board()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_board.html),
and gives the dock's state among the board's `plugins`, as the dock
plugin that
[`new_dock_plugin()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/new_dock_plugin.md)
makes. The script may name the board's other plugins there, as
`plugins = list(new_dock_plugin(...), edit = new_edit_board_plugin())`,
and a grid then names a plugin's panel by that name, as `plg("edit")`. A
grid may also name a plugin by its class, with the class's package, as
`plg("edit_board_plugin", package = "blockr.core")`, and so name a
plugin that the board does not hold, such as one that keeps no state.

## Usage

``` r
board_views(x)

active_view(x)

board_visible(x)
```

## Arguments

- x:

  A board.

## Value

The function `board_views()` returns a list of views, by id, each a
`dock_view`, and `active_view()` returns the id of the active view, or
`NULL` where the board holds no view. The function `board_visible()`
returns a list that gives the sections of each card that hides one, by
block id, as `list(b = "outputs")`.

## Details

As
[`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_board.html)
builds the board, the dock completes its state on it, through its method
of
[`blockr.core::complete_plugin()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html).
Where a grid names a plugin by the name that the script gives it, the
dock names it by the package and the id of the plugin's class instead,
as the board holds the plugin. It then refuses, naming each, a grid that
places a panel twice, as a grid does that names one plugin both by its
name and by its class. It refuses a
[`plg()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md)
without a package whose id is not the name of one of the board's
plugins. It refuses no plugin class, since a grid may name a plugin that
[`blockr.core::serve()`](https://bristolmyerssquibb.github.io/blockr.core/reference/serve.html)
adds to the app. Last, it refuses a grid or an entry of `visible` that
names a block that the board lacks.

The readers take a board. The function `board_views()` reads its views,
each as
[`dock_view()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/view.md)
writes it, with its grid. Each grid names its panels with
[`blk()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md)
and
[`plg()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/panel-ref.md),
the latter by the package and the id of the plugin's class. So a script
can build one board from another, as
`new_dock_plugin(views = board_views(board)["main"])` does. The function
`active_view()` reads the id of the active view. The function
`board_visible()` reads the sections that each block's card shows, by
the block's id, as the `visible` of
[`new_dock_plugin()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/new_dock_plugin.md)
takes them. It lists only the cards that hide a section, since a card
without an entry shows both. A script that builds a board from another
keeps the entries of the blocks that the new board holds, since
[`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_board.html)
refuses an entry for a block that the board lacks (see
[`view_blocks()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/view.md)).

## Examples

``` r
board <- blockr.core::new_board(
  blocks = c(
    a = blockr.core::new_dataset_block("iris"),
    b = blockr.core::new_head_block()
  ),
  links = list(from = "a", to = "b"),
  plugins = list(
    new_dock_plugin(
      views = list(
        main = dock_view(
          dock_grid("a", "b", rail(plg("edit"))),
          name = "Main"
        ),
        side = dock_view("b")
      ),
      active = "side",
      visible = list(b = "outputs")
    ),
    edit = blockr.core::new_edit_board_plugin()
  )
)

names(board_views(board))
#> [1] "main" "side"
active_view(board)
#> [1] "side"
view_name(board_views(board)[["side"]])
#> [1] "Side"
view_blocks(board_views(board)[["main"]])
#> [1] "a" "b"
board_visible(board)
#> $b
#> [1] "outputs"
#> 
```
