# Panel references

A grid places panels, each the card of a block or the UI of a plugin,
and names each panel by a panel reference (see
[`dock_grid()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md)).
The function `blk()` names the panel of a block, by the block's id. The
function `plg()` names the panel of a plugin, by the name that the app
script gives the plugin in the `plugins` of
[`blockr.core::new_board()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_board.html),
or else by the plugin's class: the class's id, with its package in
`package`, as `plg("edit_board_plugin", package = "blockr.core")`. A
bare id names a panel too, that of the block of that id.

## Usage

``` r
blk(id)

plg(id, package = NULL)

is_panel_ref(x)
```

## Arguments

- id:

  For `blk()`, the id of a block. For `plg()`, the name of a plugin in
  the `plugins` of
  [`blockr.core::new_board()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_board.html),
  or the id of a plugin's class within its package.

- package:

  For `plg()`, the package of the plugin's class, as
  [`blockr.core::available_plugins()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html)
  gives it in `package`, or `NULL` where `id` is the name of a plugin.

- x:

  An object.

## Value

The functions `blk()` and `plg()` return a `panel_ref`, and
`is_panel_ref()` returns a boolean.

## Details

The dock refuses no plugin class, since a class may be that of a plugin
that
[`blockr.core::serve()`](https://bristolmyerssquibb.github.io/blockr.core/reference/serve.html)
adds to the app. As
[`new_board()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_board.html)
builds the board, it refuses a `plg()` without a package that names no
plugin in the board's `plugins` (see
[`board_views()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/dock.md)).
As the dock starts, it drops the panel of a plugin that the app does not
run.

## Examples

``` r
blk("a")
#> <panel_ref> blk("a") 
plg("edit")
#> <panel_ref> plg("edit") 
plg("edit_board_plugin", package = "blockr.core")
#> <panel_ref> plg("edit_board_plugin", package = "blockr.core") 

dock_grid(blk("a"), "b", rail(plg("edit")))
#> <dock_grid> horizontal
#> ├─ 50%: a
#> └─ 50%: b
#> left rail: edit (plugin)
```
