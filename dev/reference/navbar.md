# Navbar items

An app script gives
[`blockr.core::serve()`](https://bristolmyerssquibb.github.io/blockr.core/reference/serve.html)
the items of the dock's navbar, the bar across the top of the dock, in
`navbar`. The bar shows them in their order. R hands them to the dock's
method of
[`blockr.core::frontend_args()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html).
Where the script passes no `navbar`, the method takes
`default_navbar()`. The method checks every item as the app starts. If
the dock cannot draw an item, the method stops the app with an error
that names the item. The method returns the items in `navbar`, and core
sends them to the client in its reply to `hello`. So no board and no
file holds the bar. Every board that the app opens shows the same bar.

## Usage

``` r
navbar_link(id, label, href)

navbar_menu(id, label, ...)

navbar_storage(id)

navbar_item(id, module, package)

is_navbar_item(x)

is_navbar_items(x)

default_navbar()

# S3 method for class 'dock_plugin'
frontend_args(x, ..., navbar = default_navbar())
```

## Arguments

- id:

  The item's id, a non-empty string. For `navbar_storage()`, the id of
  the storage plugin's control.

- label:

  The text of the link or the menu, a non-empty string

- href:

  The URL that the link opens, a non-empty string

- ...:

  For `navbar_menu()`, its links and menus, which combine as with
  [`c()`](https://rdrr.io/r/base/c.html). For
  [`frontend_args()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html),
  the other arguments of
  [`blockr.core::serve()`](https://bristolmyerssquibb.github.io/blockr.core/reference/serve.html).
  The dock refuses them.

- module:

  The id of a module within the package that offers it

- package:

  For `navbar_item()`, the package that offers the module

- x:

  An object. For
  [`frontend_args()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html),
  the dock plugin, from
  [`new_dock_plugin()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/new_dock_plugin.md).

- navbar:

  The items of the bar: an item, a `navbar_items` collection or a list
  of items

## Value

The functions `navbar_link()`, `navbar_menu()`, `navbar_storage()` and
`navbar_item()` return a `navbar_item` object. The function
`default_navbar()` returns a `navbar_items` collection, as do
[`c()`](https://rdrr.io/r/base/c.html) and `[` on items. The checks
`is_navbar_item()` and `is_navbar_items()` return a boolean. The dock's
method of
[`frontend_args()`](https://bristolmyerssquibb.github.io/blockr.core/reference/new_plugin.html)
returns a list with the items in `navbar`, each as a list of its fields.

## Details

The function `default_navbar()` gives the default bar. It holds the
dock's own parts, each under its id, from left to right: the logo
(`logo`), the board's name (`name`), the controls of the app's storage
plugin (`storage`), Undo and Redo (`undo_redo`), the spacer (`spacer`),
the views menu (`views`), the read-only pill (`read_only`) and the
options button (`options`). The spacer takes the free space, so the
items after it sit at the right end of the bar. No function makes a
part, so a script takes one from `default_navbar()`. Besides the dock's
own parts, an item is one of these:

- A link, from `navbar_link()`. It opens in a new tab.

- A menu of links and further menus, from `navbar_menu()`.

- One of the storage plugin's controls, from `navbar_storage()`, by the
  control's id. The dock draws that control in the item's place, and the
  `storage` part draws the other controls.

- A module that a package offers, from `navbar_item()`, by the module's
  id and the package that offers it, as
  `navbar_item("deck", "deck_button", package = "blockr.test")`. The
  module draws the item. R checks that the id and the package are
  non-empty strings. It does not check that the package offers the
  module. The client loads the module as it draws the bar.

Items combine with [`c()`](https://rdrr.io/r/base/c.html). The operator
`[` reorders or drops them, by id or by position. The operator `[[`
extracts one, and [`names()`](https://rdrr.io/r/base/names.html) gives
their ids. Ids are unique among the items of the bar, and among the
items of each menu.

A script builds its bar from `default_navbar()`. It appends items of its
own with [`c()`](https://rdrr.io/r/base/c.html), as the examples below
append a menu. It keeps only some of the dock's own parts with `[`, as
in `default_navbar()[c("logo", "views")]`.

Each item is a list of its `kind`, its `id` and the fields of its kind.
R writes it as a JSON object for the client. The kinds are `part`,
`storage`, `link` with `label` and `href`, `menu` with `label` and
`items`, and `module` with `module`, a list of the module's `package`
and `id`, which R writes as
`{ "package": "blockr.test", "id": "deck_button" }`.

## Examples

``` r
issues <- "https://github.com/BristolMyersSquibb/blockr/issues/new"

help <- navbar_menu(
  "help",
  "Help",
  navbar_link("issues", "Report an issue", issues)
)

items <- c(default_navbar(), help)
names(items)
#> [1] "logo"      "name"      "storage"   "undo_redo" "spacer"    "views"    
#> [7] "read_only" "options"   "help"     
names(items[c("help", "options")])
#> [1] "help"    "options"

if (interactive()) {
  blockr.core::serve(blockr.core::new_board(), navbar = items)
}
```
