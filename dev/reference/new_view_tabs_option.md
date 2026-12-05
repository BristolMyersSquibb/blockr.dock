# Views as tabs

A board option that shows the board's views as a line of tabs under the
navbar, a tab for each view and folder at the top of the views menu,
with the views menu reduced to its chevron at the end of the line. A
folder's tab opens a menu of what the folder holds. Off by default, it
sits with the light/dark switch and "Compact" under "Theme options", and
"Show views as tabs" at the foot of the views menu sets it as well. A
board saved with the option on shows the tabs from its first paint.

## Usage

``` r
new_view_tabs_option(value)
```

## Arguments

- value:

  Logical, whether the views show as tabs.

## Value

A `board_option` object.

## Details

A board that holds no value for it takes its default as it opens: the
blockr option `view_tabs`, as `options(blockr.view_tabs = TRUE)` or the
environment variable `BLOCKR_VIEW_TABS` sets it, or off where neither
does (see
[`blockr.core::blockr_option()`](https://bristolmyerssquibb.github.io/blockr.core/reference/blockr_option.html)).
The client defines the board option in the module
`js/view-tabs-option.js`.

## Examples

``` r
new_view_tabs_option(TRUE)
#> view_tabs of blockr.dock: TRUE
```
