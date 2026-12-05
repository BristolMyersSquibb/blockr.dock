# Compact block headers

A board option that switches every block header to its compact form: an
eyebrow line over the block's content, with the block icon at 20px and
the name in small capitals. Off by default, which keeps the regular
header (a 32px block icon and a 16px title that may wrap to two lines).
It sits with the light/dark switch under "Theme options".

## Usage

``` r
new_compact_option(value)
```

## Arguments

- value:

  Logical, whether headers start compact.

## Value

A `board_option` object.

## Details

A board that holds no value for it takes its default as it opens: the
blockr option `compact`, as `options(blockr.compact = TRUE)` or the
environment variable `BLOCKR_COMPACT` sets it, or off where neither does
(see
[`blockr.core::blockr_option()`](https://bristolmyerssquibb.github.io/blockr.core/reference/blockr_option.html)).
The client defines the board option, with its label, category, schema,
UI and default, in the module `js/compact-option.js`, which the package
lists in its `._BLOCKR_MODULES_` (see
[`new_dock_plugin()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/new_dock_plugin.md)).

## Examples

``` r
new_compact_option(TRUE)
#> compact of blockr.dock: TRUE
```
