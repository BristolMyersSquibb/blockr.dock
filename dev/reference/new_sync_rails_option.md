# Rails in step across views

A board option that opens and closes the rails of every view together.
Collapsing or expanding the rail on one edge of a view does the same to
the rail on that edge of every other view, and a view visited for the
first time opens with its rails the way the views already visited show
theirs. Only a rail holding panels takes part: an empty one is not
shown. On by default; switched off, each view keeps its rails as they
were left there.

## Usage

``` r
new_sync_rails_option(value)
```

## Arguments

- value:

  Logical, whether the rails are kept in step.

## Value

A `board_option` object.

## Details

A board that holds no value for it takes its default as it opens: the
blockr option `sync_rails`, as `options(blockr.sync_rails = FALSE)` or
the environment variable `BLOCKR_SYNC_RAILS` sets it, or on where
neither does (see
[`blockr.core::blockr_option()`](https://bristolmyerssquibb.github.io/blockr.core/reference/blockr_option.html)).
The client defines the board option in the module
`js/sync-rails-option.js`.

## Examples

``` r
new_sync_rails_option(FALSE)
#> sync_rails of blockr.dock: FALSE
```
