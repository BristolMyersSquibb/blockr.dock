# Grids

A `dock_grid` is a view's grid, as
[dock_grid()](https://rdrr.io/r/graphics/layout.html) writes it. The
function `is_dock_grid()` tests whether an object is one. The function
`validate_dock_grid()` returns a grid, and refuses one that is not in
its canonical form, as
[`dock_grid()`](https://bristolmyerssquibb.github.io/blockr.dock/dev/reference/layout.md)
writes it. In that form, the shares of each split are positive and sum
to 1. No tab group, split or rail is empty, and each tab group and rail
shows one of its own panels. A view has at most one rail on each of its
two edges, left and right.

## Usage

``` r
is_dock_grid(x)

validate_dock_grid(x)
```

## Arguments

- x:

  An object.

## Value

The function `is_dock_grid()` returns a boolean, and
`validate_dock_grid()` its input, invisibly.

## Examples

``` r
grid <- dock_grid("a", "b", sizes = c(1, 3))
is_dock_grid(grid)
#> [1] TRUE
grid$sizes
#> [1] 0.25 0.75
```
