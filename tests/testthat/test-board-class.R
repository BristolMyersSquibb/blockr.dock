test_that("dock board", {

  board0 <- new_dock_board()

  expect_s3_class(board0, "dock_board")
  expect_true(is_dock_board(board0))

  board1 <- new_dock_board(
    list(
      d = new_merge_block(),
      a = new_dataset_block(),
      c = new_subset_block(),
      e = new_subset_block(),
      b = new_dataset_block()
    ),
    data.frame(
      id = c("ad", "cd", "bc", "de"),
      from = c("a", "c", "b", "d"),
      to = c("d", "d", "c", "e"),
      input = c("x", "y", "", "")
    ),
    list(bc = c("b", "c")),
    extensions = new_edit_board_extension()
  )

  expect_s3_class(board1, "dock_board")
  expect_true(is_dock_board(board1))

  expect_setequal(board_block_ids(board1), letters[1:5])
  expect_setequal(board_link_ids(board1), c("ad", "cd", "bc", "de"))
  expect_setequal(board_stack_ids(board1), "bc")

  # The extension rides the left rail, so the splitview arranges the five
  # blocks while the grid still places all six.
  expect_length(grid_tree_ids(active_view_grid(board1)), 5L)
  expect_length(layout_panel_ids(active_view_grid(board1)), 6L)
  expect_identical(
    rail_panel_ids(active_view_grid(board1)[["rails"]]),
    "ext_panel-edit_board"
  )

  empty <- clear_board(board1)

  expect_length(board_blocks(empty), 0L)
  expect_length(board_links(empty), 0L)
  expect_length(board_stacks(empty), 0L)

  expect_length(grid_tree_ids(active_view_grid(empty)), 0L)
  expect_identical(
    rail_panel_ids(active_view_grid(empty)[["rails"]]),
    "ext_panel-edit_board"
  )

  expect_identical(
    board_options(board1),
    board_options(empty)
  )
})

test_that("str_value.dock_board renders every section", {

  board <- new_dock_board(
    blocks = c(a = new_dataset_block("iris"), b = new_head_block()),
    links = c(ab = new_link("a", "b", "data")),
    stacks = list(
      grp = new_dock_stack(c("a", "b"), name = "Group A", color = "#ff0000")
    ),
    views = list(one = "a", two = "b"),
    active = "two",
    extensions = new_edit_board_extension()
  )

  expect_snapshot(cat(str_value(board)))
})

test_that("str_value.dock_board renders empty sections", {

  board <- new_dock_board(
    blocks = c(a = new_dataset_block()),
    views = list(main = "a")
  )

  expect_snapshot(cat(str_value(board)))
})

test_that("str() on a dock_board displays via the inherited str.board", {

  board <- new_dock_board(
    blocks = c(a = new_dataset_block()),
    views = list(main = "a"),
    extensions = new_edit_board_extension()
  )

  # No str.dock_board method exists: the inherited str.board re-dispatches
  # str_value() to str_value.dock_board, so the dock sections still display.
  expect_snapshot(str(board))
})

test_that("as_dock_board() preserves plain board options", {

  brd <- new_board(
    blocks = c(a = new_dataset_block("iris")),
    options = new_board_options(
      new_n_rows_option(10L),
      new_page_size_option(7L),
      new_board_name_option("Plain board")
    )
  )

  dock <- as_dock_board(brd)
  opts <- board_options(dock)

  expect_s3_class(dock, "dock_board")
  expect_true(
    all(c("n_rows", "page_size", names(dock_board_options())) %in% names(opts))
  )
  expect_identical(board_option_value(opts[["n_rows"]]), 10L)
  expect_identical(board_option_value(opts[["page_size"]]), 7L)
  expect_identical(board_option_value(opts[["board_name"]]), "Plain board")

  explicit <- new_board_options(new_n_rows_option(25L))
  override <- as_dock_board(brd, options = explicit)

  expect_identical(names(board_options(override)), "n_rows")
  expect_identical(board_option_value(board_options(override)[["n_rows"]]), 25L)
})
