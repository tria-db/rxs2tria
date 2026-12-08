test_that("safe_block logs an error and returns NULL without propagation", {
  skip_if_not_installed("shiny")
  expect_message(
    res <- safe_block(stop("boom"), err_title = "Load", propagate_err = FALSE),
    "Error: Load\nboom"
  )
  expect_null(res)
})

test_that("safe_block re-throws an error once marked as shown", {
  skip_if_not_installed("shiny")
  expect_error(suppressMessages(safe_block(stop("boom"))), class = "modal_shown")
})

test_that("safe_block muffles a warning and continues the block", {
  skip_if_not_installed("shiny")
  expect_no_warning(expect_message(
    res <- safe_block({
      warning("careful")
      "done"
    }),
    "Warning: A warning occurred:\ncareful"
  ))
  expect_equal(res, "done")
})

test_that("other_has_data is TRUE only if another session holds data", {
  state <- new.env()
  state$data_session <- NULL
  expect_false(other_has_data(state, list(token = "a")))
  state$data_session <- "a"
  expect_false(other_has_data(state, list(token = "a")))
  expect_true(other_has_data(state, list(token = "b")))
})
