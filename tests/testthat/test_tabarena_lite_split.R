test_that("tabarena_lite_split returns the first split", {
  skip_on_cran()
  skip_if_not_installed("mlr3oml")
  skip_if_offline()

  split = tabarena_lite_split(363621L)
  expect_class(split$task, "TaskClassif")
  expect_equal(split$task$nrow, 748L)
  expect_integerish(split$train_ids, unique = TRUE, any.missing = FALSE)
  expect_integerish(split$test_ids, unique = TRUE, any.missing = FALSE)
  expect_disjunct(split$train_ids, split$test_ids)
  expect_set_equal(c(split$train_ids, split$test_ids), split$task$row_ids)
})

test_that("tabarena_lite_split checks its input", {
  skip_if_not_installed("mlr3oml")
  expect_error(tabarena_lite_split("diabetes"), "OMLTask")
})
