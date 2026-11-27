test_that("tabarena_table compares a method per task", {
  tab = tabarena_table(example_comparison(), reference = "ref")
  expect_data_table(tab, nrows = 3L)
  expect_equal(tab$dataset, c("diabetes", "anneal", "airfoil_self_noise"))
  expect_equal(tab$score, c(0.9, 0.5, 2))
  expect_equal(tab$rank, c(1L, 2L, 2L))
  expect_equal(tab$n_methods, c(3L, 3L, 2L))
  expect_equal(tab$best_method, c("new", "other", "ref"))
  expect_equal(tab$best_score, c(0.9, 0.4, 1))
  expect_equal(tab$ref, c(0.8, 0.5, 1))
})

test_that("tabarena_table checks its input", {
  comparison = example_comparison()
  expect_error(tabarena_table(comparison), "AutoGluon")
  expect_error(tabarena_table(comparison, method = "missing", reference = "ref"), "missing")
  comparison$methods = c("new", "other")
  expect_error(tabarena_table(comparison, reference = "ref"), "must be set")
  expect_data_table(tabarena_table(comparison, method = "other", reference = character()), nrows = 2L)
})

test_that("tabarena_wide returns the scores of all methods", {
  wide = tabarena_wide(example_comparison())
  expect_data_table(wide, nrows = 3L)
  expect_names(names(wide), permutation.of = c("dataset", "fold", "problem_type", "metric", "new", "ref", "other"))
  expect_equal(wide[dataset == "diabetes", new], 0.9)
  expect_true(is.na(wide[dataset == "airfoil_self_noise", other]))
})
