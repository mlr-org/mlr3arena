test_that("tabarena_compare computes the leaderboard", {
  skip_if_no_tabarena()

  comparison = tabarena_compare(example_scores(), method = "new")
  expect_s3_class(comparison, "tabarena_comparison")
  expect_equal(comparison$methods, "new")

  leaderboard = comparison$leaderboard
  expect_data_table(leaderboard, min.rows = 2L)
  expect_names(names(leaderboard), must.include = c("method", "elo", "rank", "winrate", "improvability"))
  expect_true("new" %in% leaderboard$method)
  expect_equal(leaderboard[method == "RF (default)", elo], 1000)

  results = comparison$results
  expect_set_equal(results$dataset, c("diabetes", "anneal", "airfoil_self_noise"))
  expect_integer(results$fold)
  expect_true(all(results$fold == 0L))
  expect_logical(results$imputed)

  expect_data_table(comparison$website, min.rows = 2L)
  expect_data_table(tabarena_table(comparison), nrows = 3L)
  expect_output(suppressMessages(print(comparison)), "new")
})

test_that("tabarena_download returns the cache directory", {
  skip_if_no_tabarena()

  cache_dir = tabarena_download()
  expect_directory_exists(cache_dir)
})

test_that("tabarena_methods returns the leaderboard methods", {
  skip_if_no_tabarena()

  methods = tabarena_methods()
  expect_data_table(methods, min.rows = 2L)
  expect_names(names(methods), must.include = c("method", "display_name", "method_type", "suite", "date", "can_hpo"))
  expect_character(methods$method, unique = TRUE, any.missing = FALSE)
  expect_subset(c("config", "baseline"), methods$method_type)
  expect_false(is.unsorted(methods$date))
})
