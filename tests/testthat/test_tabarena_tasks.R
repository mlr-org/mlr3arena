test_that("tabarena_tasks returns the 51 tasks", {
  tasks = tabarena_tasks()
  expect_data_table(tasks, nrows = 51L, key = NULL)
  expect_integer(tasks$task_id, unique = TRUE, any.missing = FALSE)
  expect_character(tasks$name, unique = TRUE, any.missing = FALSE)
  expect_equal(c(table(tasks$problem_type)), c(binary = 30L, multiclass = 8L, regression = 13L))
  expect_true(all(is.na(tasks[problem_type == "regression", n_classes])))
})
