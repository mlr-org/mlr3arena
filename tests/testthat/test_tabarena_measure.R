test_that("tabarena_measure selects the measure by problem type", {
  expect_equal(tabarena_measure(tsk("sonar"))$id, "classif.auc")
  expect_equal(tabarena_measure(tsk("iris"))$id, "classif.logloss")
  expect_equal(tabarena_measure(tsk("mtcars"))$id, "regr.rmse")
  expect_error(tabarena_measure("sonar"))
})
