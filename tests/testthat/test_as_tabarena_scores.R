test_that("as_tabarena_scores converts a data.frame", {
  scores = as_tabarena_scores(example_scores(), method = "new")
  expect_s3_class(scores, "tabarena_scores")
  expect_data_table(scores, nrows = 3L)
  cols = c("dataset", "fold", "method", "metric_error", "time_train_s", "time_infer_s", "metric", "problem_type",
    "metric_error_val", "method_type")
  expect_names(names(scores), identical.to = cols)
  expect_equal(scores$metric_error, c(0.16, 0.03, 1.5))
  expect_equal(scores$metric, c("roc_auc", "log_loss", "rmse"))
  expect_equal(scores$problem_type, c("binary", "multiclass", "regression"))
  expect_equal(scores$fold, rep(0L, 3L))
  expect_equal(scores$time_infer_s, rep(0, 3L))
  expect_true(all(is.na(scores$metric_error_val)))
  expect_identical(as_tabarena_scores(scores), scores)

  combined = as_tabarena_scores(rbind(scores[1L], scores[2:3]))
  expect_s3_class(combined, "tabarena_scores")
  expect_equal(combined, scores, ignore_attr = TRUE)
})

test_that("as_tabarena_scores uses the optional columns", {
  tab = example_scores()
  tab[, c("predict_time", "tuning_score", "fold", "method") := list(1, c(0.9, 0.02, 1.4), 1L, "other")]
  scores = as_tabarena_scores(tab)
  expect_equal(scores$time_infer_s, rep(1, 3L))
  expect_equal(scores$metric_error_val, c(0.1, 0.02, 1.4))
  expect_equal(scores$fold, rep(1L, 3L))
  expect_equal(scores$method, rep("other", 3L))
})

test_that("as_tabarena_scores checks its input", {
  tab = example_scores()
  expect_error(as_tabarena_scores(tab), "method")
  expect_error(as_tabarena_scores(tab[, -"score"], method = "new"), "score")
  expect_error(as_tabarena_scores(copy(tab)[1L, measure := "classif.ce"], method = "new"), "not used by TabArena")
  expect_error(as_tabarena_scores(copy(tab)[1L, task_name := "iris"], method = "new"), "not part of TabArena")
  expect_error(as_tabarena_scores(rbind(tab, tab), method = "new"), "at most one row")
})

test_that("as_tabarena_scores converts mlr3 results", {
  task_classif = tsk("sonar")
  task_classif$id = "diabetes"
  task_multiclass = tsk("iris")
  task_multiclass$id = "anneal"

  rr = resample(task_classif, lrn("classif.featureless", predict_type = "prob"), rsmp("holdout"))
  scores = as_tabarena_scores(rr)
  expect_s3_class(scores, "tabarena_scores")
  expect_equal(scores$dataset, "diabetes")
  expect_equal(scores$fold, 0L)
  expect_equal(scores$method, "classif.featureless")
  expect_equal(scores$metric, "roc_auc")
  expect_equal(scores$metric_error, 0.5)

  design = data.table(
    task = list(task_classif, task_multiclass),
    learner = list(lrn("classif.featureless", predict_type = "prob")),
    resampling = list(rsmp("holdout")$instantiate(task_classif), rsmp("holdout")$instantiate(task_multiclass))
  )
  bmr = benchmark(design)
  scores = as_tabarena_scores(bmr, method = "featureless")
  expect_s3_class(scores, "tabarena_scores")
  expect_set_equal(scores$dataset, c("diabetes", "anneal"))
  expect_equal(scores$method, rep("featureless", 2L))
  expect_set_equal(scores$metric, c("roc_auc", "log_loss"))
})
