#' @title Convert to TabArena Scores
#'
#' @description
#' Converts the scores of a method into the result format of TabArena.
#' The result is passed to [tabarena_compare()].
#'
#' TabArena stores every score as an error that is minimized, so the ROC AUC is converted to `1 - AUC`.
#' The measure of a task must be the one TabArena uses for the task, see [tabarena_measure()].
#'
#' @param x (`data.frame()` | [mlr3::ResampleResult] | [mlr3::BenchmarkResult])\cr
#'   Scores of a method.
#'   A `data.frame()` must have one row per task and split with the columns
#'   * `task_name` (`character()`): Name of the task, see [tabarena_tasks()].
#'   * `measure` (`character()`): Id of the measure, `"classif.auc"`, `"classif.logloss"`, or `"regr.rmse"`.
#'   * `score` (`numeric()`): Score on the test set in the natural orientation of the measure.
#'   * `train_time` (`numeric()`): Training time in seconds.
#'
#'   The following columns are optional
#'   * `predict_time` (`numeric()`): Prediction time in seconds, defaults to `0`.
#'   * `tuning_score` (`numeric()`): Validation score in the natural orientation of the measure.
#'   * `fold` (`integer()`): Index of the split, starting at `0`.
#'   * `method` (`character()`): Name of the method.
#'
#'   Scores that are already converted are returned as they are,
#'   so the results of several conversions can be combined with `rbind()`.
#'
#'   A [mlr3::ResampleResult] or [mlr3::BenchmarkResult] must come from TabArena tasks and their OpenML splits,
#'   so that the first iteration of the resampling is fold 0, see [tabarena_lite_split()].
#' @param method (`character(1)`)\cr
#'   Name of the method on the leaderboard.
#'   Ignored if `x` is a `data.frame()` with a column `method`.
#'   Defaults to the id of the learner if `x` is a [mlr3::ResampleResult] or [mlr3::BenchmarkResult].
#' @param fold (`integer(1)`)\cr
#'   Index of the split, used if `x` has no column `fold`.
#'   TabArena-Lite evaluates fold 0 only.
#' @param method_type (`character(1)`)\cr
#'   TabArena type of the method.
#'   `"baseline"` is a complete system such as an AutoML framework, in contrast to a single model configuration.
#' @param ... (any)\cr
#'   Additional arguments passed to the `data.frame()` method.
#'
#' @return [data.table::data.table()] with class `tabarena_scores` and the columns `dataset`, `fold`, `method`,
#'   `metric_error`, `time_train_s`, `time_infer_s`, `metric`, `problem_type`, `metric_error_val`,
#'   and `method_type`.
#'
#' @export
#' @examples
#' scores = data.frame(
#'   task_name = c("diabetes", "anneal", "airfoil_self_noise"),
#'   measure = c("classif.auc", "classif.logloss", "regr.rmse"),
#'   score = c(0.84, 0.03, 1.5),
#'   train_time = c(60, 70, 80)
#' )
#' as_tabarena_scores(scores, method = "my_method")
as_tabarena_scores = function(x, ...) {
  UseMethod("as_tabarena_scores")
}

tabarena_score_cols = c(
  "dataset", "fold", "method", "metric_error", "time_train_s", "time_infer_s", "metric", "problem_type",
  "metric_error_val", "method_type"
)

#' @rdname as_tabarena_scores
#' @export
as_tabarena_scores.data.frame = function(x, method = NULL, fold = 0L, method_type = "baseline", ...) {
  x = as.data.table(x)
  # already converted scores lose their class when they are combined with rbind()
  if (all(tabarena_score_cols %in% names(x))) {
    scores = x[, tabarena_score_cols, with = FALSE]
    setattr(scores, "class", c("tabarena_scores", class(scores)))
    return(scores)
  }
  assert_names(names(x), must.include = c("task_name", "measure", "score", "train_time"))
  assert_string(method, min.chars = 1L, null.ok = "method" %in% names(x))
  fold = assert_int(fold, lower = 0L, coerce = TRUE)
  assert_string(method_type, min.chars = 1L)
  assert_numeric(x$score, any.missing = FALSE)

  metrics = tabarena_metrics()
  unknown = setdiff(x$measure, metrics$measure)
  if (length(unknown)) {
    cli_abort(c(
      "Measure{?s} {.val {unknown}} {?is/are} not used by TabArena.",
      i = "Supported measures are {.val {metrics$measure}}."
    ))
  }

  unknown = setdiff(x$task_name, tabarena_tasks()$name)
  if (length(unknown)) {
    cli_abort(c(
      "Task{?s} {.val {unknown}} {?is/are} not part of TabArena.",
      i = "See {.fn tabarena_tasks} for the names of the tasks."
    ))
  }

  ii = match(x$measure, metrics$measure)
  higher_better = metrics$higher_better[ii]
  to_error = function(score) as.numeric(ifelse(higher_better, 1 - score, score))

  scores = data.table(
    dataset = as.character(x$task_name),
    fold = as.integer(x$fold %??% fold),
    method = as.character(x$method %??% method),
    metric_error = to_error(x$score),
    time_train_s = as.numeric(x$train_time),
    time_infer_s = as.numeric(x$predict_time %??% 0),
    metric = metrics$metric[ii],
    problem_type = metrics$problem_type[ii],
    metric_error_val = if (is.null(x$tuning_score)) NA_real_ else to_error(x$tuning_score),
    method_type = method_type
  )

  if (anyDuplicated(scores, by = c("dataset", "fold", "method"))) {
    cli_abort("Scores must have at most one row per task, fold, and method.")
  }

  setattr(scores, "class", c("tabarena_scores", class(scores)))
  scores
}

#' @rdname as_tabarena_scores
#' @export
as_tabarena_scores.ResampleResult = function(x, method = NULL, method_type = "baseline", ...) {
  measure = tabarena_measure(x$task)
  tab = x$score(c(list(measure), msrs(c("time_train", "time_predict"))))

  scores = data.table(
    task_name = x$task$id,
    measure = measure$id,
    score = tab[[measure$id]],
    train_time = tab$time_train,
    predict_time = tab$time_predict,
    fold = tab$iteration - 1L
  )
  as_tabarena_scores(scores, method = method %??% x$learner$id, method_type = method_type)
}

#' @rdname as_tabarena_scores
#' @export
as_tabarena_scores.BenchmarkResult = function(x, method = NULL, method_type = "baseline", ...) {
  scores = map(x$resample_results$resample_result, as_tabarena_scores, method = method, method_type = method_type)
  scores = rbindlist(scores)

  if (anyDuplicated(scores, by = c("dataset", "fold", "method"))) {
    cli_abort("Scores must have at most one row per task, fold, and method.")
  }

  setattr(scores, "class", c("tabarena_scores", class(scores)))
  scores
}

#' @export
as_tabarena_scores.tabarena_scores = function(x, ...) {
  x
}
