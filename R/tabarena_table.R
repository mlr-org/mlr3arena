#' @title Compare Scores with the TabArena Methods per Task
#'
#' @description
#' `tabarena_table()` shows the score of a method on every task next to the best method and
#' a set of reference methods.
#' `tabarena_wide()` returns the scores of all methods on all tasks.
#'
#' Scores are reported in the natural orientation of the metric,
#' so the ROC AUC is maximized while the log-loss and the RMSE are minimized.
#' The rank is `1` for the best method on a task.
#'
#' @param comparison (`tabarena_comparison`)\cr
#'   Result of [tabarena_compare()].
#' @param method (`character(1)`)\cr
#'   Name of the method to show.
#'   Defaults to the new method of the comparison if there is only one.
#' @param reference (`character()`)\cr
#'   Names of leaderboard methods whose scores are added as columns.
#'
#' @return [data.table::data.table()].
#' `tabarena_table()` returns one row per task and split, sorted by problem type and rank, with the columns
#' * `dataset` (`character()`): Name of the task.
#' * `fold` (`integer()`): Index of the split.
#' * `problem_type` (`character()`): `"binary"`, `"multiclass"`, or `"regression"`.
#' * `metric` (`character()`): `"roc_auc"`, `"log_loss"`, or `"rmse"`.
#' * `score` (`numeric()`): Score of `method`.
#' * `rank` (`integer()`): Rank of `method` among all methods, tied methods share the smaller rank.
#' * `n_methods` (`integer()`): Number of methods with a result.
#' * `best_method` (`character()`): Name of the best method.
#' * `best_score` (`numeric()`): Score of the best method.
#' * One column per method in `reference` with its score.
#'
#' `tabarena_wide()` returns one row per task and split with the columns `dataset`, `fold`, `problem_type`,
#' `metric`, and one column per method with its score.
#'
#' @export
#' @examples
#' \dontrun{
#' comparison = tabarena_compare(scores, method = "my_method")
#' tabarena_table(comparison)
#' tabarena_wide(comparison)
#' }
tabarena_table = function(
  comparison,
  method = NULL,
  reference = c("AutoGluon 1.4 (best, 4h)", "AutoGluon 1.5 (extreme, 4h)")
) {
  assert_class(comparison, "tabarena_comparison")
  results = natural_scores(comparison$results)
  if (is.null(method)) {
    if (length(comparison$methods) != 1L) {
      cli_abort("{.arg method} must be set, the comparison holds the new methods {.val {comparison$methods}}.")
    }
    method = comparison$methods
  }
  assert_choice(method, unique(results$method))
  assert_character(reference, any.missing = FALSE, unique = TRUE)
  assert_subset(reference, unique(results$method))

  keys = c("dataset", "fold")
  method_id = method
  # the error is minimized for every metric, so rank 1 is always the best method
  results[, "rank" := frank(metric_error, ties.method = "min"), by = keys]

  tab = results[method == method_id, c(keys, "problem_type", "metric", "score", "rank"), with = FALSE]
  best = results[,
    {
      i = which.min(metric_error)
      list(n_methods = .N, best_method = method[i], best_score = score[i])
    },
    by = keys
  ]
  tab = merge(tab, best, by = keys, sort = FALSE)

  if (length(reference)) {
    wide = dcast(results[method %in% reference], dataset + fold ~ method, value.var = "score")
    tab = merge(tab, wide[, c(keys, reference), with = FALSE], by = keys, all.x = TRUE, sort = FALSE)
  }

  tab[, "problem_type" := factor(problem_type, levels = c("binary", "multiclass", "regression"))]
  setorderv(tab, c("problem_type", "rank", "dataset", "fold"))
  tab[, "problem_type" := as.character(problem_type)]
  tab[]
}

#' @rdname tabarena_table
#' @export
tabarena_wide = function(comparison) {
  assert_class(comparison, "tabarena_comparison")
  results = natural_scores(comparison$results)
  dcast(results, dataset + fold + problem_type + metric ~ method, value.var = "score")
}

# Add the score in the natural orientation of the metric to a copy of the results.
natural_scores = function(results) {
  results = as.data.table(results)
  assert_names(names(results), must.include = c("dataset", "fold", "method", "metric", "metric_error"))

  metrics = tabarena_metrics()
  unknown = setdiff(results$metric, metrics$metric)
  if (length(unknown)) {
    cli_abort("Unknown metric{?s} {.val {unknown}}.")
  }

  higher_better = metrics$higher_better[match(results$metric, metrics$metric)]
  results = copy(results)
  results[, "score" := ifelse(higher_better, 1 - metric_error, metric_error)]
  results[, "fold" := as.integer(fold)]
  results[]
}
