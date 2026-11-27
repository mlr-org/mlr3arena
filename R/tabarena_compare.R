#' @title Compare Scores with the TabArena Leaderboard
#'
#' @description
#' Computes the TabArena leaderboard with the scores of one or more new methods added.
#' The reference results of the leaderboard methods are downloaded on first use and cached.
#' The leaderboard is computed by the `tabarena` Python package.
#'
#' @details
#' With `only_valid_tasks = TRUE`, all methods are compared on the tasks present in `scores` only,
#' so the Elo and the ranks differ from the public leaderboard unless all tasks were run.
#' For the leaderboard, methods without a result on a task are imputed by TabArena with the result of
#' the default random forest.
#' The Elo is anchored so that the default random forest has an Elo of 1000.
#'
#' @param scores (`data.frame()` | [mlr3::ResampleResult] | [mlr3::BenchmarkResult])\cr
#'   Scores of the new methods, converted with [as_tabarena_scores()].
#' @param ... (any)\cr
#'   Additional arguments passed to [as_tabarena_scores()], for example `method`.
#' @param subset (`character()`)\cr
#'   Subset of the TabArena splits to evaluate.
#'   `"lite"` evaluates the first split of every task only.
#'   If `NULL`, all splits are evaluated.
#' @param only_valid_tasks (`logical(1)`)\cr
#'   If `TRUE`, the leaderboard is restricted to the tasks and splits present in `scores`.
#' @template param_cache_dir
#'
#' @return Named `list()` with class `tabarena_comparison` and the elements
#' * `leaderboard` ([data.table::data.table()]): One row per method with the Elo, the mean rank, the win rate,
#'   the improvability, and the training and inference times, sorted by rank.
#' * `website` ([data.table::data.table()]): The leaderboard in the format of the TabArena website.
#' * `results` ([data.table::data.table()]): The results of all methods per task and split.
#'   A method that failed on a task has no row, unless its result was already imputed in the reference results,
#'   which is marked in the column `imputed`.
#' * `methods` (`character()`): Names of the new methods.
#'
#' @seealso [tabarena_table()] for the comparison per task.
#' @export
#' @examples
#' \dontrun{
#' scores = data.frame(
#'   task_name = c("diabetes", "anneal", "airfoil_self_noise"),
#'   measure = c("classif.auc", "classif.logloss", "regr.rmse"),
#'   score = c(0.84, 0.03, 1.5),
#'   train_time = c(60, 70, 80)
#' )
#' comparison = tabarena_compare(scores, method = "my_method")
#' comparison$leaderboard
#' }
tabarena_compare = function(scores, ..., subset = "lite", only_valid_tasks = TRUE, cache_dir = NULL) {
  scores = as_tabarena_scores(scores, ...)
  assert_character(subset, any.missing = FALSE, min.len = 1L, null.ok = TRUE)
  assert_flag(only_valid_tasks)
  assert_string(cache_dir, min.chars = 1L, null.ok = TRUE)

  tabarena = tabarena_module(cache_dir)
  context = tabarena$contexts$TabArenaContext()

  # compare() prints the complete leaderboard
  py_capture_output({
    res = context$compare(
      output_dir = NULL,
      new_results = r_to_py(as.data.frame(scores)),
      subset = subset,
      only_valid_tasks = only_valid_tasks,
      return_results = TRUE
    )
    leaderboard = py_get_item(res, 0L)
    website = context$leaderboard_to_website_format(leaderboard = leaderboard)
  })

  structure(
    list(
      leaderboard = pandas_to_dt(leaderboard),
      website = pandas_to_dt(website),
      results = pandas_to_dt(py_get_item(res, 1L)),
      methods = unique(scores$method)
    ),
    class = "tabarena_comparison"
  )
}

#' @export
print.tabarena_comparison = function(x, ...) {
  results = x$results
  cli_h1("TabArena comparison")
  cli_li("Tasks: {uniqueN(results$dataset)}")
  cli_li("Methods: {uniqueN(results$method)}")
  cli_li("Imputed results: {sum(results$imputed %in% TRUE)} of {nrow(results)}")
  cli_text("")

  cols = intersect(c("method", "elo", "elo+", "elo-", "rank", "winrate", "improvability"), names(x$leaderboard))
  tab = x$leaderboard[, cols, with = FALSE]
  tab[, "position" := seq_len(.N)]
  setcolorder(tab, "position")
  print(tab[method %in% x$methods], row.names = FALSE, class = FALSE)

  invisible(x)
}
