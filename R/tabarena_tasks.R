#' @title TabArena Tasks
#'
#' @description
#' Returns the 51 tasks of the TabArena-v0.1 suite (OpenML collection 457).
#' The suite contains 30 binary classification, 8 multiclass classification, and 13 regression tasks.
#'
#' @return [data.table::data.table()] with one row per task and the columns
#' * `name` (`character()`): Name of the task, which is the name of the dataset on the leaderboard.
#' * `task_id` (`integer()`): OpenML task id.
#' * `data_id` (`integer()`): OpenML data id.
#' * `problem_type` (`character()`): `"binary"`, `"multiclass"`, or `"regression"`.
#' * `n_rows` (`integer()`): Number of rows.
#' * `n_features` (`integer()`): Number of features.
#' * `n_numeric` (`integer()`): Number of numeric features.
#' * `n_symbolic` (`integer()`): Number of symbolic features, which are all features that are not numeric.
#' * `n_classes` (`integer()`): Number of classes, `NA` for regression tasks.
#' * `max_cardinality` (`integer()`): Largest number of distinct values of a symbolic feature in the data,
#'   `NA` for tasks without symbolic features.
#'
#' The numbers of features do not include the target.
#'
#' @source
#' The tasks are taken from [OpenML](https://www.openml.org/search?type=study&study_type=task&id=457),
#' and the numbers of features and the cardinality are computed from the data.
#' The names, problem types, numbers of rows, and numbers of features agree with the task metadata of
#' the `tabarena` Python package.
#'
#' @export
#' @examples
#' tabarena_tasks()
tabarena_tasks = function() {
  fread(system.file("extdata", "tabarena_tasks.csv", package = "mlr3arena", mustWork = TRUE))
}
