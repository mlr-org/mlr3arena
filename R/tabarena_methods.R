#' @title TabArena Leaderboard Methods
#'
#' @description
#' Returns the methods of the TabArena leaderboard that [tabarena_compare()] compares against.
#' The methods are defined by the installed version of the `tabarena` Python package,
#' so the latest `date` shows how recent the leaderboard is.
#'
#' A model family with `can_hpo = TRUE` appears on the leaderboard as three methods,
#' with the suffixes `(default)`, `(tuned)`, and `(tuned + ensemble)`.
#'
#' @return [data.table::data.table()] with one row per method, sorted by `date` and `method`.
#' The most important columns are
#' * `method` (`character()`): Name of the method in TabArena.
#' * `display_name` (`character()`): Name of the method on the leaderboard.
#' * `method_type` (`character()`): `"config"` for a model family and `"baseline"` for a complete system.
#' * `suite` (`character()`): Name of the result set the results of the method are taken from.
#' * `date` (`character()`): Date of the result set.
#' * `date_introduced` (`character()`): When the method was published, given as a year, a month, or a day.
#' * `can_hpo` (`logical()`): Whether tuned variants of the method are on the leaderboard.
#' * `compute` (`character()`): `"cpu"` or `"gpu"`.
#' * `verified` (`logical()`): Whether the results were verified by the authors of the method.
#' * `reference_url` (`character()`): Link to the publication of the method.
#'
#' @export
#' @examples
#' \dontrun{
#' methods = tabarena_methods()
#' max(methods$date)
#' }
tabarena_methods = function() {
  tabarena = tabarena_module()
  context = tabarena$contexts$TabArenaContext()

  # the download location is a Python dictionary
  info = context$method_metadata_collection$info()$drop(columns = "cache_kwargs", errors = "ignore")
  tab = pandas_to_dt(info)
  setorderv(tab, c("date", "method"))
  tab[]
}
