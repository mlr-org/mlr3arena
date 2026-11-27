#' @import checkmate
#' @import data.table
#' @import mlr3
#' @import mlr3misc
#' @importFrom cli cli_abort cli_text cli_h1 cli_li
#' @importFrom utils globalVariables
#' @importFrom reticulate import py_require py_to_r r_to_py py_capture_output py_get_item py_module_available
#'
#' @section Python:
#' The leaderboard is computed by the `tabarena` and `bencheval` Python packages, which are called through
#' \CRANpkg{reticulate}.
#' The package declares both with [reticulate::py_require()], so `reticulate` installs them into a cached environment
#' the first time Python is needed.
#' Set the environment variable `RETICULATE_PYTHON` to use an existing Python installation instead.
#'
#' @section Options:
#' * `mlr3arena.tabarena_ref`: Git reference of the [tabarena repository](https://github.com/autogluon/tabarena)
#'   that is installed.
#'   Defaults to a commit that is pinned by the package, so that leaderboards are reproducible.
#'   Set it to `"main"` before the package is loaded to compare against the latest leaderboard methods.
#' * `mlr3arena.cache`: Directory in which the reference results of the leaderboard methods are cached.
#'   If not set, the environment variable `TABARENA_CACHE` is used,
#'   and if this is not set either, the user cache directory of the package.
"_PACKAGE"

# commit of https://github.com/autogluon/tabarena the package is developed against
tabarena_commit = "36e736afbcc04be1256eddcfa28a695c0209b94b"

.onLoad = function(libname, pkgname) {
  # nocov start
  ref = getOption("mlr3arena.tabarena_ref", tabarena_commit)
  url = "git+https://github.com/autogluon/tabarena.git"
  py_require(
    c(
      # compare() imports the plotting dependencies even if no figures are written
      sprintf("tabarena[plot] @ %s@%s#subdirectory=packages/tabarena", url, ref),
      sprintf("bencheval @ %s@%s#subdirectory=packages/bencheval", url, ref)
    ),
    python_version = ">=3.11,<3.14"
  )
} # nocov end

globalVariables(c(
  ".", "dataset", "fold", "imputed", "method", "metric", "metric_error", "problem_type", "rank", "score"
))
