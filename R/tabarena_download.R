#' @title Download TabArena Reference Results
#'
#' @description
#' Downloads the results of the leaderboard methods into the cache directory.
#' [tabarena_compare()] downloads missing results itself,
#' so this function is only needed to fill the cache in advance, for example on a machine without internet access
#' at the time of the comparison.
#' Results that are already cached are not downloaded again.
#'
#' @template param_cache_dir
#'
#' @return `character(1)` with the path of the cache directory, invisibly.
#'
#' @export
#' @examples
#' \dontrun{
#' tabarena_download()
#' }
tabarena_download = function(cache_dir = NULL) {
  assert_string(cache_dir, min.chars = 1L, null.ok = TRUE)
  tabarena = tabarena_module(cache_dir)

  context = tabarena$contexts$TabArenaContext()
  py_capture_output(context$load_results(download_results = "auto"))

  invisible(path.expand(tabarena_cache_dir(cache_dir)))
}
