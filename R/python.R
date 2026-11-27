# Directory the reference results are cached in.
tabarena_cache_dir = function(cache_dir = NULL) {
  env = Sys.getenv("TABARENA_CACHE", unset = NA_character_)
  cache_dir %??%
    getOption("mlr3arena.cache") %??%
    (if (is.na(env) || !nzchar(env)) NULL else env) %??%
    tools::R_user_dir("mlr3arena", which = "cache")
}

# Import the tabarena Python package and point it to the cache directory.
tabarena_module = function(cache_dir = NULL) {
  # with a display, matplotlib selects an interactive backend that fails if Python has no working Tcl/Tk,
  # such as the builds installed by uv
  if (!nzchar(Sys.getenv("MPLBACKEND")) && py_module_available("matplotlib")) {
    import("matplotlib")$use("Agg")
  }

  tabarena = tryCatch(import("tabarena", convert = FALSE), error = function(e) {
    cli_abort(
      c(
        "Failed to import the Python package {.pkg tabarena}.",
        i = "The package is installed by {.fn reticulate::py_require} unless {.envvar RETICULATE_PYTHON} is set.",
        i = "If you manage Python yourself, install {.pkg tabarena} and {.pkg bencheval} from
          {.url https://github.com/autogluon/tabarena}."
      ),
      parent = e
    )
  })

  cache_dir = path.expand(tabarena_cache_dir(cache_dir))
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  tabarena$loaders$set_tabarena_cache_root(cache_dir)
  tabarena
}

# Convert a pandas data frame to a data.table.
# A named index, such as the method of the leaderboard, becomes a column.
pandas_to_dt = function(df) {
  index_names = py_to_r(import("builtins", convert = FALSE)$list(df$index$names))
  has_named_index = some(index_names, Negate(is.null))
  if (has_named_index) {
    df = df$reset_index()
  }
  # columns holding Python objects have no R counterpart
  df = df$drop(columns = "method_metadata", errors = "ignore")
  tab = as.data.table(py_to_r(df))
  setattr(tab, "pandas.index", NULL)

  # pandas object columns that mix values and NaN arrive as lists
  list_cols = names(which(map_lgl(tab, function(col) is.list(col) && all(lengths(col) <= 1L))))
  for (col in list_cols) {
    values = tab[[col]]
    values[map_lgl(values, function(value) is.null(value) || (is.numeric(value) && is.nan(value)))] = list(NA)
    set(tab, j = col, value = unlist(values))
  }
  if ("fold" %in% names(tab)) {
    set(tab, j = "fold", value = as.integer(tab$fold))
  }
  tab[]
}
