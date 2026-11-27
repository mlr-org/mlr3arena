# The Python tests only run against an explicitly configured Python installation,
# so that the test suite never triggers the installation of the Python packages.
skip_if_no_tabarena = function() {
  skip_on_cran()
  skip_if_offline()
  skip_if(!nzchar(Sys.getenv("RETICULATE_PYTHON")), "RETICULATE_PYTHON is not set")
  skip_if_not(reticulate::py_module_available("tabarena"), "Python package tabarena is not available")
}

example_scores = function() {
  data.table(
    task_name = c("diabetes", "anneal", "airfoil_self_noise"),
    measure = c("classif.auc", "classif.logloss", "regr.rmse"),
    score = c(0.84, 0.03, 1.5),
    train_time = c(60, 70, 80)
  )
}

example_comparison = function() {
  results = data.table(
    dataset = rep(c("diabetes", "anneal", "airfoil_self_noise"), each = 3L),
    fold = 0L,
    method = rep(c("new", "ref", "other"), times = 3L),
    metric = rep(c("roc_auc", "log_loss", "rmse"), each = 3L),
    problem_type = rep(c("binary", "multiclass", "regression"), each = 3L),
    metric_error = c(0.1, 0.2, 0.3, 0.5, 0.5, 0.4, 2, 1, 3)
  )
  structure(list(results = results[-9L], methods = "new"), class = "tabarena_comparison")
}
