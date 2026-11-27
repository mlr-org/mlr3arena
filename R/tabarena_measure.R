#' @title TabArena Measure
#'
#' @description
#' Returns the measure TabArena evaluates a task with.
#' This is the ROC AUC for binary classification, the log-loss for multiclass classification,
#' and the RMSE for regression.
#'
#' @param task ([mlr3::Task])\cr
#'   Classification or regression task.
#'
#' @return [mlr3::Measure].
#'
#' @export
#' @examples
#' tabarena_measure(mlr3::tsk("sonar"))
#' tabarena_measure(mlr3::tsk("iris"))
#' tabarena_measure(mlr3::tsk("mtcars"))
tabarena_measure = function(task) {
  assert_task(task)
  if (task$task_type %nin% c("classif", "regr")) {
    cli_abort("TabArena has no measure for tasks of type {.val {task$task_type}}.")
  }

  id = if (task$task_type == "regr") {
    "regr.rmse"
  } else if ("twoclass" %in% task$properties) {
    "classif.auc"
  } else {
    "classif.logloss"
  }
  msr(id)
}

# TabArena metric, problem type, and orientation of the supported mlr3 measures
tabarena_metrics = function() {
  data.table(
    measure = c("classif.auc", "classif.logloss", "regr.rmse"),
    metric = c("roc_auc", "log_loss", "rmse"),
    problem_type = c("binary", "multiclass", "regression"),
    higher_better = c(TRUE, FALSE, FALSE)
  )
}
