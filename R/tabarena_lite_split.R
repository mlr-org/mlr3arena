#' @title TabArena-Lite Split
#'
#' @description
#' Returns the split TabArena-Lite evaluates a task on.
#' TabArena-Lite uses the first predefined OpenML split only, which is fold 0 of repeat 0.
#' Requires the \CRANpkg{mlr3oml} package.
#'
#' @param otask ([mlr3oml::OMLTask] | `integer(1)`)\cr
#'   OpenML task or OpenML task id, see [tabarena_tasks()] for the ids of the TabArena tasks.
#'
#' @return Named `list()` with the elements
#' * `task` ([mlr3::Task]): The task.
#' * `train_ids` (`integer()`): Row ids of the training set.
#' * `test_ids` (`integer()`): Row ids of the test set.
#'
#' @export
#' @examples
#' \dontrun{
#' split = tabarena_lite_split(363621L)
#' learner = mlr3::lrn("classif.rpart", predict_type = "prob")
#' learner$train(split$task, row_ids = split$train_ids)
#' prediction = learner$predict(split$task, row_ids = split$test_ids)
#' prediction$score(tabarena_measure(split$task))
#' }
tabarena_lite_split = function(otask) {
  require_namespaces("mlr3oml")
  if (test_integerish(otask, len = 1L, any.missing = FALSE)) {
    otask = mlr3oml::otsk(as.integer(otask))
  }
  assert_class(otask, "OMLTask")

  task = as_task(otask)
  resampling = as_resampling(otask, task = task)

  list(
    task = task,
    train_ids = resampling$train_set(1L),
    test_ids = resampling$test_set(1L)
  )
}
