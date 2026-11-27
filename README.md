
# mlr3arena

*mlr3arena* scores the results of a machine learning framework against
the public [TabArena](https://tabarena.ai/) leaderboard. It converts
scores of [mlr3](https://mlr3.mlr-org.com) experiments into the TabArena
result format, downloads the reference results of the leaderboard
methods, and computes the leaderboard and comparison tables per task.
The leaderboard itself is computed by the `tabarena` Python package,
which is called through
[reticulate](https://rstudio.github.io/reticulate/).

## Installation

``` r
pak::pak("mlr-org/mlr3arena")
```

The Python packages are installed by `reticulate` on first use. Set the
environment variable `RETICULATE_PYTHON` to use an existing Python
installation with `tabarena` and `bencheval` instead.

## Running a task

`tabarena_tasks()` lists the 51 tasks of the TabArena-v0.1 suite.

``` r
library(mlr3arena)

head(tabarena_tasks())
#>                                name task_id data_id problem_type n_rows
#>                              <char>   <int>   <int>       <char>  <int>
#> 1:               airfoil_self_noise  363612   46904   regression   1503
#> 2:           Amazon_employee_access  363613   46905       binary  32769
#> 3:                           anneal  363614   46906   multiclass    898
#> 4: Another-Dataset-on-used-Fiat-500  363615   46907   regression   1538
#> 5:                       APSFailure  363616   46908       binary  76000
#> 6:                   bank-marketing  363618   46910       binary  45211
#>    n_features n_numeric n_symbolic n_classes max_cardinality
#>         <int>     <int>      <int>     <int>           <int>
#> 1:          5         4          1        NA              27
#> 2:          9         0          9         2            7518
#> 3:         38         6         32         5               8
#> 4:          7         6          1        NA               3
#> 5:        170       170          0         2              NA
#> 6:         13         5          8         2              12
```

TabArena-Lite evaluates the first predefined split of every task.
`tabarena_lite_split()` returns the task with the row ids of this split,
and `tabarena_measure()` returns the measure TabArena uses for the task.

``` r
library(mlr3)

split = tabarena_lite_split(363621L)
learner = lrn("classif.rpart", predict_type = "prob")
learner$train(split$task, row_ids = split$train_ids)
prediction = learner$predict(split$task, row_ids = split$test_ids)
prediction$score(tabarena_measure(split$task))
```

## Scoring against the leaderboard

The scores of a method are a table with one row per task.

``` r
scores = data.frame(
  task_name = c("diabetes", "anneal", "airfoil_self_noise"),
  measure = c("classif.auc", "classif.logloss", "regr.rmse"),
  score = c(0.84, 0.03, 1.5),
  train_time = c(60, 70, 80)
)
```

`tabarena_compare()` adds the method to the leaderboard and restricts
the leaderboard to the tasks the method was run on.

``` r
comparison = tabarena_compare(scores, method = "my_method")
comparison$leaderboard
```

`tabarena_table()` shows the score of the method on every task next to
the best method and the AutoGluon reference, and `tabarena_wide()`
returns the scores of all methods.

``` r
tabarena_table(comparison)
tabarena_wide(comparison)
```
