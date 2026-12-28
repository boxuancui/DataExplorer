# Baseline model

Fit a plain model on automatically cleaned features and say how well it
predicts `response` on held-out rows: a yardstick for what the features
carry, before any modelling. A numeric response gets a linear
regression, a binary one a logistic regression, and one with 3 to 10
classes one-vs-rest logistic regressions. Only base R's `stats` is used.
`agent_report` gives the same baseline, for the predict goal.

## Usage

``` r
agent_baseline(
  data,
  response,
  goal = c("predict", "forecast"),
  time = NULL,
  seed = 1L,
  max_rows = 1e+05,
  values = TRUE
)
```

## Arguments

- data:

  input data, as
  [create_report](https://boxuancui.github.io/DataExplorer/reference/create_report.md)
  takes it. `NaN` is read as `NA`. A time difference is read as a
  number, in its own units.

- response:

  name (or position) of the response column.

- goal:

  "predict" (the default) fits the baseline above. "forecast" scores a
  time-based holdout instead, as described under "Forecast".

- time:

  for `goal = "forecast"`, the date or date-time column to order by; the
  first one found when `NULL`. With another goal it is an error.

- seed:

  an integer seed for the sample, the split and the shuffles.
  `goal = "forecast"` draws nothing at random: it only keeps the seed in
  its result.

- max_rows:

  most rows to use, at least 10; more are sampled. Not used by
  `goal = "forecast"`, which does not sample.

- values:

  may the recipe name levels, months and weekdays of the data? `FALSE`
  leaves them out, so that none is printed, as
  `agent_report(values = FALSE)` does. The model in the result still
  holds the data. The recipe of `goal = "forecast"` never names any.

## Value

an object of class `de_agent_baseline`, a list with

- type: "regression", "binary" or "multiclass".

- model: the fitted `lm` or `glm`; for "multiclass" a list of `glm`s,
  one per class. It takes the cleaned and standardised columns, so
  `predict` with it on the data as given stops or gives wrong numbers.

- metrics: a one-row data.frame, on the test rows. Regression: `r2`,
  `rmse`, and `rmse_mean` (predicting the training mean). Binary: `auc`,
  `accuracy` and `accuracy_majority` (always guessing the more frequent
  class). Multiclass: `accuracy`, `balanced_accuracy` and
  `accuracy_majority`. All have `n_train` and `n_test`.

- p_value: how often a model that predicts nothing would score as well
  on the test rows: the one-sided t test of the correlation between
  predictions and response for a regression, the Wilcoxon test behind
  the AUC for a binary response, and the binomial test of the accuracy
  against the most frequent class's share of the training rows for
  "multiclass". `NULL` for a forecast.

- importance: a data.frame of `feature`, `importance` and `p_adjusted`,
  in decreasing order of importance; the importances are shares and sum
  to 1. `p_adjusted` says how easily chance alone would make the loss
  rise (see above); it is `NA` for features dropped after cleaning, and
  not there for a forecast.

- relations: a list of the numeric columns that follow exactly from each
  other, such as a total and its parts, in all rows with values: for
  each relation its `columns`, and in `sum` whether they add up as they
  are, or only with weights. The split of the importance between them is
  arbitrary, as any of them could be left out. A total can be missed
  when many values are missing, or when one of its parts is nearly
  always 0. More than 500 numeric columns are not searched, as that
  would take as long as the model. Not there for a forecast.

- recipe: a data.frame of `column` and `action`, one row for each thing
  done to a column.

- rows_dropped: rows without a response, also those of a factor whose
  missing values are a level.

- seed, split: the seed, and "random 80/20".

- response, features, cleaning, positive, majority, class_rows,
  left_out, note, has_date: the response; the columns used; what was
  learned to clean each of them (for the model's use, on the training
  rows); the less frequent class of a binary response, the most frequent
  class, and the test rows of each class (all `NULL` for a regression);
  how many model columns were left out for their number, of how many,
  and the most the model uses (`NULL` when all stay); a note of perfect
  separation or `NULL`; and whether the data has a date column.

Code can rely on `type`, `metrics`, `importance`, `recipe` and
`rows_dropped`. The other fields, such as `cleaning`, and the wording of
the actions may change between versions. Shares are from 0 to 1. A
column's name with characters that cannot be seen, or of more than 60
characters, is given as `agent_report` prints it (see "Text from the
data" there).

## Details

The data is cleaned in this order, with every statistic learned on the
training rows only:

- Rows whose response is missing are dropped. Columns that look like
  identifiers (by the rule of id_like in `agent_report`, on all the
  rows), constant or all missing are dropped.

- A column whose values say nothing, as it is constant, near-constant or
  has rare levels only (see below), can still say something by where it
  is missing: with 1% to 99% of its values missing, a `<column>_missing`
  0/1 flag takes its place, unless another column is missing in the same
  rows.

- Dates and date-times are split into year, month and weekday, and hour
  when the column has a time part; a part with one value is left out,
  and the recipe names those kept.

- Numeric columns: one whose most common value (missing values counted
  as the median) covers 99% of the rows is dropped as near-constant.
  Missing values are replaced by the median, with a `<column>_missing`
  0/1 flag when any was missing; `log1p` is applied when the minimum is
  at least 0 and the skewness at least 1, unless the column by itself
  explains the response clearly better without it (at least 5% less is
  left unexplained); the column is then standardised.

- Character, factor and logical columns: missing values are replaced by
  the most frequent level, with a flag as above, and levels outside the
  10 most frequent, or with under 1% of the rows, are lumped into
  "Other" ("Other levels" when the column has a level "Other" of its
  own, which the recipe then says); a column with no level that large,
  or with each level in one row, is dropped ("all levels rare"), and one
  left with a single level is dropped as near-constant.

- Of two numeric columns correlating at 0.95 or more in absolute value,
  the one less correlated with the response (for a class response, the
  largest correlation with a class's 0/1 indicator) is dropped, taking
  pairs in decreasing correlation, and the recipe names the one it
  duplicates, and what became of that one when it was dropped too. Both
  stay when their difference matters, as for a gain between two prices:
  when the partial correlation of the one with the response, given the
  other, is at least 0.5. A model column (a level's dummy, a missing
  flag) whose coefficient the fit cannot estimate (aliased with others)
  is left out and the model refitted; the feature goes only when all its
  model columns do. Features dropped after cleaning are listed with an
  importance of 0.

- Columns missing in the same rows share one missing flag, named after
  the first of them.

- The model has at most 500 columns, to limit the time of the fit, and
  at most half as many as there are training rows, as with more it would
  fit their noise. Those most correlated with the response (as for
  near-duplicates) are kept; the recipe says so, and names the features
  left without any.

Data with more than `max_rows` rows is sampled (see `agent_report`,
"Sampling"), then split at random, 80% to train and 20% to test, with
the same seed. When a class has fewer than 50 rows, each class is split
so by itself, with at least one row in each part. The user's random
numbers are left as they were. Warnings that fitted probabilities are 0
or 1 are not shown: `note` says when the model sets a class of the
training rows apart completely ("perfect separation").

Small data takes a second or less. The time grows with the rows, with
the model columns and with the classes, each of which has a model of its
own: 100,000 rows took 24 seconds with 100 numeric columns and 10
classes, and 22 seconds with 300 columns and 2 classes, on one machine.
A smaller `max_rows` makes it faster.

Importance is by permutation on the test rows: each original column is
shuffled (a date's parts together), 10 times with up to 1,000 test rows
and once with more, and the loss, averaged over the shuffles, rises by
some amount: RMSE for a regression, log loss for a classification. A
column's importance is its share of the total rise, columns whose loss
fell counting as 0. A column of noise has a share too: some loss rises
by chance. So the rise in each test row's average loss (the squared
error for a regression) is tested for a mean above 0 with a one-sided t
test, adjusted over the columns (Benjamini-Hochberg).

## Forecast

With `goal = "forecast"` the response must be numeric and the data must
have a date or date-time column. If repeated times are told apart by a
column or pair of columns (the series key of `agent_report`), each
series is scored on its own, the 10 with the most rows at most (of equal
ones the first by key), and the errors are averaged weighted by held-out
points. Rows with the same time in a series are averaged. Rows with a
missing response, time or key are dropped (`rows_dropped`, with the
columns concerned in `dropped_for`). Each series is cut at the last 20%
of its distinct time points: the held-out points are forecast from the
training points alone. A series needs at least 10 held-out points, or it
is skipped and listed in the recipe; with no series left it is an error.
One without 2 full seasons of training data is scored without that
season. The season is the strongest one `agent_report`'s seasonality
finding detects in the training rows (large enough, and beyond chance,
around a straight line for each series): hour of day (steps under a
day), weekday or month. Yardsticks: `last_value` (the last training
value), `seasonal_repeat` (the last season's value at the same hour,
weekday or month; none without a season, and over the series that have
it) and the linear model, whose terms are a factor for each detected
season with 2 levels in training and, when the trend is beyond chance in
the training part (the Spearman correlation with time once the seasons
are taken out, adjusted with the tests of the seasons and of the other
series) and validation prefers it, numeric time in days. The form is
chosen on the training part alone: its last 20% validates a model with
and one without the trend (both fitted on the rest), and the lower error
wins; the recipe says which and gives the two errors. Importance is the
rise in held-out error when a term is dropped and the model refitted
(negative rises counting as 0), as shares of the chosen model's terms.
The result has `type = "forecast"`; `metrics` holds `mae_last`,
`mae_seasonal`, `mae_model`, `mae_mean`, `skill_seasonal` and
`skill_model` (one minus the error over `mae_last`), `n_train`,
`n_test`, `n_series`, `season` and `horizon` (the held-out span in
days); `model` is the list of fitted models, and `series` the held-out
times and errors of each, with the validation errors with and without
the trend (`val_trend`, `val_level`), whether the training part has a
trend beyond chance (`found_trend`), the choice (`use_trend`) and the
slope.

## See also

[agent_report](https://boxuancui.github.io/DataExplorer/reference/agent_report.md),
whose predict goal reports the baseline.

## Examples

``` r
agent_baseline(mtcars, "mpg")
#> Baseline linear regression for mpg (random 80/20, seed 1)
#> 
#> Metrics on 6 held-out rows (26 to train)
#>     r2 rmse rmse_mean
#>  0.371 2.67      3.36
#> 
#> Top features by share of permutation importance
#>  feature importance p_adjusted
#>     disp     0.4850      0.250
#>     qsec     0.3080      0.654
#>       hp     0.1560      0.776
#>      cyl     0.0504      0.776
#>     drat     0.0000      0.963
#>       wt     0.0000      0.963
#>       vs     0.0000      0.963
#>       am     0.0000      0.963
#>     gear     0.0000      0.963
#>     carb     0.0000      0.963
#> 
#> Recipe
#>             column
#>               carb
#>  (numeric columns)
#>                                                              action
#>                                                               log1p
#>  standardised: mean 0 and standard deviation 1 in the training rows
```
