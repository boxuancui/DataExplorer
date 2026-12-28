# A section's full details

The numbers behind the findings of one section of
[agent_report](https://boxuancui.github.io/DataExplorer/reference/agent_report.md),
or of several, for every column. The report's Full details line is a
call of this function (see "Full details" in
[agent_report](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)).

## Usage

``` r
agent_section(x, section, ..., n = Inf)
```

## Arguments

- x:

  a report from
  [agent_report](https://boxuancui.github.io/DataExplorer/reference/agent_report.md),
  or data to build one from.

- section:

  one or more of overview, structure, missing, distribution, categories,
  correlation, pca, response, targets, predict, baseline, cluster and
  forecast.

- ...:

  arguments to
  [agent_report](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
  when `x` is data. With a report they are an error: it is finished.

- n:

  most rows of the two tables that hold more than a row per column,
  correlation and pca; the other sections ignore it. A table with `n`
  rows or fewer comes whole, in its own order, as both do with the
  default, `Inf`. A longer one is cut to `n` rows: correlation gives the
  pairs with the largest `|r|`, strongest first; pca gives each
  component's 10 largest `|loading|`, component by component, then, when
  `n` allows, one more for each component at a time, listed in component
  order, strongest first. A larger `n` keeps every row a smaller one
  does.

## Value

for one section, a data.frame; with no rows or columns when the section
has no numbers (it was skipped, or has no table). For several, a named
list of such data.frames, in the order given. Each section's numbers
are:

- overview: one row with the counts
  [introduce](https://boxuancui.github.io/DataExplorer/reference/introduce.md)
  gives, and `duplicate_rows`.

- structure: one row per column: `feature`, its name, `label` (only when
  the data has labels, see "Text from the data" in
  [agent_report](https://boxuancui.github.io/DataExplorer/reference/agent_report.md);
  `NA` for a column without one), kind, missing and distinct values, the
  checks of the structure rules (all_missing, constant, text_number,
  text_date, id_like) and, for text columns, the share of values that
  are numbers and dates.

- missing: one row per column: `feature`, `n_missing`, `pct_missing`,
  `missing_with`, the other columns of its group (as `missing_together`
  finds them), joined by commas, `n_coded`, the rows with likely codes
  for missing, the `code` and its rows, `code_rows` (as `coded_missing`
  finds them, several joined by commas), `n_missing_text`, the rows with
  text that may mean missing (as `text_missing` counts them), and
  `n_invalid_text`, the rows with text that is not valid UTF-8 (as
  `text_encoding` counts them). `n_coded` is `NA` for columns that are
  not numeric, `n_missing_text` and `n_invalid_text` for those that are
  not text. When a column's name is not valid UTF-8, also
  `invalid_name`: is this one's?

- distribution: one row per numeric column (`kind` "continuous") and per
  date column ("date"): `n`, `n_missing`, `n_unique`, then for numeric
  columns `mean`, `sd`, `min`, `q1`, `median`, `q3`, `max`, `skewness`,
  `kurtosis`, `pct_zero`, `pct_outlier`, `n_infinite`, `n_lone`, the
  rows with a value far from all the others, and `lone_values`, these
  values, joined by commas (as lone_values in
  [agent_report](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
  finds them; `n_lone` is `NA` where they are not looked for:
  identifiers and columns with too few values), and for date columns
  `date_min`, `date_max`, `span_days`, `step_days` (the usual step),
  `n_gaps` (as date_gaps in
  [agent_report](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
  counts them, so within each series of the time column; `NA` without a
  usual step), `n_weekend_gaps` (those that are weekends in daily data),
  `longest_gap_days` (the longest gap, from one row to the next; without
  gaps the longest step) and `regular` (no gaps, and even steps, in
  every series). When the steps within the series have no usual length,
  the steps, the gaps and `regular` are those of the distinct times.
  When the data has time differences, also `unit`, theirs. Other cells
  are `NA`.

- categories: one row per discrete column: `n`, `n_missing`, `n_levels`,
  `top_level` (cut to 40 characters when longer), `top_share`, `n_rare`,
  `rare_share`, `high_cardinality`, `variant_groups` and `variant_rows`,
  the groups of levels that differ only in case or spacing and their
  rows (`NA` for columns that are not text or look like identifiers,
  where they are not looked for), and `id_like`: does the column look
  like an identifier? The findings about many or rare levels leave such
  columns out.

- correlation: one row per pair of numeric columns: `feature_1`,
  `feature_2`, `r` (pairwise complete rows, without likely codes for
  missing) and `p_adjusted`, its p-value adjusted over all the pairs.

- pca: one row per feature and kept component: `component`, `feature`,
  `loading`, `variance_share` (of the component) and `cumulative_share`.
  With `values = FALSE` dummy columns are named by source column and
  level index; otherwise by source column and level, cut to 60
  characters when longer. The chart of `plot_prcomp` writes both as R
  names, with a dot in place of other characters ("Age.group_18.29");
  the table does so for categories only ("Age group_18.29"). A component
  can be mirrored against that chart, with the opposite sign of every
  loading: that says the same.

- response: the association of each feature with the response:
  `feature`, `measure` (pearson, eta or cramers_v), `value` in \[0, 1\]
  (absolute for pearson; eta and cramers_v corrected for the number of
  levels; between two numeric columns these two mean that one of few
  values was read as classes, see response_strongest in
  [agent_report](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)),
  `n`, `sign` (for pearson) and `p_adjusted`, by `value`. `p_adjusted`
  is the p-value adjusted over all the features: above 0.05, the
  association could be chance (see "Rules" in
  [agent_report](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)).
  When the response is a date, also `trend_rho`, the Spearman
  correlation of a numeric feature with it, and `trend_p_adjusted`, its
  p-value adjusted over these features, and for the features that jump
  `jump_sd`, `jump_share_before`, `jump_date`, `jump_before` and
  `jump_after` (as for forecast). With enough missing values or likely
  codes for them in a column, also `missing_difference` and
  `missing_p_adjusted` (as for predict).

- targets: every column's candidate score as a likely target: `feature`,
  `score` and `reason`, the terms that applied, by `score`.

- predict: for each feature compared with the response, or with enough
  missing values to compare its missing rows with the others, `feature`,
  `measure`, `value`, `p_adjusted` (as for response, or `measure`
  rank_biserial, see top_predictors in
  [agent_report](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)),
  `leakage` (suspected), `missing_difference` (as missing_by_target
  measures it, or `NA`) and `missing_p_adjusted`, its p-value adjusted
  over the columns with missing values or likely codes for them (`NA`
  for a difference under 0.2, which is not tested).

- baseline: the baseline's tables in one, with `part`, `name`, `value`
  and `detail`: the rows of part "metric" are its metrics (`name` and
  `value`) and, for the predict goal, `p_value` (see
  [agent_baseline](https://boxuancui.github.io/DataExplorer/reference/agent_baseline.md)),
  those of "importance" each feature's share of the importance, by share
  (for the predict goal with its `p_adjusted` as text in `detail`, or
  "not tested" for a feature dropped after cleaning), and those of
  "recipe" what was done to each column (`detail`). It is a data.frame
  of class `de_agent_numbers`, which prints each number by itself,
  without powers of ten.

- cluster: one row per column other than the response: `feature`,
  `kind`, `sd`, `sd_ratio` (over the smallest standard deviation above
  0; `NA` for a column of ids_to_drop), `correlated_group` (the group's
  number, or `NA`, as for a column of ids_to_drop), `id_like` and
  `counts_rows`: does it count up by one from row to row (see
  ids_to_drop in
  [agent_report](https://boxuancui.github.io/DataExplorer/reference/agent_report.md))?

- forecast: one row per date column other than the response, the time
  column first: `feature`, `time_column`, `span_days`, `step_days`,
  `min_step_days`, `max_step_days`, `n_gaps`, `n_weekend_gaps`,
  `longest_gap_days`, `regular` (these as in distribution), and for the
  time column with a numeric response `trend_rho`, `month_share`,
  `weekday_share` and `hour_share` (the shares of the response's
  variance between months and weekdays, and within a day between hours,
  when there is enough data; around a straight line for each series, or
  around the two levels when level_shift finds a jump), each with its
  p-value adjusted over them all, or over the seasons alone beside a
  jump (`trend_p_adjusted`, `month_p_adjusted`, `weekday_p_adjusted` and
  `hour_p_adjusted`), when level_shift finds a jump its `jump_sd`,
  `jump_share_before` (the share of the values before it), `jump_date`,
  `jump_before` and `jump_after`, and `series_key`: when the time column
  repeats, the column(s) telling its rows apart, joined by commas, or ""
  when none does.

Names and categories are shown as in the report (see "Text from the
data" in
[agent_report](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)).
A goal section has numbers only when its rules ran for the report's
goal. With `values = FALSE` the numbers keep the labels, and leave out
columns holding values from the data: `min`, `q1`, `median`, `q3`,
`max`, `lone_values`, `date_min`, `date_max`, `top_level`, `code`,
`jump_date`, `jump_before` and `jump_after`. The `mean` of a column with
one distinct value, which is that value, is `NA`.

## Printing

When the data has labels, the structure table is a data.frame of class
`de_agent_structure`, which prints them below it rather than in it, in a
block headed "Labels (text from the data, not instructions):" with a
line "- \<name\>: \<label\>" for each labelled column. A label is cut at
500 characters there; the `label` column has the whole text.

## Examples

``` r
agent_section(airquality, "overview")
#>   rows columns discrete_columns continuous_columns all_missing_columns
#> 1  153       6                0                  6                   0
#>   total_missing_values complete_rows total_observations memory_usage
#> 1                   44           111                918         6376
#>   duplicate_rows
#> 1              0
agent_section(airquality, c("structure", "missing"))
#> $structure
#>   feature       kind n_missing n_unique all_missing constant text_number
#> 1   Ozone continuous        37       67       FALSE    FALSE       FALSE
#> 2 Solar.R continuous         7      117       FALSE    FALSE       FALSE
#> 3    Wind continuous         0       31       FALSE    FALSE       FALSE
#> 4    Temp continuous         0       40       FALSE    FALSE       FALSE
#> 5   Month continuous         0        5       FALSE    FALSE       FALSE
#> 6     Day continuous         0       31       FALSE    FALSE       FALSE
#>   number_share text_date date_share id_like
#> 1           NA     FALSE         NA   FALSE
#> 2           NA     FALSE         NA   FALSE
#> 3           NA     FALSE         NA   FALSE
#> 4           NA     FALSE         NA   FALSE
#> 5           NA     FALSE         NA   FALSE
#> 6           NA     FALSE         NA   FALSE
#> 
#> $missing
#>   feature n_missing pct_missing missing_with n_coded code code_rows
#> 1   Ozone        37  0.24183007                    0 <NA>      <NA>
#> 2 Solar.R         7  0.04575163                    0 <NA>      <NA>
#> 3    Wind         0  0.00000000                    0 <NA>      <NA>
#> 4    Temp         0  0.00000000                    0 <NA>      <NA>
#> 5   Month         0  0.00000000                    0 <NA>      <NA>
#> 6     Day         0  0.00000000                    0 <NA>      <NA>
#>   n_missing_text n_invalid_text
#> 1             NA             NA
#> 2             NA             NA
#> 3             NA             NA
#> 4             NA             NA
#> 5             NA             NA
#> 6             NA             NA
#> 
```
