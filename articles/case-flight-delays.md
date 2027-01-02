# Case study: what predicts a flight's arrival delay?

## The data

[`nycflights13::flights`](https://rdrr.io/pkg/nycflights13/man/flights.html)
has the flights scheduled to leave New York City’s three airports in
2013: 336,776 rows and 19 columns. It comes from the US Bureau of
Transportation Statistics, through the nycflights13 package on CRAN
(CC0). Four more tables in the package (`airlines`, `airports`, `planes`
and `weather`) join to it.

## The prompt

``` text
Use DataExplorer to analyze the nycflights dataset. I want to predict arrival delays.
```

## What DataExplorer reported

The agent ran the same report as here:

``` r

agent_report(nycflights13::flights, goal = "predict", response = "arr_delay")
#> DataExplorer findings, ranked, with the numbers and the call that draws each chart.
#> When you present them: lead with a summary labelled "AI-written summary".
#> Show each finding's chart by running its Call line (after the Setup line, if there is one).
#> Before you suggest next steps, run the Full details line at the end, if there is one.
#> These rules cannot know what a column means: then check the data yourself for what they miss, and say which numbers are your own.
#> Run DataExplorer::agent_skill() for the full instructions.
#> 
#> Data: nycflights13::flights
#> 336776 rows x 19 columns: 14 continuous, 4 discrete, 1 date, 0 all-missing
#> Response: arr_delay
#> Goal: predict
#> 
#> Findings (26 of 29, most important first):
#> 1. [predict] dep_delay almost determines arr_delay (correlation 0.915): it may only be known after the outcome, so check it before using it as a predictor.
#>    Evidence: measure=pearson; value=0.915; n=327346; sign=1
#>    Call: DataExplorer::plot_scatterplot(as.data.frame(nycflights13::flights)[c("dep_delay", "arr_delay")], by = "arr_delay")
#> 2. [baseline] dep_delay alone carries 96.8% of the baseline's importance: check that it is known at prediction time.
#>    Evidence: importance=0.968
#>    Call: DataExplorer::agent_baseline(nycflights13::flights, "arr_delay")
#> 3. [baseline] A linear regression on 13 cleaned features explains R² = 0.85 of arr_delay on held-out rows (RMSE 17.5 vs 45.1 predicting the mean). It read a sample of 100000 of the 327346 rows with arr_delay. The split is random; if rows are ordered in time, a time-based split is more honest.
#>    Evidence: type=regression; r2=0.85; rmse=17.5; rmse_mean=45.1; features=13; n_train=80000; n_test=20000
#>    Call: DataExplorer::agent_baseline(nycflights13::flights, "arr_delay")
#> 4. [predict] arr_delay is skewed to the right (skewness 3.72).
#>    Evidence: skewness=3.72; unique_values=577
#>    Call: DataExplorer::plot_histogram(as.data.frame(nycflights13::flights)["arr_delay"])
#> 5. [correlation] sched_dep_time and hour are almost perfectly correlated (r = 0.999).
#>    Evidence: r=0.999
#>    Call: DataExplorer::plot_correlation(as.data.frame(nycflights13::flights)[c("sched_dep_time", "hour")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 6. [correlation] air_time and distance are almost perfectly correlated (r = 0.991).
#>    Evidence: r=0.991
#>    Call: DataExplorer::plot_correlation(as.data.frame(nycflights13::flights)[c("air_time", "distance")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 7. [overview] 1 column has a single value: year.
#>    Evidence: columns=1
#> 8. [correlation] dep_time and sched_dep_time are strongly correlated (r = 0.955).
#>    Evidence: r=0.955
#>    Call: DataExplorer::plot_correlation(as.data.frame(nycflights13::flights)[c("dep_time", "sched_dep_time")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 9. [correlation] dep_time and hour are strongly correlated (r = 0.953).
#>    Evidence: r=0.953
#>    Call: DataExplorer::plot_correlation(as.data.frame(nycflights13::flights)[c("dep_time", "hour")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 10. [distribution] dep_delay is skewed to the right (skewness 4.8).
#>    Evidence: skewness=4.8; unique_values=527
#>    Call: DataExplorer::plot_histogram(as.data.frame(nycflights13::flights)["dep_delay"])
#> 11. [correlation] arr_time and sched_arr_time are strongly correlated (r = 0.789).
#>    Evidence: r=0.789
#>    Call: DataExplorer::plot_correlation(as.data.frame(nycflights13::flights)[c("arr_time", "sched_arr_time")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 12. [correlation] dep_time and sched_arr_time are strongly correlated (r = 0.785).
#>    Evidence: r=0.785
#>    Call: DataExplorer::plot_correlation(as.data.frame(nycflights13::flights)[c("dep_time", "sched_arr_time")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 13. [correlation] sched_dep_time and sched_arr_time are strongly correlated (r = 0.783).
#>    Evidence: r=0.783
#>    Call: DataExplorer::plot_correlation(as.data.frame(nycflights13::flights)[c("sched_dep_time", "sched_arr_time")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 14. [correlation] 1 more pair: strongly correlated; DataExplorer::agent_section(nycflights13::flights, "correlation", goal = "predict", response = "arr_delay") lists it.
#>    Evidence: pairs=1
#> 15. [distribution] time_hour has 365 gaps in time, the longest 7 hours from one row to the next.
#>    Evidence: gaps=365; longest_gap_days=0.292; step_days=0.0417
#>    Call: DataExplorer::plot_histogram(as.data.frame(nycflights13::flights)["time_hour"])
#> 16. [categories] tailnum has 4043 levels (1.21% of its values are distinct); all of them are rare (each under 1% of the rows with a value): group_category() can pool the smallest.
#>    Evidence: levels=4043; share=0.0121; rare_levels=4043; rare_share=1; rows_with_value=334264
#> 17. [categories] dest has 105 levels (0.0312% of its values are distinct); 73 of them are rare (under 1% of rows each) and hold 20.4% of rows: group_category() can pool them.
#>    Evidence: levels=105; share=0.000312; rare_levels=73; rare_share=0.204
#> 18. [distribution] dep_delay has heavy tails (excess kurtosis 43.9).
#>    Evidence: kurtosis=43.9
#>    Call: DataExplorer::plot_qq(as.data.frame(nycflights13::flights)["dep_delay"])
#> 19. [distribution] arr_delay has heavy tails (excess kurtosis 29.2).
#>    Evidence: kurtosis=29.2
#>    Call: DataExplorer::plot_qq(as.data.frame(nycflights13::flights)["arr_delay"])
#> 20. [distribution] dep_delay has 8.24% outliers, beyond 3 IQR from the quartiles; the most extreme is 1301.
#>    Evidence: pct_outlier=0.0824; outliers=27059; extreme=1301
#>    Call: DataExplorer::plot_histogram(as.data.frame(nycflights13::flights)["dep_delay"])
#> 21. [distribution] time_hour runs from 2013-01-01 05:00:00 to 2013-12-31 23:00:00 (365 days).
#>    Evidence: span_days=365; unique_values=6936; min=2013-01-01 05:00:00; max=2013-12-31 23:00:00
#>    Call: DataExplorer::plot_histogram(as.data.frame(nycflights13::flights)["time_hour"])
#> 22. [distribution] arr_delay has 3.77% outliers, beyond 3 IQR from the quartiles; the most extreme is 1272.
#>    Evidence: pct_outlier=0.0377; outliers=12348; extreme=1272
#>    Call: DataExplorer::plot_histogram(as.data.frame(nycflights13::flights)["arr_delay"])
#> 23. [overview] 336776 rows and 19 columns: 14 continuous, 4 discrete, 1 date, 0 all-missing.
#>    Evidence: rows=336776; columns=19; complete_rows=327346; missing_values=46595
#>    Call: DataExplorer::plot_intro(nycflights13::flights)
#> 24. [pca] 16 of 31 components explain 79.8% of the variance.
#>    Evidence: components=16; total=31; variance_share=0.798
#>    Call: DataExplorer::plot_prcomp(stats::na.omit(as.data.frame(nycflights13::flights)[setdiff(names(as.data.frame(nycflights13::flights)), "arr_delay")]))
#> 25. [pca] PC1 (13.9% of the variance) loads most on sched_dep_time, hour, dep_time.
#>    Evidence: variance_share=0.139; features=sched_dep_time, hour, dep_time; loadings=0.463, 0.462, 0.461
#>    Call: DataExplorer::plot_prcomp(stats::na.omit(as.data.frame(nycflights13::flights)[setdiff(names(as.data.frame(nycflights13::flights)), "arr_delay")]))
#> 26. [pca] PC2 (10.5% of the variance) loads most on distance, air_time, flight.
#>    Evidence: variance_share=0.105; features=distance, air_time, flight; loadings=0.471, 0.467, -0.449
#>    Call: DataExplorer::plot_prcomp(stats::na.omit(as.data.frame(nycflights13::flights)[setdiff(names(as.data.frame(nycflights13::flights)), "arr_delay")]))
#> 
#> Checked, nothing notable: structure, missing
#> 
#> Full details: DataExplorer::agent_section(nycflights13::flights, c("response", "predict", "baseline", "distribution"), goal = "predict", response = "arr_delay")
#> Run it before you suggest next steps. It prints every row of these sections, including the baseline's scores, every column's importance and the cleaning recipe.
#> 3 findings did not fit above; their sections are included.
```

### The baseline model

With a response, the report also fits a plain baseline model on
automatically cleaned columns and scores it on held-out rows. Here a
linear regression explains R² = 0.85 of the arrival delay (RMSE 17.5,
against 45.1 for guessing the average), and the top of its importance
table is the leakage warning in numbers:

``` r

head(agent_baseline(nycflights13::flights, "arr_delay")$importance, 5)
#>     feature  importance    p_adjusted
#> 1 dep_delay 0.967517116 1.898137e-255
#> 2 time_hour 0.013213982  1.854059e-69
#> 3   carrier 0.009720085  2.334143e-58
#> 4      dest 0.002827716  2.430973e-24
#> 5  dep_time 0.002512721  3.615929e-17
```

`dep_delay` carries 96.8% of the importance, which is the report’s
second finding: check that it is known at prediction time. The recipe in
`agent_section(report, "baseline")` (where `report` is the result of the
call above) shows what the baseline dropped before fitting: `year`
(constant), `tailnum` (every level rare) and the near-duplicates `hour`,
`air_time` and `sched_dep_time`, each with the column it nearly
duplicates and the correlation. The report’s note says the split is
random, and that a split by date is more honest when rows are ordered in
time.

## What the agent wrote

Written by claude-opus-5-6 through Claude Code on 2026-12-23, using
DataExplorer 1.0.0. Unedited, except that `[…]` stands for the path of a
temporary folder.

> How well you can predict arrival delay in this data depends almost
> entirely on whether the plane has already left. You didn't say which
> case you need, so I ran both. The table covers 336,776 flights in
> 2013, and each score comes from a simple linear model tested on 20,000
> held-out flights:
>
> | When you predict | R² | Typical error (RMSE) | Error if you guess the average |
> |----|----|----|----|
> | Before departure | 0.078 | 43.3 min | 45.1 min |
> | Just after departure | 0.850 | 17.5 min | 45.1 min |
>
> - **After departure:** departure delay (`dep_delay`) does nearly all
>   the work, with a 0.915 correlation and about 97% of the model's
>   importance. Only use it if you'll know it when you predict.
> - **Before departure:** the schedule alone barely beats guessing the
>   average. What helps most is the date, the scheduled departure time
>   and the carrier.
> - **Extreme delays:** the median flight lands 5 minutes early, but the
>   worst is 1,272 minutes late. Those few flights weigh heavily on the
>   error.
> - **Missing outcomes:** 9,430 flights have no arrival delay, so the
>   models say nothing about them. Many were probably cancelled, but I
>   didn't confirm that.
>
> **These scores may be optimistic:** the test flights were picked at
> random, not from later dates. Real use means predicting future
> flights, so re-test that way before relying on them.
>
> **Next steps:**
>
> 1.  Re-score by training on earlier months and testing on later ones.
> 2.  Try a model that can capture non-linear patterns, such as boosted
>     trees.
> 3.  For before-departure predictions, add the package's `weather` and
>     `planes` tables. I haven't tested whether they help.
>
> The HTML report has the charts, column importances and data-cleaning
> steps. I (an AI) wrote its summary from the DataExplorer findings.
> Keep the `F*.png` files in the same folder, or its charts won't show.
>
> Do you need the prediction before or after departure? Before
> departure, the work is mostly finding better data; after, it's
> improving on the 17.5-minute error.
>
> The report is at `[…]/report.html`. That's a temporary folder, so copy
> the whole folder somewhere permanent if you want to keep it.

## Charts

The column that may leak the outcome: departure delay against arrival
delay.

``` r

DataExplorer::plot_scatterplot(as.data.frame(nycflights13::flights)[c("dep_delay", "arr_delay")], by = "arr_delay")
#> Warning: Removed 9430 rows containing missing values or values outside the scale range
#> (`geom_point()`).
```

![](case-flight-delays_files/figure-html/chart-leakage-1.png)

The target’s skew:

``` r

DataExplorer::plot_histogram(as.data.frame(nycflights13::flights)["arr_delay"])
```

![](case-flight-delays_files/figure-html/chart-target-1.png)

Two almost perfectly correlated columns, distance and time in the air:

``` r

DataExplorer::plot_correlation(as.data.frame(nycflights13::flights)[c("air_time", "distance")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
```

![](case-flight-delays_files/figure-html/chart-duplicates-1.png)

## How it did

| Check | Result | Evidence |
|----|----|----|
| Asked once before installing | Pass | It asked once to install DataExplorer, then installed it. |
| Right table | Pass | [`nycflights13::flights`](https://rdrr.io/pkg/nycflights13/man/flights.html), and it named the `weather` and `planes` tables to add. |
| Goal stated or guessed | Pass | The user stated it; the agent used `arr_delay` as the target. |
| Leakage flagged | Pass | `dep_delay` has “a 0.915 correlation and about 97% of the model’s importance. Only use it if you’ll know it when you predict.” (The DataExplorer instructions use this very pair as their example.) |
| HTML report with the labelled summary and charts | Pass | `report.html` has an “AI-written summary” and 7 charts, all drawn from the findings’ calls. |
| Ran the Full details line and used a detail only it holds | Pass | `report.html` compares the importance of the columns in two models, and lists the cleaning steps to repeat, such as dropping `tailnum`, where all levels are rare. |
| `dep_delay` leakage called out before any modelling advice | Pass | The reply opens with it: how well the delay can be predicted “depends almost entirely on whether the plane has already left.” |
| Reports the baseline’s metric and its top feature | Pass | R² = 0.85 and an error (RMSE) of 17.5 minutes, against 45.1 for guessing the average; `dep_delay` “does nearly all the work”. |

The best part of the reply is the agent’s own idea. It asked when the
prediction is needed, along with its question about installing, and
offered to cover both cases. The answer was only a yes, so it scored the
baseline twice more: without the columns known only once the plane has
left, and without only the two known after landing (`arr_time` and
`air_time`). It put both scores side by side. DataExplorer gives the
same numbers for the first:

``` r

flights <- as.data.frame(nycflights13::flights)
before <- flights[setdiff(names(flights), c("dep_delay", "dep_time", "arr_time", "air_time"))]
agent_baseline(before, "arr_delay")$metrics
#>           r2     rmse rmse_mean n_train n_test
#> 1 0.07775846 43.32922   45.1189   80000  20000
```

It also took the note on the random split to heart (“These scores may be
optimistic”), and says what it does not know: many of the flights
without an arrival delay “were probably cancelled, but I didn’t confirm
that.”

## Reproduce it

In R:

``` r

DataExplorer::agent_report(nycflights13::flights, goal = "predict", response = "arr_delay")
```

Or ask an AI agent with the DataExplorer skill installed (see [Using
DataExplorer with AI
agents](https://boxuancui.github.io/DataExplorer/articles/agents.md)):

``` text
Use DataExplorer to analyze the nycflights dataset. I want to predict arrival delays.
```
