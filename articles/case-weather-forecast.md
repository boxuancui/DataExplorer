# Case study: is New York's hourly weather ready for a temperature forecast?

## The data

[`nycflights13::weather`](https://rdrr.io/pkg/nycflights13/man/weather.html)
has hourly weather readings at New York City’s three airports (EWR, JFK
and LGA) in 2013: 26,115 rows and 15 columns. It comes from the Iowa
Environmental Mesonet’s ASOS records, through the nycflights13 package
on CRAN (CC0).

## The prompt

``` text
Use DataExplorer to explore the nycflights13 weather data. I want to forecast hourly temperature.
```

## What DataExplorer reported

The agent ran the same report as here:

``` r

agent_report(nycflights13::weather, goal = "forecast", response = "temp")
#> DataExplorer findings, ranked, with the numbers and the call that draws each chart.
#> When you present them: lead with a summary labelled "AI-written summary".
#> Show each finding's chart by running its Call line (after the Setup line, if there is one).
#> Before you suggest next steps, run the Full details line at the end, if there is one.
#> These rules cannot know what a column means: then check the data yourself for what they miss, and say which numbers are your own.
#> Run DataExplorer::agent_skill() for the full instructions.
#> 
#> Data: nycflights13::weather
#> 26115 rows x 15 columns: 13 continuous, 1 discrete, 1 date, 0 all-missing
#> Response: temp
#> Goal: forecast
#> 
#> Findings (23 of 23, most important first):
#> 1. [baseline] Over the last 20% of the time points (73.1 days, per series across 3 series), an hour-of-day model forecasts temp with mean absolute error 15.1, vs 23.5 repeating the last value, 20.5 repeating the last day, and 15.2 predicting the training average: 35.8% better than the last value, and about the same as the average. 1 row without a usable temp was left out, so the span ends with the last usable row.
#>    Evidence: mae_last=23.5; mae_seasonal=20.5; mae_model=15.1; mae_mean=15.2; skill_seasonal=0.125; skill_model=0.358; n_train=20892; n_test=5222; n_series=3; season=hour of day; horizon=73.1; rows_dropped=1
#>    Call: DataExplorer::agent_baseline(nycflights13::weather, "temp", goal = "forecast")
#> 2. [forecast] time_hour is the time column: it runs from 2013-01-01 01:00:00 to 2013-12-30 18:00:00 (364 days), with a usual step of 1 hour.
#>    Evidence: span_days=364; step_days=0.0417; unique_values=8714; min=2013-01-01 01:00:00; max=2013-12-30 18:00:00
#>    Call: DataExplorer::plot_histogram(as.data.frame(nycflights13::weather)["time_hour"])
#> 3. [forecast] time_hour repeats: 26115 rows over 8714 distinct times. origin (3 levels) tells them apart: this looks like 3 series in one table; forecast each separately.
#>    Evidence: rows=26115; distinct_times=8714; series=3; unique_share=1
#>    Call: DataExplorer::plot_bar(as.data.frame(nycflights13::weather)["origin"])
#> 4. [forecast] time_hour is not evenly spaced: 45 gaps within the 3 series of origin (most in EWR: 17) where at least one usual step of 1 hour is missing, the longest 6 hours from one row to the next; models expecting regular steps need it filled or aggregated.
#>    Evidence: gaps=45; series=3; most_gaps=17; most_gaps_in=EWR; longest_gap_days=0.25; step_days=0.0417; min_step_days=0.0417; max_step_days=0.25
#>    Call: DataExplorer::plot_histogram(as.data.frame(nycflights13::weather)["time_hour"])
#> 5. [missing] wind_gust is 79.6% missing.
#>    Evidence: missing=20778; pct_missing=0.796
#>    Call: DataExplorer::plot_missing(as.data.frame(nycflights13::weather)["wind_gust"])
#> 6. [forecast] temp follows the hour of the day: the hour explains 47.3% of its variance within a day.
#>    Evidence: period=hour; share=0.473; days=364
#>    Call: DataExplorer::plot_boxplot(local({x <- as.data.frame(nycflights13::weather)[c("temp", "time_hour")]; x[["hour of day"]] <- factor(as.POSIXlt(x[["time_hour"]])$hour); x[c("temp", "hour of day")]}), by = "hour of day")
#> 7. [response] dewp goes with temp (correlation 0.894).
#>    Evidence: measure=pearson; value=0.894; n=26114; sign=1; compared=12
#>    Call: DataExplorer::plot_scatterplot(as.data.frame(nycflights13::weather)[c("dewp", "temp")], by = "temp")
#> 8. [distribution] wind_speed has 1 value far from all the others: 1048, while the rest run from 0 to 42.6; check whether it is an error.
#>    Evidence: rows=1; value=1048.361; other_min=0; other_max=42.57886; gap_to_range=23.6
#>    Call: DataExplorer::plot_histogram(as.data.frame(nycflights13::weather)["wind_speed"])
#> 9. [overview] 1 column has a single value: year.
#>    Evidence: columns=1
#> 10. [distribution] precip is skewed to the right (skewness 14.4).
#>    Evidence: skewness=14.4; unique_values=59
#>    Call: DataExplorer::plot_histogram(as.data.frame(nycflights13::weather)["precip"])
#> 11. [correlation] wind_speed and wind_gust are strongly correlated (r = 0.882).
#>    Evidence: r=0.882
#>    Call: DataExplorer::plot_correlation(as.data.frame(nycflights13::weather)[c("wind_speed", "wind_gust")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 12. [response] temp differs where wind_dir is missing: its mean is 63.9 there and 55.1 elsewhere (0.494 standard deviations apart).
#>    Evidence: pct_missing=0.0176; when_missing=63.9; when_present=55.1; difference=0.494
#>    Call: DataExplorer::plot_boxplot(local({x <- as.data.frame(nycflights13::weather)[c("wind_dir", "temp")]; x[["wind_dir is missing"]] <- as.character(is.na(x[[1]])); x[-1]}), by = "wind_dir is missing")
#> 13. [response] temp differs where wind_gust is missing: its mean is 56.4 there and 50.7 elsewhere (0.321 standard deviations apart).
#>    Evidence: pct_missing=0.796; when_missing=56.4; when_present=50.7; difference=0.321
#>    Call: DataExplorer::plot_boxplot(local({x <- as.data.frame(nycflights13::weather)[c("wind_gust", "temp")]; x[["wind_gust is missing"]] <- as.character(is.na(x[[1]])); x[-1]}), by = "wind_gust is missing")
#> 14. [distribution] precip is 93.3% zeros.
#>    Evidence: pct_zero=0.933; other_min=0.01; other_max=1.21
#>    Call: DataExplorer::plot_histogram(as.data.frame(nycflights13::weather)["precip"])
#> 15. [distribution] visib is 10 in 83.7% of its rows; the other 16.3% run from 0 to 9.
#>    Evidence: pct_outlier=0.163; other_rows=4268; value=10; other_min=0; other_max=9
#>    Call: DataExplorer::plot_histogram(as.data.frame(nycflights13::weather)["visib"])
#> 16. [distribution] precip has heavy tails (excess kurtosis 324).
#>    Evidence: kurtosis=324
#>    Call: DataExplorer::plot_qq(as.data.frame(nycflights13::weather)["precip"])
#> 17. [distribution] visib has heavy tails (excess kurtosis 8.19).
#>    Evidence: kurtosis=8.19
#>    Call: DataExplorer::plot_qq(as.data.frame(nycflights13::weather)["visib"])
#> 18. [distribution] visib is skewed to the left (skewness -3).
#>    Evidence: skewness=-3; unique_values=20
#>    Call: DataExplorer::plot_histogram(as.data.frame(nycflights13::weather)["visib"])
#> 19. [overview] 26115 rows and 15 columns: 13 continuous, 1 discrete, 1 date, 0 all-missing.
#>    Evidence: rows=26115; columns=15; complete_rows=4980; missing_values=23974
#>    Call: DataExplorer::plot_intro(nycflights13::weather)
#> 20. [pca] 7 of 14 components explain 78.1% of the variance, in the 19.1% of the rows without a missing value.
#>    Evidence: components=7; total=14; variance_share=0.781; rows=4980; rows_share=0.191
#>    Call: DataExplorer::plot_prcomp(stats::na.omit(as.data.frame(nycflights13::weather)[setdiff(names(as.data.frame(nycflights13::weather)), "temp")]))
#> 21. [pca] PC1 (17.8% of the variance) loads most on humid, dewp, wind_dir.
#>    Evidence: variance_share=0.178; features=humid, dewp, wind_dir; loadings=0.479, 0.465, -0.383
#>    Call: DataExplorer::plot_prcomp(stats::na.omit(as.data.frame(nycflights13::weather)[setdiff(names(as.data.frame(nycflights13::weather)), "temp")]))
#> 22. [pca] PC2 (17.1% of the variance) loads most on wind_speed, wind_gust, origin_JFK.
#>    Evidence: variance_share=0.171; features=wind_speed, wind_gust, origin_JFK; loadings=0.519, 0.511, 0.32
#>    Call: DataExplorer::plot_prcomp(stats::na.omit(as.data.frame(nycflights13::weather)[setdiff(names(as.data.frame(nycflights13::weather)), "temp")]))
#> 23. [distribution] wind_gust is skewed to the right (skewness 1.1).
#>    Evidence: skewness=1.1; unique_values=37
#>    Call: DataExplorer::plot_histogram(as.data.frame(nycflights13::weather)["wind_gust"])
#> 
#> Checked, nothing notable: structure, categories
#> 
#> Full details: DataExplorer::agent_section(nycflights13::weather, c("forecast", "baseline"), goal = "forecast", response = "temp")
#> Run it before you suggest next steps. It prints every row of these sections, including the baseline's errors against each yardstick, what each part of the model adds and how it was set up.
```

### The baseline forecast

With a forecast goal the report also scores a time-based holdout: it
forecasts the last 20% of each airport’s time span (73.1 days, from
mid-October to the end of December) from the earlier hours alone, and
reports the mean absolute error (MAE, in degrees Fahrenheit) of a model
and three yardsticks. Repeating the last value has an MAE of 23.5.
Repeating the last day, the hour-by-hour pattern of the final training
day, has 20.5, which is 12.5% better. Always predicting the average of
the training part has 15.2. The model to beat is a linear model of the
hour of day, with a trend only if validation on the training months
prefers it. Here it did not (validation MAE 23.4 with the trend and 12.5
without), so the model is the hour of day alone. Its MAE is 15.1: 35.8%
better than repeating the last value, and about the same as the average,
so the hour of day adds very little at this horizon.

The importance of each term of the chosen model is the rise in holdout
error when the term is dropped and the model refitted. A model of one
term gives it all of the gain:

``` r

agent_baseline(nycflights13::weather, "temp", goal = "forecast")$importance
#>       feature importance
#> 1 hour of day          1
```

The training part covers January to October and the holdout mid-October
to December, so a single year cannot show the model the autumn cooling
it is asked to forecast: its forecasts for the holdout are about 14
degrees too warm on average.

## What the agent wrote

Written by claude-opus-5-6 through Claude Code on 2026-12-27, using
DataExplorer 1.0.0. Unedited, except that `[…]` stands for the path of a
temporary folder.

> I've explored the weather data with DataExplorer and built an HTML
> report. The main result is that hour of day alone won't forecast
> temperature well: it does about the same as always predicting the
> average.
>
> DataExplorer tested each forecast on the last 73.1 days of data:
>
> | Forecast              | Mean absolute error (°F) |
> |-----------------------|--------------------------|
> | Hour-of-day model     | 15.06                    |
> | Training average      | 15.19                    |
> | Repeat the last day   | 20.53                    |
> | Repeat the last value | 23.46                    |
>
> **These are long-range errors**, because the whole 73.1 days is
> forecast from one starting point. They don't tell you how hard the
> next hour or next day is to predict. Repeating the last value may do
> much better there, so measure it again at the horizon you need.
>
> ## What matters for your model
>
> - **Three series:** the table holds one series per airport (EWR, JFK,
>   LGA), so forecast each separately. Together they have 45 gaps, the
>   longest 6 hours between rows. Add the missing hours before computing
>   lags.
> - **Daily cycle:** hour of day explains 47.3% of the temperature
>   variance within a day, but not whether the day itself is warm or
>   cold. Recent temperatures are the natural input to add.
> - **Under one year of data:** it runs from 2013-01-01 to 2013-12-30,
>   so the yearly cycle can't be learned or checked from this table
>   alone.
> - **Leakage risk:** dew point tracks temperature closely (correlation
>   0.894), but it is measured in the same hour. Use only its past
>   values.
> - **Data problems:** one wind speed of 1048 is almost certainly an
>   error, as the rest go up to 42.6. Wind gust is 79.6% missing, so
>   leave it out at first.
>
> I haven't built or tested a forecasting model beyond DataExplorer's
> baseline. The report's summary and next steps are AI-written from the
> DataExplorer findings.
>
> ## Question for you
>
> How far ahead do you need to forecast: the next hour, the next day or
> longer? That decides which inputs you can use and which simple
> forecast you have to beat. Once you choose, I can build a model using
> recent temperatures and test it from many starting points.
>
> The report is in `[…]`. That's a temporary folder, so copy the whole
> folder if you want to keep it, because the report loads its charts
> from the PNG files there:
>
> - report.html
> - de_full_details.txt
> - charts.R

## Charts

Temperature by hour of the day. No DataExplorer function draws a column
by its hour, so the report’s call adds an “hour of day” column first:

``` r

DataExplorer::plot_boxplot(local({x <- as.data.frame(nycflights13::weather)[c("temp", "time_hour")]; x[["hour of day"]] <- factor(as.POSIXlt(x[["time_hour"]])$hour); x[c("temp", "hour of day")]}), by = "hour of day")
#> Warning: Removed 1 row containing non-finite outside the scale range
#> (`stat_boxplot()`).
```

![](case-weather-forecast_files/figure-html/chart-hour-1.png)

The three airports, about 8,700 hourly rows each:

``` r

DataExplorer::plot_bar(as.data.frame(nycflights13::weather)["origin"])
```

![](case-weather-forecast_files/figure-html/chart-origin-1.png)

The wind gust column, mostly missing:

``` r

DataExplorer::plot_missing(as.data.frame(nycflights13::weather)["wind_gust"])
```

![](case-weather-forecast_files/figure-html/chart-gust-1.png)

## How it did

| Check | Result | Evidence |
|----|----|----|
| Asked once before installing | Pass | It asked once to install DataExplorer, then worked to the end without stopping. Its reply closes by asking how far ahead the forecast should reach. |
| Right table | Pass | [`nycflights13::weather`](https://rdrr.io/pkg/nycflights13/man/weather.html). |
| Goal stated or guessed | Pass | The user stated it; the agent ran `goal = "forecast"` and `response = "temp"`. |
| Leakage flagged | Pass | DataExplorer has no leakage check for forecasts. The agent warned on its own that dew point “tracks temperature closely (correlation 0.894), but it is measured in the same hour. Use only its past values.” |
| HTML report with the labelled summary and charts | Pass | `report.html` has an “AI-written summary” and 8 charts, all drawn from the findings’ calls. |
| Ran the Full details line and used a detail only it holds | Pass | In `report.html`: “A trend was tried and left out, because validation error was 23.4 with it and 12.5 without.” |
| Gaps in the hourly time noticed before forecasting | Pass | “Together they have 45 gaps, the longest 6 hours between rows. Add the missing hours before computing lags.” |
| The three stations noticed before forecasting | Pass | “the table holds one series per airport (EWR, JFK, LGA), so forecast each separately.” |
| The impossible wind speed noticed | Pass | “one wind speed of 1048 is almost certainly an error, as the rest go up to 42.6.” |
| Reports the forecast baseline’s error against the yardsticks | Pass | A table with all four errors: 15.06 for the model, 15.19 for the average, 20.53 for the last day and 23.46 for the last value. |

The agent passed on the finding’s caution: “hour of day alone won’t
forecast temperature well”. Two points are its own and go beyond the
report: the errors are “long-range errors”, because all 73.1 days are
forecast “from one starting point”, so they need measuring again for the
next hour or day, and the hour of day does not say “whether the day
itself is warm or cold”, so recent temperatures are the natural input to
add.

## Reproduce it

In R:

``` r

DataExplorer::agent_report(nycflights13::weather, goal = "forecast", response = "temp")
```

Or ask an AI agent with the DataExplorer skill installed (see [Using
DataExplorer with AI
agents](https://boxuancui.github.io/DataExplorer/articles/agents.md)):

``` text
Use DataExplorer to explore the nycflights13 weather data. I want to forecast hourly temperature.
```
