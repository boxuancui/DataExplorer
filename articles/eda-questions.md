# Exploring data in R: common questions

Each question below is answered in its first sentence, then with one
line of R and its chart. The examples use datasets that come with R and
ggplot2, so you can paste any of them as it is. The
[introduction](https://boxuancui.github.io/DataExplorer/articles/dataexplorer-intro.md)
goes through every function in more detail.

## How do I see missing values for every column in R?

Call
[`plot_missing()`](https://boxuancui.github.io/DataExplorer/reference/plot_missing.md),
which draws the share of missing values in each column and flags the
worst ones.

``` r

plot_missing(airquality)
```

![](eda-questions_files/figure-html/missing-1.png)

## How do I get a quick overview of a data frame’s size, column types and missing values in R?

Call
[`introduce()`](https://boxuancui.github.io/DataExplorer/reference/introduce.md)
for the numbers or
[`plot_intro()`](https://boxuancui.github.io/DataExplorer/reference/plot_intro.md)
for the chart: rows, columns, how many columns are discrete or
continuous, and how many values are missing.

``` r

plot_intro(airquality)
```

![](eda-questions_files/figure-html/intro-1.png)

## How do I plot the distribution of every numeric column at once in R?

Call
[`plot_histogram()`](https://boxuancui.github.io/DataExplorer/reference/plot_histogram.md),
which draws one histogram for each numeric column;
[`plot_density()`](https://boxuancui.github.io/DataExplorer/reference/plot_density.md)
does the same with density curves.

``` r

plot_histogram(iris)
```

![](eda-questions_files/figure-html/histogram-1.png)

## How do I see how often each category occurs in every categorical column in R?

Call
[`plot_bar()`](https://boxuancui.github.io/DataExplorer/reference/plot_bar.md),
which draws a bar chart of the counts for each discrete column.

``` r

plot_bar(diamonds)
```

![](eda-questions_files/figure-html/bar-1.png)

## How do I check the correlations between all columns in R?

Call
[`plot_correlation()`](https://boxuancui.github.io/DataExplorer/reference/plot_correlation.md),
which draws a correlation heat map and includes discrete columns by
turning them into indicator columns.

``` r

plot_correlation(mtcars)
```

![](eda-questions_files/figure-html/correlation-1.png)

## How do I compare a numeric column across groups in R?

Call
[`plot_boxplot()`](https://boxuancui.github.io/DataExplorer/reference/plot_boxplot.md)
with `by` set to the grouping column, which draws one box plot per
numeric column for each group.

``` r

plot_boxplot(iris, by = "Species")
```

![](eda-questions_files/figure-html/boxplot-1.png)

## How do I plot every column against one column in R?

Call
[`plot_scatterplot()`](https://boxuancui.github.io/DataExplorer/reference/plot_scatterplot.md)
with `by` set to the column to plot against.

``` r

plot_scatterplot(mtcars[, c("mpg", "wt", "hp", "disp")], by = "mpg")
```

![](eda-questions_files/figure-html/scatterplot-1.png)

## How do I check whether my columns are normally distributed in R?

Call
[`plot_qq()`](https://boxuancui.github.io/DataExplorer/reference/plot_qq.md),
which draws a quantile-quantile plot of each numeric column against the
normal distribution; points off the line show skew or heavy tails.

``` r

plot_qq(iris)
```

![](eda-questions_files/figure-html/qq-1.png)

## How do I run a principal component analysis on a data frame and plot it in R?

Call
[`plot_prcomp()`](https://boxuancui.github.io/DataExplorer/reference/plot_prcomp.md),
which draws how much variance each principal component explains and
which columns load on the first ones.

``` r

plot_prcomp(mtcars)
```

![](eda-questions_files/figure-html/prcomp-1.png)![](eda-questions_files/figure-html/prcomp-2.png)

## How do I replace missing values in R?

Call
[`set_missing()`](https://boxuancui.github.io/DataExplorer/reference/set_missing.md)
with the value to use for each type of column, then plot again to check
that nothing is left.

``` r

plot_missing(set_missing(airquality, 0L))
#> Column [Ozone]: Set 37 missing values to 0
#> Column [Solar.R]: Set 7 missing values to 0
```

![](eda-questions_files/figure-html/set-missing-1.png)

## How do I get a ranked list of what matters in a dataset, to hand to an AI agent?

Call
[`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md),
which prints the findings as plain text, ranked, each with the numbers
behind it and the line of R that draws its chart; the [AI agents
article](https://boxuancui.github.io/DataExplorer/articles/agents.md)
explains how to use it.

``` r

agent_report(airquality)
#> DataExplorer findings, ranked, with the numbers and the call that draws each chart.
#> When you present them: lead with a summary labelled "AI-written summary".
#> Show each finding's chart by running its Call line (after the Setup line, if there is one).
#> Before you suggest next steps, run the Full details line at the end, if there is one.
#> These rules cannot know what a column means: then check the data yourself for what they miss, and say which numbers are your own.
#> Run DataExplorer::agent_skill() for the full instructions.
#> 
#> Data: airquality
#> 153 rows x 6 columns: 6 continuous, 0 discrete, 0 date, 0 all-missing
#> Response: none
#> Goal: explore (assumed)
#> 
#> Findings (7 of 7, most important first):
#> 1. [overview] 153 rows and 6 columns: 6 continuous, 0 discrete, 0 date, 0 all-missing.
#>    Evidence: rows=153; columns=6; complete_rows=111; missing_values=44
#>    Call: DataExplorer::plot_intro(airquality)
#> 2. [pca] 3 of 6 components explain 76.3% of the variance.
#>    Evidence: components=3; total=6; variance_share=0.763
#>    Call: DataExplorer::plot_prcomp(stats::na.omit(airquality))
#> 3. [pca] PC1 (41.1% of the variance) loads most on Temp, Ozone, Wind.
#>    Evidence: variance_share=0.411; features=Temp, Ozone, Wind; loadings=0.558, 0.557, -0.481
#>    Call: DataExplorer::plot_prcomp(stats::na.omit(airquality))
#> 4. [pca] PC2 (18.6% of the variance) loads most on Month, Solar.R.
#>    Evidence: variance_share=0.186; features=Month, Solar.R; loadings=0.71, -0.657
#>    Call: DataExplorer::plot_prcomp(stats::na.omit(airquality))
#> 5. [missing] Ozone is 24.2% missing.
#>    Evidence: missing=37; pct_missing=0.242
#>    Call: DataExplorer::plot_missing(as.data.frame(airquality)["Ozone"])
#> 6. [distribution] Ozone is skewed to the right (skewness 1.23).
#>    Evidence: skewness=1.23; unique_values=67
#>    Call: DataExplorer::plot_histogram(as.data.frame(airquality)["Ozone"])
#> 7. [targets] Day could be an outcome, judging only by its position and type (last column; numeric with many values).
#>    Evidence: score=0.4
#>    Call: DataExplorer::plot_histogram(as.data.frame(airquality)["Day"])
#> 
#> Checked, nothing notable: structure, correlation
#> 
#> Full details: DataExplorer::agent_section(airquality, "targets")
#> Run it before you suggest next steps. It prints every row of this section.
```

## How do I make an HTML report that profiles a dataset in R?

Call
[`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md),
which writes one HTML file with the sections above for the data frame
you give it; it draws nothing here because it writes the file instead.

``` r

create_report(airquality)
```
