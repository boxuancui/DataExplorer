# DataExplorer

**Agentic EDA.** Hand a dataset to your AI assistant and get back
prioritized findings about its quality, structure and relationships,
with concrete next steps, including a first model to beat when there is
something to predict. You don’t need to know R: the assistant installs
and runs DataExplorer in the background and explains the results in
plain language. If you do use R, one line of code gives you the full
report.

AI agents: read [For AI
agents](https://boxuancui.github.io/DataExplorer/articles/for-ai-agents.html)
first.

[![CRAN
Version](https://www.r-pkg.org/badges/version/DataExplorer)](https://cran.r-project.org/package=DataExplorer)
[![Downloads](https://cranlogs.r-pkg.org/badges/DataExplorer)](https://cran.r-project.org/package=DataExplorer)
[![Total
Downloads](https://cranlogs.r-pkg.org/badges/grand-total/DataExplorer)](https://cran.r-project.org/package=DataExplorer)
[![GitHub
Stars](https://img.shields.io/github/stars/boxuancui/DataExplorer.svg?style=social)](https://github.com/boxuancui/DataExplorer)
[![R-CMD-check](https://github.com/boxuancui/DataExplorer/actions/workflows/check-standard.yaml/badge.svg)](https://github.com/boxuancui/DataExplorer/actions/workflows/check-standard.yaml)
[![codecov](https://codecov.io/gh/boxuancui/DataExplorer/graph/badge.svg?token=w8eMGjF8Jw)](https://app.codecov.io/gh/boxuancui/DataExplorer)
[![CII Best
Practices](https://bestpractices.coreinfrastructure.org/projects/2053/badge)](https://bestpractices.coreinfrastructure.org/projects/2053)
[![Contributor
Covenant](https://img.shields.io/badge/Contributor%20Covenant-2.1-4baaaa.svg)](https://boxuancui.github.io/DataExplorer/code_of_conduct.html)

## Get started

### With an AI assistant

In [Claude Code](https://claude.com/claude-code), add the DataExplorer
plugin:

``` sh
/plugin marketplace add boxuancui/DataExplorer
/plugin install dataexplorer@dataexplorer
```

Then ask in your own words, for example: *“Explore sales.csv and tell me
what to look at first.”* Your project can be in any language. The
assistant asks once before installing R and DataExplorer, if they are
missing.

For other assistants, or to serve DataExplorer as an MCP tool, see
[Using DataExplorer with AI
agents](https://boxuancui.github.io/DataExplorer/articles/agents.html).

### In R

``` r

install.packages("DataExplorer")
DataExplorer::create_report(airquality)
```

### See it in action

Four [case
studies](https://boxuancui.github.io/DataExplorer/articles/case-studies.html)
show a real AI agent exploring well-known data: [house prices in
Ames](https://boxuancui.github.io/DataExplorer/articles/case-ames-housing.html),
[New York flight
delays](https://boxuancui.github.io/DataExplorer/articles/case-flight-delays.html),
[Palmer
penguins](https://boxuancui.github.io/DataExplorer/articles/case-penguins.html)
and [hourly
weather](https://boxuancui.github.io/DataExplorer/articles/case-weather-forecast.html).
[Common EDA
questions](https://boxuancui.github.io/DataExplorer/articles/eda-questions.html)
answers questions such as how to find missing values.

## Background

[Exploratory Data Analysis
(EDA)](https://en.wikipedia.org/wiki/Exploratory_data_analysis) is the
first, and an important, phase of data analysis and predictive modeling.
During this process, analysts take a first look at the data, form
hypotheses and decide what to do next. However, EDA can be a hassle.
DataExplorer automates most of the data handling and visualization, so
that you, or your AI assistant, can focus on studying the data and
finding insights.

## Installation

The package can be installed directly from CRAN.

``` r

install.packages("DataExplorer")
```

A stable version not yet on CRAN may be available from the `master`
branch on [GitHub](https://github.com/boxuancui/DataExplorer):

``` r

# install.packages("pak")
pak::pak("boxuancui/DataExplorer")
```

To try the latest [development
version](https://github.com/boxuancui/DataExplorer/tree/develop),
install the `develop` branch:

``` r

pak::pak("boxuancui/DataExplorer@develop")
```

## Examples

Almost everything takes one line of code. See the function reference for
details, and the [introduction
vignette](https://boxuancui.github.io/DataExplorer/articles/dataexplorer-intro.html)
for a full walk-through.

#### Report

To get a report for the
[airquality](https://stat.ethz.ch/R-manual/R-devel/library/datasets/html/airquality.html)
dataset:

``` r

library(DataExplorer)
create_report(airquality)
```

To get a report for the
[diamonds](https://ggplot2.tidyverse.org/reference/diamonds.html)
dataset with response variable **price**:

``` r

library(ggplot2)
create_report(diamonds, y = "price")
```

Reports are HTML by default. Pass
`output_format = rmarkdown::pdf_document()` or
[`rmarkdown::github_document()`](https://pkgs.rstudio.com/rmarkdown/reference/github_document.html)
for a PDF or GitHub Markdown report.

#### Individual Functions

Instead of running `create_report`, you may also run each function
individually for your analysis, e.g.,

``` r

## View basic description for airquality data
introduce(airquality)
```

|                      |       |
|:---------------------|------:|
| rows                 |   153 |
| columns              |     6 |
| discrete_columns     |     0 |
| continuous_columns   |     6 |
| all_missing_columns  |     0 |
| total_missing_values |    44 |
| complete_rows        |   111 |
| total_observations   |   918 |
| memory_usage         | 6,376 |

``` r

## Plot basic description for airquality data
plot_intro(airquality)
```

![](reference/figures/README-plot-intro-1.png)

``` r

## View missing value distribution for airquality data
plot_missing(airquality)
```

![](reference/figures/README-plot-missing-1.png)

``` r

## Left: frequency distribution of all discrete variables
plot_bar(diamonds)
## Right: total `price` in each category of all discrete variables
plot_bar(diamonds, with = "price")
```

![](reference/figures/README-plot-bar-1.png)

``` r

## View frequency distribution by a discrete variable
plot_bar(diamonds, by = "cut")
```

![](reference/figures/README-plot-bar-by-1.png)

``` r

## View histogram of all continuous variables
plot_histogram(diamonds)
```

![](reference/figures/README-plot-histogram-1.png)

``` r

## View histogram of all continuous variables by a discrete variable
plot_histogram(diamonds, by = "cut")
```

![](reference/figures/README-plot-histogram-by-1.png)

``` r

## View estimated density distribution of all continuous variables
plot_density(diamonds)
```

![](reference/figures/README-plot-density-1.png)

``` r

## View quantile-quantile plot of all continuous variables
plot_qq(diamonds)
```

![](reference/figures/README-plot-qq-1.png)

``` r

## View quantile-quantile plot of all continuous variables by feature `cut`
plot_qq(diamonds, by = "cut")
```

![](reference/figures/README-plot-qq-cut-1.png)

``` r

## View overall correlation heatmap
plot_correlation(diamonds)
```

![](reference/figures/README-plot_correlation-1.png)

``` r

## View bivariate continuous distribution based on `cut`
plot_boxplot(diamonds, by = "cut")
```

![](reference/figures/README-plot_boxplot-1.png)

``` r

## Scatterplot `price` with all other continuous features
plot_scatterplot(split_columns(diamonds)$continuous, by = "price", sampled_rows = 1000L)
```

![](reference/figures/README-plot_scatterplot-1.png)

``` r

## Visualize principal component analysis
plot_prcomp(diamonds, maxcat = 5L)
```

``` R
#> 2 features with more than 5 categories ignored!
#> color: 7 categories
#> clarity: 8 categories
```

![](reference/figures/README-plot_prcomp-1.png)![](reference/figures/README-plot_prcomp-2.png)

#### Dates

Date and date-time columns are treated as time, not as categories.
`plot_histogram` and `plot_density` show them on their own page with a
calendar axis, and a date `by` is split into 5 equal time periods. For
example, with ggplot2’s `economics` data:

``` r

## View every economic indicator over 5 periods of time
plot_boxplot(economics, by = "date")
```

![](reference/figures/README-plot-boxplot-date-1.png)

`plot_bar`, `plot_correlation` and `plot_prcomp` leave date columns out.

#### Interactive Plots

All plotting functions except
[`plot_str()`](https://boxuancui.github.io/DataExplorer/reference/plot_str.md),
which is always interactive, support `plotly = TRUE` to generate
interactive charts (requires the [plotly](https://plotly.com/r/)
package). Hover, zoom, and pan to explore your data:

``` r

plot_histogram(diamonds, plotly = TRUE)
```

You can also generate a fully interactive HTML report:

``` r

create_report(diamonds, y = "price", plotly = TRUE)
```

**Note:** The plotly conversion relies on
[`plotly::ggplotly()`](https://rdrr.io/pkg/plotly/man/ggplotly.html),
which has known limitations with `geom_label` and `facet_wrap` (some
labels or facet panels may not render correctly). See the
[vignette](https://boxuancui.github.io/DataExplorer/articles/dataexplorer-intro.html)
for details.

#### Feature Engineering

These functions make quick updates to your data. A data.table is updated
in place; any other data frame comes back as a new object, so assign the
result:

``` r

## Group bottom 20% `clarity` by frequency
diamonds2 <- group_category(diamonds, feature = "clarity", threshold = 0.2, update = TRUE)

## Group bottom 20% `clarity` by `price`
diamonds3 <- group_category(diamonds, feature = "clarity", threshold = 0.2, measure = "price", update = TRUE)

## Dummify diamonds dataset
dummify(diamonds)
dummify(diamonds, select = "cut")

## Set values for missing observations
df <- data.frame("a" = rnorm(260), "b" = rep(letters, 10))
df[sample.int(260, 50), ] <- NA
set_missing(df, list(0L, "unknown"))

## Update columns
update_columns(airquality, c("Month", "Day"), as.factor)
update_columns(airquality, 1L, function(x) x^2)

## Drop columns
drop_columns(diamonds, 8:10)
drop_columns(diamonds, "clarity")
```

#### Agent report

[`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
profiles a dataset and prints the findings as plain text for an AI
agent: ranked, each with its numbers and the DataExplorer call that
draws its chart. DataExplorer runs no language model itself.

``` sh
Rscript -e 'DataExplorer::agent_report(read.csv("data.csv"))'
```

## Articles

The [case
studies](https://boxuancui.github.io/DataExplorer/articles/case-studies.html)
and other articles are on the [package
site](https://boxuancui.github.io/DataExplorer/). Older articles about
DataExplorer are on the
[wiki](https://github.com/boxuancui/DataExplorer/wiki/Articles).
