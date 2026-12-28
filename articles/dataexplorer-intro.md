# Introduction to DataExplorer

This document introduces the package
[DataExplorer](https://boxuancui.github.io/DataExplorer/), and shows how
it can help you with different tasks throughout your data exploration
process.

There are 3 main goals for **DataExplorer**:

1.  [Exploratory Data Analysis
    (EDA)](https://en.wikipedia.org/wiki/Exploratory_data_analysis)
2.  [Feature
    Engineering](https://en.wikipedia.org/wiki/Feature_engineering)
3.  Data Reporting

The rest of this guide follows these goals in order.

## Data

We will be using the
[nycflights13](https://cran.r-project.org/package=nycflights13) datasets
for this document. If you have not installed the package, please do the
following:

``` r

install.packages("nycflights13")
library(nycflights13)
```

There are 5 datasets in this package:

- airlines
- airports
- flights
- planes
- weather

If you want to quickly visualize the structure of all, you may do the
following:

``` r

library(DataExplorer)
data_list <- list(airlines, airports, flights, planes, weather)
plot_str(data_list)
```

You may also try `plot_str(data_list, type = "r")` for a radial network.

------------------------------------------------------------------------

Now let’s merge all tables together into one richer dataset for later
sections.

``` r

merge_airlines <- merge(flights, airlines, by = "carrier", all.x = TRUE)
merge_planes <- merge(merge_airlines, planes, by = "tailnum", all.x = TRUE, suffixes = c("_flights", "_planes"))
merge_airports_origin <- merge(merge_planes, airports, by.x = "origin", by.y = "faa", all.x = TRUE, suffixes = c("_carrier", "_origin"))
final_data <- merge(merge_airports_origin, airports, by.x = "dest", by.y = "faa", all.x = TRUE, suffixes = c("_origin", "_dest"))
```

## Exploratory Data Analysis

Exploratory data analysis is the process to get to know your data, so
that you can generate and test your hypothesis. Visualization techniques
are usually applied.

To get introduced to your newly created dataset:

``` r

introduce(final_data)
```

|                      |            |
|:---------------------|-----------:|
| rows                 |    336,776 |
| columns              |         42 |
| discrete_columns     |         16 |
| continuous_columns   |         26 |
| all_missing_columns  |          0 |
| total_missing_values |    809,170 |
| complete_rows        |        906 |
| total_observations   | 14,144,592 |
| memory_usage         | 97,254,656 |

To visualize the table above (with some light analysis):

``` r

plot_intro(final_data)
```

![](dataexplorer-intro_files/figure-html/eda-plot-intro-1.png)

You should immediately notice a surprise:

1.  0.3% complete rows: only 0.3% of rows have no missing values at all.
2.  5.7% missing observations: yet only 5.7% of all values are missing.

Few complete rows but few missing values means the missing values are
concentrated in a few features. Let’s find them.

### Missing values

Real-world data is messy, and you can simply use `plot_missing` function
to visualize missing profile for each feature.

``` r

plot_missing(final_data)
```

![](dataexplorer-intro_files/figure-html/eda-plot-missing-1.png)

From the chart, **speed** is almost entirely missing (99.7%), so it
carries little information, and it is the culprit: without it, 79.5% of
rows are complete. Let’s drop it:

``` r

final_data <- drop_columns(final_data, "speed")
```

Note: You may store the missing data profile with
`profile_missing(final_data)` for additional analysis.

### Distributions

#### Bar Charts

To visualize frequency distributions for all discrete features:

``` r

plot_bar(final_data)
```

    ## 4 columns ignored with more than 50 categories.
    ## dest: 105 categories
    ## tailnum: 4044 categories
    ## model: 128 categories
    ## name: 102 categories

![](dataexplorer-intro_files/figure-html/eda-plot-bar-run-1.png)![](dataexplorer-intro_files/figure-html/eda-plot-bar-run-2.png)

Upon closer inspection of **manufacturer** variable, it is not hard to
identify the following duplications:

- *AIRBUS* and *AIRBUS INDUSTRIE*
- *CANADAIR* and *CANADAIR LTD*
- *MCDONNELL DOUGLAS*, *MCDONNELL DOUGLAS AIRCRAFT CO* and *MCDONNELL
  DOUGLAS CORPORATION*

Let’s clean it up and look at the **manufacturer** distribution again:

``` r

final_data[which(final_data$manufacturer == "AIRBUS INDUSTRIE"),]$manufacturer <- "AIRBUS"
final_data[which(final_data$manufacturer == "CANADAIR LTD"),]$manufacturer <- "CANADAIR"
final_data[which(final_data$manufacturer %in% c("MCDONNELL DOUGLAS AIRCRAFT CO", "MCDONNELL DOUGLAS CORPORATION")),]$manufacturer <- "MCDONNELL DOUGLAS"

plot_bar(final_data$manufacturer)
```

![](dataexplorer-intro_files/figure-html/eda-update-manufacturer-1.png)

Features **dst_origin** and **tzone_origin** take only 1 value, as the
bar charts show. So do the numeric **year_flights** and **tz_origin**,
since every flight in the data left New York in 2013. None of them can
tell flights apart, so let’s drop them:

``` r

final_data <- drop_columns(final_data, c("dst_origin", "tzone_origin", "year_flights", "tz_origin"))
```

Instead of counting rows, the bars can add up a continuous feature with
`with`. For example, to see the total **arr_delay** in each category of
every discrete feature:

``` r

plot_bar(final_data, with = "arr_delay")
```

    ## 4 columns ignored with more than 50 categories.
    ## dest: 105 categories
    ## tailnum: 4044 categories
    ## model: 128 categories
    ## name: 102 categories

![](dataexplorer-intro_files/figure-html/eda-plot-bar-with-run-1.png)

Each bar is now the total arrival delay in minutes, not the number of
flights, so a category can rank very differently than it does by count.

You may choose to break out all frequencies by a discrete variable:

``` r

plot_bar(final_data, by = "origin")
```

    ## 4 columns ignored with more than 50 categories.
    ## dest: 105 categories
    ## tailnum: 4044 categories
    ## model: 128 categories
    ## name: 102 categories

![](dataexplorer-intro_files/figure-html/eda-plot-bar-by-run-1.png)

#### Histograms & Density Estimates

To visualize distributions for all continuous and date features:

``` r

plot_histogram(final_data)
```

![](dataexplorer-intro_files/figure-html/eda-plot-histogram-1.png)![](dataexplorer-intro_files/figure-html/eda-plot-histogram-2.png)![](dataexplorer-intro_files/figure-html/eda-plot-histogram-3.png)![](dataexplorer-intro_files/figure-html/eda-plot-histogram-4.png)

Date and date-time features, such as **time_hour**, are shown on their
own page with a calendar axis. You could also observe that there are
other datetime features to be further treated, e.g., concatenating year,
month and day to form date, and/or adding hour and minute to form
datetime.

This vignette won’t go deep into those analytical tasks, but the
histograms do show one feature we should treat right away:

- Set **flight** to categorical, since that is the flight number with no
  mathematical meaning:

``` r

final_data <- update_columns(final_data, "flight", as.factor)
```

You may also view the histogram and the density estimates for all
continuous and date features broken down by another feature (discrete,
continuous or date).

``` r

plot_density(final_data, by = "origin")
```

![](dataexplorer-intro_files/figure-html/eda-plot-density-1.png)![](dataexplorer-intro_files/figure-html/eda-plot-density-2.png)![](dataexplorer-intro_files/figure-html/eda-plot-density-3.png)![](dataexplorer-intro_files/figure-html/eda-plot-density-4.png)

#### QQ Plot

Quantile-Quantile plot is a way to visualize the deviation from a
specific probability distribution. After analyzing these plots, it is
often beneficial to apply mathematical transformation (such as log) for
models like linear regression. To do so, we can use `plot_qq` function.
By default, it compares with normal distribution.

Note: The function will take a long time with many observations, so you
may choose to specify an appropriate `sampled_rows`:

``` r

qq_data <- final_data[, c("arr_delay", "air_time", "distance", "seats")]

plot_qq(qq_data, sampled_rows = 1000L)
```

![](dataexplorer-intro_files/figure-html/eda-plot-qq-1.png)

From the chart, **air_time**, **distance** and **seats** seem skewed on
both tails. Let’s apply a simple log transformation and plot them again.

``` r

log_qq_data <- update_columns(qq_data, 2:4, function(x) log(x + 1))

plot_qq(log_qq_data[, 2:4], sampled_rows = 1000L)
```

![](dataexplorer-intro_files/figure-html/eda-plot-qq-log-features-1.png)

The distribution looks better now! If necessary, you may also view the
QQ plot by another feature:

``` r

qq_data <- final_data[, c("name_origin", "arr_delay", "air_time", "distance", "seats")]

plot_qq(qq_data, by = "name_origin", sampled_rows = 1000L)
```

![](dataexplorer-intro_files/figure-html/eda-plot-qq-by-1.png)

### Correlation Analysis

To visualize the correlation heatmap, using only rows without missing
values:

``` r

plot_correlation(na.omit(final_data), maxcat = 5L)
## 10 features with more than 5 categories ignored!
## dest: 100 categories
## tailnum: 3246 categories
## carrier: 16 categories
## flight: 3773 categories
## name_carrier: 16 categories
## manufacturer: 24 categories
## model: 121 categories
## engine: 6 categories
## name: 100 categories
## tzone_dest: 7 categories
```

![](dataexplorer-intro_files/figure-html/eda-plot-correlation-1.png)

You may also choose to visualize only discrete/continuous features with:

``` r

plot_correlation(na.omit(final_data), type = "c")
plot_correlation(na.omit(final_data), type = "d")
```

### Principal Component Analysis

You could run `plot_prcomp(na.omit(final_data))` directly, but PCA works
better on a few chosen, clean features:

``` r

pca_df <- na.omit(final_data[, c("origin", "dep_delay", "arr_delay", "air_time", "year_planes", "seats")])

plot_prcomp(pca_df, variance_cap = 0.9, nrow = 2L, ncol = 2L)
```

![](dataexplorer-intro_files/figure-html/eda-plot-prcomp-1.png)![](dataexplorer-intro_files/figure-html/eda-plot-prcomp-2.png)

`variance_cap` is a ceiling: components are kept while their cumulative
variance stays within it. Here the first 4 principal components capture
roughly 84% of the total variance, and a fifth would take it to 94%,
past the 90% cap. Let’s interpret the four:

- **PC1 (~25% variance) - Flight delay severity.** The dominant loadings
  are `dep_delay` (0.60) and `arr_delay` (0.61), both pointing in the
  same direction. This is unsurprising since departure and arrival
  delays are tightly coupled. A high PC1 score indicates a severely
  delayed flight.
- **PC2 (~22% variance) - Long-haul route profile (JFK hub).**
  `origin_JFK` (0.52), `air_time` (0.47), and `seats` (0.36) all load
  positively, while `origin_LGA` (-0.30) loads negatively. This
  component separates JFK’s international and long-haul flights, which
  use larger, wide-body aircraft, from LaGuardia’s shorter domestic
  routes on smaller planes. In essence, PC2 captures the type of route
  rather than whether it was delayed.
- **PC3 (~19% variance) - LaGuardia vs. Newark contrast.** `origin_LGA`
  (0.68) and `origin_EWR` (-0.64) dominate this component. Since PC2
  already isolated the JFK effect, PC3 picks up the remaining airport
  distinction: LaGuardia vs. Newark. The secondary loading on
  `year_planes` (-0.25) suggests that fleet age varies slightly between
  the two airports.
- **PC4 (~18% variance) - Aircraft age vs. size trade-off.**
  `year_planes` (0.51) loads positively while `seats` (-0.47) and
  `air_time` (-0.38) load negatively. Newer planes in this fleet tend to
  be smaller and fly shorter routes, while older planes (lower
  `year_planes`) tend to have more seats and fly longer ones.

Together, these four components reveal that the main sources of
variation in this flight data are (1) delay behavior, (2) route length
and aircraft class, (3) departure airport identity, and (4) fleet age
composition, a clean separation of operationally distinct dimensions.

### Slicing & Dicing

Breaking every feature down by one other feature, often the one you want
to predict, is a quick way to find relationships.

#### Boxplots

Suppose you want to build a model to predict arrival delays. A boxplot
shows the distribution of every continuous feature within each range of
arrival delay:

``` r

## Reduce data size for demo purpose
arr_delay_df <- final_data[, c("arr_delay", "month", "day", "hour", "minute", "dep_delay", "distance", "year_planes", "seats")]

## Call boxplot function
plot_boxplot(arr_delay_df, by = "arr_delay")
```

![](dataexplorer-intro_files/figure-html/eda-plot-boxplot-1.png)

The clearest pattern is **dep_delay**: its median climbs from about -2
minutes in the lowest range to 229, 510, 825 and 1,132 minutes in the
next four, so a late departure is the best early sign of a late arrival.
Flights in the longer ranges also tend to leave later in the day
(**hour**).

Before reading too much into the higher boxes, check how many flights
they hold. The 5 ranges are equal in width, and arrival delay is heavily
skewed: they hold 323,807, 3,465, 45, 25 and 4 flights. A difference in
the top range, such as larger **seats**, rests on only 4 flights.

#### Dates and Date-Times

**DataExplorer** treats Date and date-time (`POSIXct`) features as time,
not as categories:

- `plot_histogram` and `plot_density` show them on their own page with a
  calendar axis, like **time_hour** above.
- A date `by` is split into 5 equal time periods, the same way
  **arr_delay** was split into 5 ranges above.
- `plot_bar` leaves them out, and so do `plot_correlation` and
  `plot_prcomp`, instead of treating each timestamp as a category.

For example, the hourly **weather** data shows the seasons when each
feature is broken down by **time_hour**:

``` r

plot_boxplot(weather[, c("time_hour", "temp", "dewp", "humid", "pressure")], by = "time_hour")
```

![](dataexplorer-intro_files/figure-html/eda-plot-boxplot-date-1.png)

#### Scatterplots

An alternative visualization is scatterplot. For example:

``` r

arr_delay_df2 <- final_data[, c("arr_delay", "dep_time", "dep_delay", "arr_time", "air_time", "distance", "year_planes", "seats")]

plot_scatterplot(arr_delay_df2, by = "arr_delay", sampled_rows = 1000L)
```

![](dataexplorer-intro_files/figure-html/eda-plot-scatterplot-1.png)

### Interactive Plots

All plotting functions in **DataExplorer** except
[`plot_str()`](https://boxuancui.github.io/DataExplorer/reference/plot_str.md),
which is always interactive, support an optional `plotly = TRUE`
argument that converts static **ggplot2** charts into interactive
[plotly](https://plotly.com/r/) widgets. This is especially useful when
you are exploring large, messy datasets where hovering, zooming, and
panning can reveal patterns that are hard to see in a static image.

To use this feature, install the **plotly** package:

``` r

install.packages("plotly")
```

**Basic usage**: Simply pass `plotly = TRUE` to the plot function:

``` r

plot_bar(final_data, plotly = TRUE)
```

This produces an interactive bar chart where you can hover over each bar
to see the exact count, zoom into a specific region, or toggle
categories on and off via the legend.

**Navigating dense histograms**: Interactive plots shine when
distributions overlap or have long tails:

``` r

plot_histogram(final_data, plotly = TRUE)
```

You can click-and-drag to zoom into a specific range, then double-click
to reset the view. This is invaluable for spotting outliers or skewed
distributions buried in noisy data.

**Correlation heatmaps**: For datasets with many features, the static
correlation heatmap can become difficult to read. The interactive
version lets you hover over individual cells to see the exact variable
pair and correlation coefficient:

``` r

plot_correlation(final_data, plotly = TRUE)
```

#### Known limitations

The `plotly = TRUE` option relies on
[`plotly::ggplotly()`](https://rdrr.io/pkg/plotly/man/ggplotly.html) to
convert **ggplot2** objects. While this works well for most chart types,
there are known limitations:

- **`geom_label` rendering**: Functions that use `geom_label` (e.g.,
  `plot_missing`, `plot_intro`, `plot_prcomp`) may render label text
  incorrectly in plotly. The labels can overlap, lose their background
  boxes, or display with unexpected formatting. This is an upstream
  limitation of `ggplotly()`’s translation of `geom_label`.
- **Empty facet panels**: Some plots that use `facet_wrap` (e.g.,
  `plot_boxplot`) may show blank panels in plotly. This is a [known
  issue](https://github.com/plotly/plotly.R/issues/2032) in the plotly R
  package.
- **`coord_flip` translation**: Charts using `coord_flip` may not render
  identically in plotly. Hover text and axis labels can be swapped.
- **Other report formats**: The `plotly` option only applies to HTML
  output. Reports in other formats, such as PDF, Word and Markdown,
  always use static **ggplot2** plots.

### Presentations

When there are more features than fit on one page, plot functions draw
several pages, and slide formats (e.g., `ioslides_presentation`,
`beamer_presentation`) put every page on the same slide. Each function
also returns its pages, so you can give every page its own slide:

```` markdown
```{r, include = FALSE}
histograms <- plot_histogram(final_data)
```

```{r, echo = FALSE, results = "asis"}
for (page in histograms) {
  cat("\n\n## Histograms\n\n")
  print(page)
}
```
````

The first chunk draws nothing (`include = FALSE`) and keeps the pages.
The second starts a new slide titled “Histograms” before each page.

## Feature Engineering

Feature engineering is the process of creating new features from
existing ones. Newly engineered features often generate valuable
insights.

For functions in this section, it is preferred to use
[data.table](https://cran.r-project.org/package=data.table) objects as
input, and they will be [updated by
reference](https://cran.r-project.org/package=data.table/vignettes/datatable-reference-semantics.html).
Otherwise, output object will be returned matching the input class.

### Replace missing values

A missing value can carry meaning. Instead of imputing it, you may set
it to a value that says what it means: a new category for discrete
features, or a known number for continuous features when you know what
the number should be.

In **DataExplorer**, this is done by `set_missing`. A number is used for
missing continuous values and a string for missing discrete values, and
`list(0L, "unknown")` sets both.

Here, plane and destination details are missing when a flight’s plane or
destination isn’t in the reference tables, so “unknown” is a fair
category. The missing numbers need more care: a missing **arr_delay** is
a cancelled or diverted flight, and setting it to 0 would record it as
on time. So let’s set only the discrete features:

``` r

## Return data.frame
final_df <- set_missing(final_data, "unknown")
## Column [tailnum]: Set 2512 missing values to unknown
## Column [type]: Set 52606 missing values to unknown
## Column [manufacturer]: Set 52606 missing values to unknown
## Column [model]: Set 52606 missing values to unknown
## Column [engine]: Set 52606 missing values to unknown
## Column [name]: Set 7602 missing values to unknown
## Column [dst_dest]: Set 7602 missing values to unknown
## Column [tzone_dest]: Set 7602 missing values to unknown
plot_missing(final_df)
```

![](dataexplorer-intro_files/figure-html/fe-set-missing-1.png)

``` r


## Update data.table by reference
# library(data.table)
# final_dt <- data.table(final_data)
# set_missing(final_dt, "unknown")
# plot_missing(final_dt)
```

### Group sparse categories

From the bar charts above, we observed a number of discrete features
with sparse categorical distributions. Sometimes, we want to group
low-frequency categories to a new bucket, or reduce the number of
categories to a reasonable range. `group_category` will do the work.

Take **manufacturer** feature for example, suppose we want to group the
long tail to another category. We could try with bottom 20% (by count)
first:

``` r

group_category(data = final_data, feature = "manufacturer", threshold = 0.2)
##   manufacturer   cnt       pct   cum_pct
## 1       AIRBUS 88193 0.2618744 0.2618744
## 2       BOEING 82912 0.2461933 0.5080677
## 3      EMBRAER 66068 0.1961779 0.7042456
## 4         <NA> 52606 0.1562047 0.8604503
```

As we can see, AIRBUS, BOEING, EMBRAER and the missing manufacturers
(`<NA>`) would be kept, and the rest grouped into OTHER. A category is
grouped only when it lies wholly in the bottom 20%. The first three
cover 70% of the flights, so `<NA>` starts inside the top 80% and is
kept, although it takes the total to 86%. If you like this threshold,
add `update = TRUE` to get the updated data back. A data.table is
updated in place; any other data frame comes back as a new object, so
assign it:

``` r

final_df <- group_category(data = final_data, feature = "manufacturer", threshold = 0.2, update = TRUE)
plot_bar(final_df$manufacturer)
```

![](dataexplorer-intro_files/figure-html/fe-group-category-count-update-1.png)

Instead of shrinking categories by frequency, you may also group the
categories by another continuous metric. For example, if you want to
bucket the carrier with bottom 20% distance traveled, you may do the
following:

``` r

group_category(data = final_data, feature = "name_carrier", threshold = 0.2, measure = "distance")
##               name_carrier      cnt        pct   cum_pct
## 1    United Air Lines Inc. 89705524 0.25614224 0.2561422
## 2     Delta Air Lines Inc. 59507317 0.16991526 0.4260575
## 3          JetBlue Airways 58384137 0.16670817 0.5927657
## 4   American Airlines Inc. 43864584 0.12524951 0.7180152
## 5 ExpressJet Airlines Inc. 30498951 0.08708572 0.8051009
```

Here the top four carriers cover 72% of the distance, so ExpressJet,
which takes the total past 80%, is kept as well. Similarly, if you like
it, add `update = TRUE` and assign the result:

``` r

final_df <- group_category(data = final_data, feature = "name_carrier", threshold = 0.2, measure = "distance", update = TRUE)
plot_bar(final_df$name_carrier)
```

![](dataexplorer-intro_files/figure-html/fe-group-category-metric-update-1.png)

### Dummify data (one hot encoding)

To transform the data into binary format (so that ML algorithms can pick
it up), `dummify` will do the job. The function preserves original data
structure, so that only eligible discrete features will be turned into
binary format.

``` r

plot_str(
  list(
    "original" = final_data,
    "dummified" = dummify(final_data, maxcat = 5L)
  )
)
```

    ## 11 features with more than 5 categories ignored!
    ## dest: 105 categories
    ## tailnum: 4044 categories
    ## carrier: 16 categories
    ## flight: 3844 categories
    ## time_hour: 6936 categories
    ## name_carrier: 16 categories
    ## manufacturer: 32 categories
    ## model: 128 categories
    ## engine: 7 categories
    ## name: 102 categories
    ## tzone_dest: 8 categories

Note the `maxcat` argument. If a discrete feature has more categories
than `maxcat`, it will not be dummified. As a result, it will be
returned untouched.

### Drop features

After viewing the feature distributions, you often want to drop features
that carry little information. For example, **dst_dest** has mostly one
value. You can use `drop_columns` to quickly drop features. The function
takes either names or column indices.

``` r

identical(
  drop_columns(final_data, c("dst_dest", "tzone_dest")),
  drop_columns(final_data, c(36, 37))
)
## [1] TRUE
```

### Update features

To quickly update many features with the same treatment, you may use
`update_columns`. A very common use case is to set features to a
different type, e.g., continuous to discrete. To quickly set all time
related features to discrete:

``` r

temporal_features <- c("month", "day", "hour", "minute", "tz_dest")
final_data <- update_columns(final_data, temporal_features, as.factor)
str(final_data[, c("month", "day", "hour", "minute", "tz_dest")])
## 'data.frame':    336776 obs. of  5 variables:
##  $ month  : Factor w/ 12 levels "1","2","3","4",..: 5 10 12 5 12 8 7 7 5 8 ...
##  $ day    : Factor w/ 31 levels "1","2","3","4",..: 14 29 19 30 7 25 12 1 15 26 ...
##  $ hour   : Factor w/ 20 levels "1","5","6","7",..: 17 17 17 17 17 17 17 17 17 17 ...
##  $ minute : Factor w/ 60 levels "0","1","2","3",..: 2 1 2 2 2 8 8 8 2 8 ...
##  $ tz_dest: Factor w/ 6 levels "-10","-9","-8",..: 4 4 4 4 4 4 4 4 4 4 ...
```

You may also use this function to transform selected features with a
customized function:

``` r

bin_seat <- function(x) cut(x, breaks = c(0L, 50L, 100L, 150L, 200L, 500L))
transformed_data <- update_columns(final_data, "seats", bin_seat)

plot_bar(transformed_data$seats)
```

![](dataexplorer-intro_files/figure-html/update-feature-transformation-1.png)

## Data Reporting

To organize all the data profiling statistics into a report, you may use
the `create_report` function. It runs most of the EDA functions and
writes an HTML file. Pass `output_format = rmarkdown::pdf_document()` or
[`rmarkdown::github_document()`](https://pkgs.rstudio.com/rmarkdown/reference/github_document.html)
for a PDF or Markdown report instead.

``` r

create_report(final_data)
```

To maximize the usage of this function, always supply a response
variable (if applicable) to automate various bivariate analyses. For
example,

``` r

create_report(final_data, y = "arr_delay")
```

You may also generate a fully interactive HTML report with
`plotly = TRUE`:

``` r

create_report(final_data, y = "arr_delay", plotly = TRUE)
```

You may also customize each section with `configure_report`. It returns
a list of settings that `create_report` passes on to each section’s
function. It takes 3 types of arguments:

1.  switches (`add_*`): turn on/off a section
2.  arguments (`*_args`): customize each section
3.  global settings (`global_*`): global theme settings

To turn off a few sections and set a global theme:

``` r

configure_report(
  add_plot_str = FALSE,
  add_plot_qq = FALSE,
  add_plot_prcomp = FALSE,
  add_plot_boxplot = FALSE,
  add_plot_scatterplot = FALSE,
  global_ggtheme = quote(theme_minimal(base_size = 14))
)
## $introduce
## list()
## 
## $plot_intro
## $plot_intro$ggtheme
## theme_minimal(base_size = 14)
## 
## $plot_intro$theme_config
## list()
## 
## 
## $plot_missing
## $plot_missing$ggtheme
## theme_minimal(base_size = 14)
## 
## $plot_missing$theme_config
## list()
## 
## 
## $plot_histogram
## $plot_histogram$ggtheme
## theme_minimal(base_size = 14)
## 
## $plot_histogram$theme_config
## list()
## 
## 
## $plot_bar
## $plot_bar$ggtheme
## theme_minimal(base_size = 14)
## 
## $plot_bar$theme_config
## list()
## 
## 
## $plot_correlation
## $plot_correlation$ggtheme
## theme_minimal(base_size = 14)
## 
## $plot_correlation$theme_config
## list()
## 
## $plot_correlation$cor_args
## $plot_correlation$cor_args$use
## [1] "pairwise.complete.obs"
```

The output can be passed directly to `config` argument in
`create_report`, e.g.,

``` r

config <- configure_report(
  add_plot_str = FALSE,
  add_plot_qq = FALSE,
  add_plot_prcomp = FALSE,
  add_plot_boxplot = FALSE,
  add_plot_scatterplot = FALSE,
  global_ggtheme = quote(theme_minimal(base_size = 14))
)
create_report(final_data, config = config)
```

To configure the report without using `configure_report` function, you
may edit the template below and pass it directly to `config` argument:

``` r

config <- list(
  "introduce" = list(),
  "plot_intro" = list(),
  "plot_str" = list(
    "type" = "diagonal",
    "fontSize" = 35,
    "width" = 1000,
    "margin" = list("left" = 350, "right" = 250)
  ),
  "plot_missing" = list(),
  "plot_histogram" = list(),
  "plot_qq" = list(sampled_rows = 1000L),
  "plot_bar" = list(),
  "plot_correlation" = list("cor_args" = list("use" = "pairwise.complete.obs")),
  "plot_prcomp" = list(),
  "plot_boxplot" = list(),
  "plot_scatterplot" = list(sampled_rows = 1000L)
)
create_report(final_data, config = config)
```
