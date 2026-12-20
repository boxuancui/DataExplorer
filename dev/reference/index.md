# Package index

## Package

- [`DataExplorer`](https://boxuancui.github.io/DataExplorer/dev/reference/DataExplorer-package.md)
  [`DataExplorer-package`](https://boxuancui.github.io/DataExplorer/dev/reference/DataExplorer-package.md)
  : DataExplorer: Automate Data Exploration and Treatment

## Data Exploration

Describe a dataset, then plot its distributions, missing values,
correlations and principal components. Every plot function returns
ggplot2 objects, one per page, and takes `plotly = TRUE` for interactive
charts.

- [`introduce()`](https://boxuancui.github.io/DataExplorer/dev/reference/introduce.md)
  : Describe basic information
- [`plot_bar()`](https://boxuancui.github.io/DataExplorer/dev/reference/plot_bar.md)
  : Plot bar chart
- [`plot_boxplot()`](https://boxuancui.github.io/DataExplorer/dev/reference/plot_boxplot.md)
  : Create boxplot for continuous features
- [`plot_correlation()`](https://boxuancui.github.io/DataExplorer/dev/reference/plot_correlation.md)
  : Create correlation heatmap
- [`plot_density()`](https://boxuancui.github.io/DataExplorer/dev/reference/plot_density.md)
  : Plot density estimates
- [`plot_histogram()`](https://boxuancui.github.io/DataExplorer/dev/reference/plot_histogram.md)
  : Plot histogram
- [`plot_intro()`](https://boxuancui.github.io/DataExplorer/dev/reference/plot_intro.md)
  : Plot introduction
- [`plot_missing()`](https://boxuancui.github.io/DataExplorer/dev/reference/plot_missing.md)
  : Plot missing value profile
- [`plot_prcomp()`](https://boxuancui.github.io/DataExplorer/dev/reference/plot_prcomp.md)
  : Visualize principal component analysis
- [`plot_qq()`](https://boxuancui.github.io/DataExplorer/dev/reference/plot_qq.md)
  : Plot QQ plot
- [`plot_scatterplot()`](https://boxuancui.github.io/DataExplorer/dev/reference/plot_scatterplot.md)
  : Create scatterplot for all features
- [`plot_str()`](https://boxuancui.github.io/DataExplorer/dev/reference/plot_str.md)
  : Visualize data structure
- [`profile_missing()`](https://boxuancui.github.io/DataExplorer/dev/reference/profile_missing.md)
  : Profile missing values

## Feature Engineering

Fix what the plots reveal: fill missing values, group sparse categories,
dummify, update or drop columns. A data.table is updated by reference.

- [`drop_columns()`](https://boxuancui.github.io/DataExplorer/dev/reference/drop_columns.md)
  : Drop selected variables
- [`dummify()`](https://boxuancui.github.io/DataExplorer/dev/reference/dummify.md)
  : Dummify discrete features to binary columns
- [`group_category()`](https://boxuancui.github.io/DataExplorer/dev/reference/group_category.md)
  : Group categories for discrete features
- [`set_missing()`](https://boxuancui.github.io/DataExplorer/dev/reference/set_missing.md)
  : Set all missing values to indicated value
- [`split_columns()`](https://boxuancui.github.io/DataExplorer/dev/reference/split_columns.md)
  : Split data into discrete and continuous parts
- [`update_columns()`](https://boxuancui.github.io/DataExplorer/dev/reference/update_columns.md)
  : Update variable types or values

## Reporting

Put the whole exploration into one HTML, PDF or GitHub Markdown report,
and choose which sections it includes.

- [`configure_report()`](https://boxuancui.github.io/DataExplorer/dev/reference/configure_report.md)
  : Configure report template
- [`create_report()`](https://boxuancui.github.io/DataExplorer/dev/reference/create_report.md)
  : Create report
