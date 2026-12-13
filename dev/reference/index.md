# Package index

## Package

- [`DataExplorer`](http://boxuancui.github.io/DataExplorer/dev/reference/DataExplorer-package.md)
  [`DataExplorer-package`](http://boxuancui.github.io/DataExplorer/dev/reference/DataExplorer-package.md)
  : DataExplorer: Automate Data Exploration and Treatment

## Data Exploration

Describe a dataset, then plot its distributions, missing values,
correlations and principal components. Every plot function returns
ggplot2 objects, one per page, and takes `plotly = TRUE` for interactive
charts.

- [`introduce()`](http://boxuancui.github.io/DataExplorer/dev/reference/introduce.md)
  : Describe basic information
- [`plot_bar()`](http://boxuancui.github.io/DataExplorer/dev/reference/plot_bar.md)
  : Plot bar chart
- [`plot_boxplot()`](http://boxuancui.github.io/DataExplorer/dev/reference/plot_boxplot.md)
  : Create boxplot for continuous features
- [`plot_correlation()`](http://boxuancui.github.io/DataExplorer/dev/reference/plot_correlation.md)
  : Create correlation heatmap
- [`plot_density()`](http://boxuancui.github.io/DataExplorer/dev/reference/plot_density.md)
  : Plot density estimates
- [`plot_histogram()`](http://boxuancui.github.io/DataExplorer/dev/reference/plot_histogram.md)
  : Plot histogram
- [`plot_intro()`](http://boxuancui.github.io/DataExplorer/dev/reference/plot_intro.md)
  : Plot introduction
- [`plot_missing()`](http://boxuancui.github.io/DataExplorer/dev/reference/plot_missing.md)
  : Plot missing value profile
- [`plot_prcomp()`](http://boxuancui.github.io/DataExplorer/dev/reference/plot_prcomp.md)
  : Visualize principal component analysis
- [`plot_qq()`](http://boxuancui.github.io/DataExplorer/dev/reference/plot_qq.md)
  : Plot QQ plot
- [`plot_scatterplot()`](http://boxuancui.github.io/DataExplorer/dev/reference/plot_scatterplot.md)
  : Create scatterplot for all features
- [`plot_str()`](http://boxuancui.github.io/DataExplorer/dev/reference/plot_str.md)
  : Visualize data structure
- [`profile_missing()`](http://boxuancui.github.io/DataExplorer/dev/reference/profile_missing.md)
  : Profile missing values

## Feature Engineering

Fix what the plots reveal: fill missing values, group sparse categories,
dummify, update or drop columns. A data.table is updated by reference.

- [`drop_columns()`](http://boxuancui.github.io/DataExplorer/dev/reference/drop_columns.md)
  : Drop selected variables
- [`dummify()`](http://boxuancui.github.io/DataExplorer/dev/reference/dummify.md)
  : Dummify discrete features to binary columns
- [`group_category()`](http://boxuancui.github.io/DataExplorer/dev/reference/group_category.md)
  : Group categories for discrete features
- [`set_missing()`](http://boxuancui.github.io/DataExplorer/dev/reference/set_missing.md)
  : Set all missing values to indicated value
- [`split_columns()`](http://boxuancui.github.io/DataExplorer/dev/reference/split_columns.md)
  : Split data into discrete and continuous parts
- [`update_columns()`](http://boxuancui.github.io/DataExplorer/dev/reference/update_columns.md)
  : Update variable types or values

## Reporting

Put the whole exploration into one HTML, PDF or GitHub Markdown report,
and choose which sections it includes.

- [`configure_report()`](http://boxuancui.github.io/DataExplorer/dev/reference/configure_report.md)
  : Configure report template
- [`create_report()`](http://boxuancui.github.io/DataExplorer/dev/reference/create_report.md)
  : Create report
