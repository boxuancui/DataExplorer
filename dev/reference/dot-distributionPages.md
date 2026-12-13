# Create distribution pages

Melt continuous and date features and lay them out in pages for
distribution plots. Numbers, dates and date-times are kept on separate
pages so each page has one type of x axis.

## Usage

``` r
.distributionPages(
  data,
  by,
  binary_as_factor,
  scale_x,
  nrow,
  ncol,
  parallel,
  FUN
)
```

## Arguments

- data:

  input data.table.

- by:

  feature name to be broken down by, or `NULL`.

- binary_as_factor:

  treat binary as categorical?

- scale_x:

  scale of x axis for continuous features.

- nrow:

  number of rows per page.

- ncol:

  number of columns per page.

- parallel:

  enable parallel?

- FUN:

  function to create a ggplot object from the melted data of one page.

## Value

a list containing `plot_list` and `page_layout` for
[plotDataExplorer](http://boxuancui.github.io/DataExplorer/dev/reference/plotDataExplorer.md).
