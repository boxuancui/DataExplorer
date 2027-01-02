# Changelog

## DataExplorer 1.0.0

### Features for AI Agents

- [\#262](https://github.com/boxuancui/DataExplorer/issues/262): New
  [`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
  profiles a dataset as plain text for an AI agent: ranked findings
  about its quality, structure and relationships, each with its numbers
  and the DataExplorer call that draws its chart. `response` and `goal`
  (“predict”, “cluster” or “forecast”) add the findings that matter for
  what you want to do and put them first; without them, the report names
  the columns that could be outcomes. The text stays within 8,000
  characters however wide the data, data with more than `max_rows` rows
  (500,000 by default) is sampled with a fixed seed, and
  `values = FALSE` leaves only column names, column labels, counts,
  shares and statistics, for sensitive data.
- [\#292](https://github.com/boxuancui/DataExplorer/issues/292): New
  [`agent_section()`](https://boxuancui.github.io/DataExplorer/reference/agent_section.md)
  gives the full tables behind a report as data frames. The report ends
  with the one call that gets the tables its goal needs.
- [\#284](https://github.com/boxuancui/DataExplorer/issues/284),
  [\#290](https://github.com/boxuancui/DataExplorer/issues/290): New
  [`agent_baseline()`](https://boxuancui.github.io/DataExplorer/reference/agent_baseline.md)
  fits a simple model on automatically cleaned features and scores it on
  held-out rows, with the importance of each feature: a linear
  regression for a numeric response and logistic regressions for 2 to 10
  classes. With `goal = "forecast"` it forecasts the last 20% of the
  time points and compares the error with repeating the last value,
  repeating the last season and predicting the average.
  [`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
  includes the baseline, so an agent knows the score to beat.
- [\#295](https://github.com/boxuancui/DataExplorer/issues/295): A
  relationship is a finding only when its effect is large enough and a
  test, adjusted for everything compared, says that it is beyond chance.
  “Rules” in
  [`?agent_report`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
  lists every rule and its limits.
- [\#296](https://github.com/boxuancui/DataExplorer/issues/296),
  [\#297](https://github.com/boxuancui/DataExplorer/issues/297),
  [\#300](https://github.com/boxuancui/DataExplorer/issues/300),
  [\#325](https://github.com/boxuancui/DataExplorer/issues/325),
  [\#339](https://github.com/boxuancui/DataExplorer/issues/339):
  [`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
  looks for problems that are easy to miss: codes for missing values
  such as -999, text such as “N/A”, levels that differ only in case or
  spacing, single values far from all the others, features that may leak
  the response, relationships that reverse within groups (Simpson’s
  paradox), a jump in a series that looks like a trend, and several
  series in one table, with the gaps in time counted within each.
- [\#298](https://github.com/boxuancui/DataExplorer/issues/298):
  [`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
  shows the column labels that a dataset already carries, such as those
  of SPSS, Stata and SAS files read with the haven package.
- [\#272](https://github.com/boxuancui/DataExplorer/issues/272),
  [\#299](https://github.com/boxuancui/DataExplorer/issues/299),
  [\#333](https://github.com/boxuancui/DataExplorer/issues/333): New
  [`agent_tools()`](https://boxuancui.github.io/DataExplorer/reference/agent_tools.md)
  offers the report and its sections as read-only tools, for a chat with
  the ellmer package or, over MCP with the mcptools package, for any MCP
  client. The agent names a CSV, TSV or Parquet file; paths are confined
  to one folder, URLs are refused, and the text says when only part of a
  file could be read. ellmer, mcptools and nanoparquet are suggested,
  not required.
- [\#274](https://github.com/boxuancui/DataExplorer/issues/274),
  [\#276](https://github.com/boxuancui/DataExplorer/issues/276),
  [\#379](https://github.com/boxuancui/DataExplorer/issues/379): New
  [`agent_skill()`](https://boxuancui.github.io/DataExplorer/reference/agent_skill.md)
  prints, or saves to a folder you name, the instructions that tell an
  AI agent how to use DataExplorer from start to finish. In Claude Code,
  `/plugin marketplace add boxuancui/DataExplorer` and
  `/plugin install dataexplorer@dataexplorer` install the same
  instructions. The agent starts from the report, then checks the data
  itself for what fixed rules cannot see, such as a group in another
  unit, and says which numbers are its own.
- [\#280](https://github.com/boxuancui/DataExplorer/issues/280): The
  website has articles on using DataExplorer with AI agents and four
  case studies on well-known datasets, each with what
  [`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
  found and what a real AI agent wrote, unedited.

### Enhancements

- [\#285](https://github.com/boxuancui/DataExplorer/issues/285): The
  package is now titled “Agentic and Automated Exploratory Data
  Analysis”, and its description, README and website lead with using
  DataExplorer through an AI assistant, which needs no knowledge of R.
  The README links the case studies and the common EDA questions.
- [\#313](https://github.com/boxuancui/DataExplorer/issues/313): Columns
  with value labels, as the haven package reads them from SPSS, Stata
  and SAS files (class `haven_labelled`), no longer stop
  [`introduce()`](https://boxuancui.github.io/DataExplorer/reference/introduce.md),
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md)
  and most plots. They are read by their plain values, numbers as
  numbers and text as text, whether haven is loaded or not; SPSS’s
  user-defined missing values stay the values they are stored as. The
  data itself is not changed, and
  [`group_category()`](https://boxuancui.github.io/DataExplorer/reference/group_category.md)
  takes a labelled column as its `measure`. Columns of other vctrs
  classes that hold plain numbers or text are read in the same way.
- [\#282](https://github.com/boxuancui/DataExplorer/issues/282): The
  website is easier for search engines and AI assistants to find and
  read: every page has a description and the social card (`og:image`) is
  served over https, the home page carries `SoftwareSourceCode`
  structured data, and `llms-full.txt` holds the whole documentation in
  one file next to pkgdown’s `llms.txt`. Two new articles, “Exploring
  data in R: common questions” and “DataExplorer and other EDA tools”,
  answer what people ask when they explore data in R.
- [\#217](https://github.com/boxuancui/DataExplorer/issues/217): When a
  plot has nothing to draw (for example “No discrete features found!”
  or, in `plot_prcomp`, missing values), the error now has class
  `dataexplorer_skip`, so it can be caught by class. The messages are
  unchanged. Such errors from `plot_histogram` and `plot_density`, and
  their “Feature not found” error, now name the plot function’s call
  instead of an internal helper.
- [\#246](https://github.com/boxuancui/DataExplorer/issues/246): Reports
  now draw numeric features with at most two distinct values, such as
  0/1 flags, in the bar chart, as
  [`plot_bar()`](https://boxuancui.github.io/DataExplorer/reference/plot_bar.md)
  does. Histograms and densities already treated them as discrete, so
  they appeared in no chart. A binary or constant numeric `y` now also
  gets the “Bar Chart (by y)” section. Set `binary_as_factor = FALSE` in
  `plot_bar_args` to keep them out.
- [\#217](https://github.com/boxuancui/DataExplorer/issues/217): Reports
  no longer attach data.table, rmarkdown and knitr to the search path.
- [\#217](https://github.com/boxuancui/DataExplorer/issues/217):
  Warnings in reports now name the plot function that gave them, e.g.,
  `Warning in plot_prcomp(...)`, instead of showing its source code. The
  warning messages are unchanged.
- [\#224](https://github.com/boxuancui/DataExplorer/issues/224):
  Arguments given in
  [`configure_report()`](https://boxuancui.github.io/DataExplorer/reference/configure_report.md)’s
  `*_args` are now added to the defaults instead of replacing them,
  e.g., `plot_str_args = list(fontSize = 20)` keeps `type = "diagonal"`.
- [\#244](https://github.com/boxuancui/DataExplorer/issues/244):
  Functions that return data now give a vector back for a vector,
  treating it as one column named `data`. Before,
  [`set_missing()`](https://boxuancui.github.io/DataExplorer/reference/set_missing.md),
  [`update_columns()`](https://boxuancui.github.io/DataExplorer/reference/update_columns.md),
  [`drop_columns()`](https://boxuancui.github.io/DataExplorer/reference/drop_columns.md),
  `group_category(update = TRUE)`,
  [`split_columns()`](https://boxuancui.github.io/DataExplorer/reference/split_columns.md)
  and
  [`dummify()`](https://boxuancui.github.io/DataExplorer/reference/dummify.md)
  failed with errors like “‘list’ object cannot be coerced to type
  ‘double’” or returned deparsed text; now `set_missing(c(1, NA), 0)`
  gives `c(1, 0)`. A vector keeps its names, and a POSIXlt vector comes
  back as POSIXlt. Dropping its column gives an empty vector of its
  type, and
  [`dummify()`](https://boxuancui.github.io/DataExplorer/reference/dummify.md)
  gives a matrix with a column per category, e.g., `data_a`, and the
  names as row names. A one-dimensional array is treated as a vector.
  Summaries are tables: for a vector,
  [`introduce()`](https://boxuancui.github.io/DataExplorer/reference/introduce.md)
  gives a data.frame instead of a named numeric vector, as
  [`profile_missing()`](https://boxuancui.github.io/DataExplorer/reference/profile_missing.md)
  and
  [`group_category()`](https://boxuancui.github.io/DataExplorer/reference/group_category.md)’s
  categories do. A list is still one list column, and comes back as a
  list.
  [`profile_missing()`](https://boxuancui.github.io/DataExplorer/reference/profile_missing.md),
  [`introduce()`](https://boxuancui.github.io/DataExplorer/reference/introduce.md)
  and the plot functions no longer warn about a POSIXlt vector, or
  return a broken POSIXlt for it.
- [\#251](https://github.com/boxuancui/DataExplorer/issues/251): Clearer
  results for unusual input.
  [`group_category()`](https://boxuancui.github.io/DataExplorer/reference/group_category.md)
  stops with “Column(s) not found” when `feature` or `measure` is not a
  column, as
  [`update_columns()`](https://boxuancui.github.io/DataExplorer/reference/update_columns.md)
  does; before, `update = TRUE` silently added a column of that name.
  `NULL` data stops with “`data` is NULL: there is nothing to explore.”
  in every function taking `data`, instead of “Can’t assign 1 names to a
  0-column data.table” (and, for
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md),
  rendering first and failing with “non-numeric argument to binary
  operator”; for
  [`plot_str()`](https://boxuancui.github.io/DataExplorer/reference/plot_str.md),
  returning an empty list). A one-dimensional `table` is read as a
  two-dimensional one already was, one row per cell with a count column
  `N`, and results are data.tables; before, `introduce(table(x))`
  returned a `table`. A `by` (or `with`, in `plot_bar`) must be one
  column name, else every plot function taking one stops first: “`by` is
  not a column: misspelt” for a name that is no column, “`by` must be
  one column name.” for anything else (`NA`, `TRUE`, several names, a
  list); a factor naming a column is accepted, and so is a column
  position (a whole number from 1 to the number of columns), which now
  works in every function taking `by` or `with`; before, only
  `plot_histogram`, `plot_density`, `plot_qq` and `plot_boxplot` took
  one, and `plot_bar` and `plot_scatterplot` failed obscurely. A
  position is now the same as the column’s name; before, those four
  functions also plotted the `by` column as a feature of its own. A
  position outside that range gives “`by` is not a column: 9”. This
  replaces `plot_bar`’s “x is not found as a discrete feature!” for a
  missing column, `plot_histogram`’s and `plot_density`’s “Feature not
  found” and the `plot_boxplot` and `plot_qq` messages, and the check
  now comes before any “No Continuous Features!”-style skip; before,
  `plot_scatterplot` printed its “columns ignored” note first and failed
  in `melt`. (`plot_bar` still says “x is not found as a discrete
  feature!” for a column that is not discrete.) A constant numeric `by`
  is labelled with three significant digits like other groups, e.g.,
  `[2.12,2.12]` instead of `[2.123457,2.123457]`. A plot function with
  no features left to lay out in pages gives a `dataexplorer_skip`
  error, “No features left to plot.”, instead of “Internal error”.
  [`set_missing()`](https://boxuancui.github.io/DataExplorer/reference/set_missing.md)
  still adds a level to a factor filled with a character value, now
  documented and reported: “Set 1 missing values to z (added as a new
  level)”.
- [\#237](https://github.com/boxuancui/DataExplorer/issues/237):
  [`plot_missing()`](https://boxuancui.github.io/DataExplorer/reference/plot_missing.md)
  accepts a vector, as
  [`profile_missing()`](https://boxuancui.github.io/DataExplorer/reference/profile_missing.md)
  and
  [`plot_intro()`](https://boxuancui.github.io/DataExplorer/reference/plot_intro.md)
  do, and plots it as one feature named `data`, instead of failing with
  “Column `feature` not found in `.data`”.
  [`profile_missing()`](https://boxuancui.github.io/DataExplorer/reference/profile_missing.md)
  on a vector now returns the same data frame as for
  `data.frame(data = <vector>)`, instead of a bare numeric object.

### Bug Fixes

- [\#353](https://github.com/boxuancui/DataExplorer/issues/353):
  `create_report(plotly = TRUE)` writes PDF, Word and Markdown reports,
  with static charts, instead of stopping. `plotly = FALSE` in the
  arguments of one plot, e.g., `plot_bar_args`, keeps that chart static.
  GitHub Markdown reports no longer have the “Data Structure” section,
  whose diagram GitHub does not show.
- [\#353](https://github.com/boxuancui/DataExplorer/issues/353):
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md)
  uses `by` in `plot_histogram_args` and `plot_density_args`, which it
  ignored, and no longer stops for some data with `by` in
  `plot_bar_args`. Each of these plots gets a section “(by …)” beside
  the plain one, as QQ plots already did, so such reports are longer. A
  `by` for bars that is not a discrete or date feature gives the reason
  in its section, instead of stopping the report.
- [\#353](https://github.com/boxuancui/DataExplorer/issues/353):
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md)
  accepts a `report_title` with double quotes, backslashes or line
  breaks (shown as spaces). Remove escapes you added for this, e.g.,
  `\\"`: they would now be shown.
- [\#353](https://github.com/boxuancui/DataExplorer/issues/353):
  [`drop_columns()`](https://boxuancui.github.io/DataExplorer/reference/drop_columns.md)
  stops, and says to run
  [`data.table::setDT()`](https://rdrr.io/pkg/data.table/man/setDT.html)
  first, for a data.table that cannot lose columns in place, such as one
  read with [`readRDS()`](https://rdrr.io/r/base/readRDS.html) or
  [`load()`](https://rdrr.io/r/base/load.html). Before, the columns
  stayed in it and nothing said so.
- [\#353](https://github.com/boxuancui/DataExplorer/issues/353):
  Functions that return data give a plain tibble for a grouped one.
  Before, printing the result failed with “The `groups` attribute must
  be a data frame”.
- [\#353](https://github.com/boxuancui/DataExplorer/issues/353):
  [`plot_bar()`](https://boxuancui.github.io/DataExplorer/reference/plot_bar.md)
  with `by` orders bars by their total count (or total of `with`), for
  every `by_position`. Before, it used the mean over the groups present,
  so the order changes when a category is missing from some groups.
- [\#353](https://github.com/boxuancui/DataExplorer/issues/353):
  [`plot_bar()`](https://boxuancui.github.io/DataExplorer/reference/plot_bar.md)
  shows categories that contain “\_\_\_” in full, and reads numbers in a
  factor or text given as `with` where `options(OutDec = ",")` is set,
  which it left out of the sums.
- [\#353](https://github.com/boxuancui/DataExplorer/issues/353):
  [`plot_density()`](https://boxuancui.github.io/DataExplorer/reference/plot_density.md)
  leaves the panel of a date empty when no group has two values, instead
  of failing.
  [`plot_boxplot()`](https://boxuancui.github.io/DataExplorer/reference/plot_boxplot.md)
  and
  [`plot_qq()`](https://boxuancui.github.io/DataExplorer/reference/plot_qq.md)
  draw one group for a numeric or date `by` without any value, instead
  of failing.
- [\#353](https://github.com/boxuancui/DataExplorer/issues/353):
  Arguments given for a layer replace the plot’s own, instead of being
  ignored or failing with “matched by multiple actual arguments”, e.g.,
  `alpha` and `position` in
  [`plot_histogram()`](https://boxuancui.github.io/DataExplorer/reference/plot_histogram.md)’s
  `geom_histogram_args` with `by`, and `show.legend` in the
  `geom_label_args` of
  [`plot_missing()`](https://boxuancui.github.io/DataExplorer/reference/plot_missing.md)
  and
  [`plot_intro()`](https://boxuancui.github.io/DataExplorer/reference/plot_intro.md).
- [\#353](https://github.com/boxuancui/DataExplorer/issues/353),
  [\#357](https://github.com/boxuancui/DataExplorer/issues/357): Less
  common data no longer stops plots and reports: numbers beyond 1e307
  (left out of histograms and densities with a warning), complex and raw
  columns (read as text), and an all-missing text column in
  [`plot_correlation()`](https://boxuancui.github.io/DataExplorer/reference/plot_correlation.md).
  An array of more than two dimensions stops with a clear message.
- [\#352 PR](https://github.com/boxuancui/DataExplorer/pull/352):
  [`dummify()`](https://boxuancui.github.io/DataExplorer/reference/dummify.md)
  gives every category its own column. Categories that differ only in
  characters that column names cannot hold, such as `"A+"` and `"A-"`,
  or a missing value and the text `"NA"`, shared one column, so they
  could not be told apart, also in
  [`plot_correlation()`](https://boxuancui.github.io/DataExplorer/reference/plot_correlation.md)
  and
  [`plot_prcomp()`](https://boxuancui.github.io/DataExplorer/reference/plot_prcomp.md).
  The later ones in sorted order now get a suffix, e.g., `grade_A.` and
  `grade_A..1`. The names depend on the categories present, so dummify
  training data and new data together.
- [\#321](https://github.com/boxuancui/DataExplorer/issues/321):
  [`introduce()`](https://boxuancui.github.io/DataExplorer/reference/introduce.md)
  gives the number of observations when it passes 2,147,483,647; before,
  it was `NA`, with a warning.
- [\#307](https://github.com/boxuancui/DataExplorer/issues/307): Text
  that is not valid UTF-8 no longer stops
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md),
  nor plots when it is in a column’s name. A CSV file saved in Latin-1
  or Windows-1252 and read without naming its encoding holds such text.
  Reports and plots now show it in a readable form (bytes are taken for
  Windows-1252, and one that has no character there is written as
  “\<81\>”), without changing the data, and `by`, `with`, `y` and
  `select` take such a name as it is in the data or as it is shown. Two
  texts that become equal are one level.
- [\#307](https://github.com/boxuancui/DataExplorer/issues/307): Very
  large and very small numbers.
  [`plot_correlation()`](https://boxuancui.github.io/DataExplorer/reference/plot_correlation.md)
  computes correlations of values from about 1e153 on, or under about
  1e-160, which came out as 0 or missing. Principal component analysis
  is skipped, with the reason naming the columns, for values whose
  variance is infinite or too small to compute;
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md)
  and
  [`plot_prcomp()`](https://boxuancui.github.io/DataExplorer/reference/plot_prcomp.md)
  took a column of values from about 1e155 on for zeros without a word.
- [\#307](https://github.com/boxuancui/DataExplorer/issues/307):
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md)
  no longer stops when `with` is given by position in `plot_bar_args`
  and is the only discrete column; headings name a `with` or `by` given
  by position.
- [\#329](https://github.com/boxuancui/DataExplorer/issues/329):
  Interactive charts (`plotly = TRUE`) no longer give the warning “No
  method asJSON S3 class: formula”, which every plotly chart gives since
  jsonlite 2.1.0.
- [\#304](https://github.com/boxuancui/DataExplorer/issues/304): Plots
  no longer depend on what a column is called. With a `by` named
  `variable` or `value`,
  [`plot_scatterplot()`](https://boxuancui.github.io/DataExplorer/reference/plot_scatterplot.md)
  drew the wrong data, and
  [`plot_bar()`](https://boxuancui.github.io/DataExplorer/reference/plot_bar.md)
  stopped (`variable`) or drew the wrong data (`value`), as it did for a
  `by` named `frequency` or `facet_value`; both drew wrong data for a
  `by` named `PANEL`, which ggplot2 keeps for itself. Also fixed: a
  feature named `by_f` or `group` broken down `by` another, a feature
  named `measure` with `plot_bar(with = )` or `feature_names` in any bar
  chart, a discrete feature named `x` or `discrete_id` in
  [`dummify()`](https://boxuancui.github.io/DataExplorer/reference/dummify.md)
  (and so in
  [`plot_correlation()`](https://boxuancui.github.io/DataExplorer/reference/plot_correlation.md)
  and
  [`plot_prcomp()`](https://boxuancui.github.io/DataExplorer/reference/plot_prcomp.md)),
  a column named `data` or `sampled_rows` with `sampled_rows`, and
  columns named `feature`, `measure`, `category_name`, `exclude`, `cnt`,
  `pct` or `cum_pct` in
  [`group_category()`](https://boxuancui.github.io/DataExplorer/reference/group_category.md),
  whose counts are renamed when the feature has one of the last three
  names. `plot_bar(with = )` with nothing left to draw now says so
  instead of stopping with an internal error. When `by` is named
  `variable` or `value`, that name in a `geom_*_args` aesthetic refers
  to your column, and the plot data holds the reshaped column of that
  name as `variable.1` or `value.1`; a `by` named `PANEL` is held there
  as `PANEL.1`.
- [\#294](https://github.com/boxuancui/DataExplorer/issues/294):
  Infinite values no longer stop a report. Principal component analysis
  is skipped for them, with the reason naming the columns (“Infinite
  values in a, b. Replace them with NA to include them.”):
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md)
  shows it where the analysis would be, and
  [`plot_prcomp()`](https://boxuancui.github.io/DataExplorer/reference/plot_prcomp.md)
  stops with it instead of suggesting
  [`na.omit()`](https://rdrr.io/r/stats/na.fail.html), which does not
  remove them. Plots broken down `by` a numeric or date feature with
  fewer than two distinct finite values now group it by value instead of
  failing, as does
  [`plot_bar()`](https://boxuancui.github.io/DataExplorer/reference/plot_bar.md)
  for a two-valued numeric `by` holding an infinite value.
  [`plot_qq()`](https://boxuancui.github.io/DataExplorer/reference/plot_qq.md)
  leaves a page whose features have no finite value empty instead of
  failing.
  [`group_category()`](https://boxuancui.github.io/DataExplorer/reference/group_category.md)
  now stops on a `measure` with infinite values (“Infinite values in m.
  Replace them with NA to use it as the measure.”), leaving the data as
  it was; before, it returned no categories, or with `update = TRUE`
  turned every category into “OTHER”.
- [\#235](https://github.com/boxuancui/DataExplorer/issues/235):
  `plot_scatterplot(by = "x")` now plots every feature on its page.
  Before, a column named `x` was mistaken for the page’s feature
  indices, so pages showed the wrong features or failed to draw.
- [\#223](https://github.com/boxuancui/DataExplorer/issues/223):
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md)
  no longer fails when `by` or `with` is configured without `y`, when a
  numeric `y`’s only other numeric features have two values (which plots
  treat as discrete), when a categorical `y` has more than `maxcat`
  categories, or when every discrete feature (other than `y` or `with`)
  has more than `maxcat` categories. Sections now apply under the same
  rules the plot functions use; a correlation or principal component
  analysis with nothing to analyse says why it is skipped. Nor does it
  fail with “‘from’ must be a finite number” when `y` (or a
  scatterplot’s configured `by`) is a date without any value: as
  sections broken down by a number or date without values already were,
  the scatterplot against it is left out.
- [\#223](https://github.com/boxuancui/DataExplorer/issues/223):
  [`plot_bar()`](https://boxuancui.github.io/DataExplorer/reference/plot_bar.md)
  keeps the `by` feature whatever its number of categories, instead of
  failing with “is not found as a discrete feature!” when it has more
  than `maxcat`.
- [\#224](https://github.com/boxuancui/DataExplorer/issues/224):
  [`configure_report()`](https://boxuancui.github.io/DataExplorer/reference/configure_report.md)
  works when called as
  [`DataExplorer::configure_report()`](https://boxuancui.github.io/DataExplorer/reference/configure_report.md)
  and with variables as arguments, e.g., from inside a function.
- [\#225](https://github.com/boxuancui/DataExplorer/issues/225):
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md)
  returns the report’s path (invisibly) and opens it in a browser only
  in interactive sessions, so it no longer fails where there is no
  browser.
- [\#221](https://github.com/boxuancui/DataExplorer/issues/221):
  [`group_category()`](https://boxuancui.github.io/DataExplorer/reference/group_category.md)
  no longer groups the dominant category: a category is grouped only
  when it lies wholly in the bottom `threshold` share, e.g., with counts
  of 85, 10 and 5 and `threshold = 0.2`, only the last two are grouped.
  With `update = FALSE` it no longer converts the feature of a
  data.table argument to character, and a missing value in `measure` no
  longer returns zero rows.
- [\#228](https://github.com/boxuancui/DataExplorer/issues/228):
  [`set_missing()`](https://boxuancui.github.io/DataExplorer/reference/set_missing.md)
  no longer reports filling Date and all-missing logical columns with a
  character value it did not set, and no longer truncates a fractional
  value into an integer or `integer64` column (0.5 became 0). Integer
  columns accept only whole numbers, and the messages count only the
  values actually set. A logical value no longer fills text columns, and
  a character value fills a list column only when it holds nothing but
  text. One message names the columns left missing for these reasons,
  e.g., “Not filled, since integer columns cannot hold 0.5: Ozone (37
  missing).” A missing `value` fills nothing, and the message says so. A
  character value no longer tries to fill date-time, difftime and
  complex columns, which used to give a “Coercing ‘character’ RHS to …”
  warning.
- [\#231](https://github.com/boxuancui/DataExplorer/issues/231):
  [`update_columns()`](https://boxuancui.github.io/DataExplorer/reference/update_columns.md)
  stops with “Column(s) not found: nope” for names that are not columns,
  instead of silently adding an all-missing column. The same goes for
  numeric positions outside the columns, e.g., “Column(s) not found: 5”.
- [\#219](https://github.com/boxuancui/DataExplorer/issues/219): Plots
  and reports no longer corrupt numeric columns when the data has an
  `integer64` column (as
  [`data.table::fread()`](https://rdrr.io/pkg/data.table/man/fread.html)
  reads large integers). Other numeric columns were reinterpreted bit by
  bit, so `plot_histogram` showed values like 4.6e18 and
  `plot_correlation` gave `NA`. The plot functions now read `integer64`
  columns as double (with the bit64 package); functions that return
  data, such as `split_columns` and `dummify`, keep them as they are.
  [`introduce()`](https://boxuancui.github.io/DataExplorer/reference/introduce.md),
  [`plot_intro()`](https://boxuancui.github.io/DataExplorer/reference/plot_intro.md),
  [`profile_missing()`](https://boxuancui.github.io/DataExplorer/reference/profile_missing.md)
  and
  [`plot_missing()`](https://boxuancui.github.io/DataExplorer/reference/plot_missing.md)
  now count missing `integer64` values: complete rows counted them as
  present, and when bit64 was not loaded (e.g., data read with
  [`readRDS()`](https://rdrr.io/r/base/readRDS.html)) no missing value
  was counted at all.
- [\#227](https://github.com/boxuancui/DataExplorer/issues/227):
  [`introduce()`](https://boxuancui.github.io/DataExplorer/reference/introduce.md),
  [`plot_intro()`](https://boxuancui.github.io/DataExplorer/reference/plot_intro.md)
  and
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md)
  no longer fail on list columns, such as nested tibbles. List columns
  count as discrete features, and
  [`plot_bar()`](https://boxuancui.github.io/DataExplorer/reference/plot_bar.md)
  counts their values. A matrix is now accepted as data, and functions
  that return data give a data.table for it, instead of failing with
  “invalid to set the class to matrix”. Duplicated column names now stop
  every function that takes a data frame with “Column names must be
  unique: a”, naming each duplicated name, instead of failing in
  [`profile_missing()`](https://boxuancui.github.io/DataExplorer/reference/profile_missing.md)
  or silently using only one of the columns. The exceptions are
  [`plot_str()`](https://boxuancui.github.io/DataExplorer/reference/plot_str.md),
  which accepts nested lists and keeps repeated names apart on purpose,
  and
  [`drop_columns()`](https://boxuancui.github.io/DataExplorer/reference/drop_columns.md),
  [`update_columns()`](https://boxuancui.github.io/DataExplorer/reference/update_columns.md)
  and
  [`set_missing()`](https://boxuancui.github.io/DataExplorer/reference/set_missing.md),
  which work by position or in place and so can repair such data, e.g.,
  `drop_columns(data, 2L)`.
- [\#222](https://github.com/boxuancui/DataExplorer/issues/222): Column
  names that [`make.names()`](https://rdrr.io/r/base/make.names.html)
  would change, such as `"a b"`, `"c-d"` or `"1x"`, now work as `by`,
  `with`, `select` and `y` in the plot functions,
  [`dummify()`](https://boxuancui.github.io/DataExplorer/reference/dummify.md)
  and
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md),
  and plots label features with their original names. Before,
  `plot_bar(by = "c-d")` failed with “c-d is not found as a discrete
  feature!”, `plot_boxplot(by = "a b")` plotted `a.b` against itself,
  and `dummify(select = "my g")` failed. The form that
  [`make.names()`](https://rdrr.io/r/base/make.names.html) gives, such
  as `my.g`, still works when it fits one column only.
  [`dummify()`](https://boxuancui.github.io/DataExplorer/reference/dummify.md)
  now keeps the original names of the columns it does not dummify;
  [`split_columns()`](https://boxuancui.github.io/DataExplorer/reference/split_columns.md)
  still passes names through
  [`make.names()`](https://rdrr.io/r/base/make.names.html).
- [\#229](https://github.com/boxuancui/DataExplorer/issues/229): In
  [`plot_missing()`](https://boxuancui.github.io/DataExplorer/reference/plot_missing.md),
  features whose missing share is above the largest `group` bound now
  get the last band, instead of an `NA` band, e.g., 75% missing is “Bad”
  with `group = list(Good = 0.05, Bad = 0.5)`.
- [\#230](https://github.com/boxuancui/DataExplorer/issues/230):
  [`plot_str()`](https://boxuancui.github.io/DataExplorer/reference/plot_str.md)
  keeps names containing a colon, a dollar sign or spaces, at any level:
  columns named `a:b`, `a$b` and `a b` are shown as `a:b (int)`,
  `a$b (int)` and `a b (int)`, instead of `a (b)`, `a (NA)` and
  `ab (int)`. Repeated names are made unique with a suffix, e.g., `a b`
  and `a b.1` (a repeated S4 slot `@c` is now `@c.1` instead of `X.c`),
  and colons or dollar signs in values, such as the factor level
  `"p:q"`, no longer cut the type short.
- [\#220](https://github.com/boxuancui/DataExplorer/issues/220):
  [`plot_scatterplot()`](https://boxuancui.github.io/DataExplorer/reference/plot_scatterplot.md)
  plots only continuous features against `by`. Before, a single
  non-numeric column turned every value into text, so every panel had a
  discrete axis with one tick per value, sorted alphabetically (as in
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md)
  with `y` on mixed data). Other features are ignored with a message in
  the style of
  [`plot_bar()`](https://boxuancui.github.io/DataExplorer/reference/plot_bar.md),
  e.g., “1 columns ignored as not continuous.” followed by “Species:
  discrete”. Reports leave out a scatterplot with no continuous feature
  other than `by`.
- [\#226](https://github.com/boxuancui/DataExplorer/issues/226): Clear
  errors when nothing is left to plot.
  [`plot_boxplot()`](https://boxuancui.github.io/DataExplorer/reference/plot_boxplot.md),
  [`plot_qq()`](https://boxuancui.github.io/DataExplorer/reference/plot_qq.md),
  [`plot_scatterplot()`](https://boxuancui.github.io/DataExplorer/reference/plot_scatterplot.md)
  and
  [`plot_bar()`](https://boxuancui.github.io/DataExplorer/reference/plot_bar.md)
  stop with “No features left to plot after removing `x`” when `by` is
  the only feature they could plot, instead of “Faceting variables must
  have at least one value.” (or, in
  [`plot_bar()`](https://boxuancui.github.io/DataExplorer/reference/plot_bar.md),
  a data.table error about type ‘NULL’).
  [`plot_bar()`](https://boxuancui.github.io/DataExplorer/reference/plot_bar.md)
  no longer counts `by` as a feature of the page: it took a facet slot
  with nothing drawn in it, and failed when that slot was a page by
  itself. Pages now hold only features with bars, so there can be fewer,
  e.g., `plot_bar(diamonds, by = "cut", nrow = 1, ncol = 2)` has one
  page (color and clarity) instead of two.
  [`plot_prcomp()`](https://boxuancui.github.io/DataExplorer/reference/plot_prcomp.md)
  stops with “No features with variance left for PCA” when every feature
  is constant (including one-row data), instead of “Item 1 of j is 1
  which is outside the column number range”, and other errors from
  [`prcomp()`](https://rdrr.io/r/stats/prcomp.html) are no longer hidden
  behind that one; reports skip the section with “No features with
  variance left for PCA. Skipping principal component analysis.” These
  errors have class `dataexplorer_skip`. A constant numeric or date `by`
  is now one group, e.g., `[2.5,2.5]`, instead of failing with “‘breaks’
  are not unique”.
- [\#239](https://github.com/boxuancui/DataExplorer/issues/239):
  `plot_qq(plotly = TRUE)` gives an interactive QQ plot instead of
  failing with “Names must be unique”, so reports with `plotly = TRUE`
  and a continuous feature render again, e.g.,
  `create_report(airquality, y = "Ozone", plotly = TRUE)`. With plotly,
  the QQ lines are drawn through each sample’s range instead of across
  the panel (plotly cannot convert ggplot2’s full-width line in these
  facets), unless `geom_qq_line_args` gives a `geom`.

### Changes and Deprecations

- [\#340](https://github.com/boxuancui/DataExplorer/issues/340):
  [`plot_prcomp()`](https://boxuancui.github.io/DataExplorer/reference/plot_prcomp.md)
  shows the loading farthest from 0 of every principal component as
  positive, so the same data gives the same chart whatever the order of
  its rows. The sign of a component says nothing, and before it could
  change with the order. Charts of some components are now the mirror
  image of what they were, also in
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md);
  the variance explained is the same.
- Now requires R 4.1 or later, as ggplot2 already does.
- [\#218](https://github.com/boxuancui/DataExplorer/issues/218):
  [`plotDataExplorer()`](https://boxuancui.github.io/DataExplorer/reference/plotDataExplorer.md)
  and its `grid`, `single` and `multiple` methods are deprecated and
  warn when called. The `plot_*` functions no longer use them; they will
  be removed in a future release.
- [\#218](https://github.com/boxuancui/DataExplorer/issues/218): The
  `parallel` argument of `plot_bar`, `plot_boxplot`, `plot_density`,
  `plot_histogram`, `plot_prcomp`, `plot_qq` and `plot_scatterplot` is
  deprecated and ignored: plots are always built serially, and any value
  other than `FALSE` warns once per session. The `parallel` package is
  no longer imported.
- [\#218](https://github.com/boxuancui/DataExplorer/issues/218):
  Returned plots no longer carry the internal “single” and “multiple”
  classes, e.g., `class(plot_missing(airquality))` no longer starts with
  “single”.

## DataExplorer 0.10.0

CRAN release: 2026-12-13

### Enhancements

- [\#80](https://github.com/boxuancui/DataExplorer/issues/80): The
  vignette shows how to put each page of a multi-page plot on its own
  presentation slide.
- [\#143](https://github.com/boxuancui/DataExplorer/issues/143): Date
  and date-time features are now treated as time, not as categories:
  - `plot_histogram` and `plot_density` include them on their own pages
    with calendar axes, and so do reports.
  - `plot_bar` no longer plots them as bars; a date `by` is split into 5
    equal time periods.
  - `plot_correlation` and `plot_prcomp` leave them out instead of
    dummifying them.
- [\#196](https://github.com/boxuancui/DataExplorer/issues/196): Removed
  the `reshape2` dependency. `plot_correlation` now reshapes the
  correlation matrix with base R; the plot is unchanged.
- [\#202](https://github.com/boxuancui/DataExplorer/issues/202): The
  README and vignette show how Date and date-time features are handled.

### Bug Fixes

- [\#134](https://github.com/boxuancui/DataExplorer/issues/134):
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md)
  now writes relative figure paths for GitHub Markdown output
  (`github_document`).
- [\#135](https://github.com/boxuancui/DataExplorer/issues/135): Facets
  in `plot_histogram`, `plot_density`, `plot_qq`, `plot_boxplot` and
  `plot_scatterplot` now follow the input column order within each page,
  instead of alphabetical order. This matches the page order and
  `plot_bar`.
- [\#191](https://github.com/boxuancui/DataExplorer/issues/191): A Date
  or date-time `by` feature in `plot_histogram`, `plot_density`,
  `plot_boxplot` and `plot_qq` is now split into 5 equal time periods,
  like a numeric `by`. Previously the grouping broke with ggplot2
  warnings.
- [\#193](https://github.com/boxuancui/DataExplorer/issues/193):
  [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md)
  no longer fails when `y` (or a configured `by`) leaves no other
  continuous feature to plot; those histogram, density, QQ and boxplot
  sections are skipped.
- [\#200](https://github.com/boxuancui/DataExplorer/issues/200): PDF
  reports now keep each chart under its heading and within the page, in
  portrait and landscape, and leave out the “Data Structure” section,
  whose diagram only renders in HTML.

## DataExplorer 0.9.0

CRAN release: 2026-03-08

### New Features

- [\#141](https://github.com/boxuancui/DataExplorer/issues/141): Added
  `plotly` argument to all plot functions. When `plotly = TRUE`, plots
  are converted to interactive plotly objects via
  [`plotly::ggplotly()`](https://rdrr.io/pkg/plotly/man/ggplotly.html)
  (requires the plotly package).

### Enhancements

- [\#181](https://github.com/boxuancui/DataExplorer/issues/181): Added
  `by` argument to `plot_histogram` and `plot_density` to break down
  distributions by a discrete or continuous feature.

### Bug Fixes

- [\#169](https://github.com/boxuancui/DataExplorer/issues/169): Charts
  no longer run off the edge of PDF pages. Report template now uses
  smaller figure dimensions (6” x 6”) for PDF output and keeps larger
  dimensions (14” x 10”) for HTML.
- [\#172](https://github.com/boxuancui/DataExplorer/issues/172): Fixed
  `plot_qq(..., by = ...)` error “Faceting variables must have at least
  one value”.
- [\#185](https://github.com/boxuancui/DataExplorer/issues/185): Fixed
  warnings from deprecated `aes_string`.

## DataExplorer 0.8.4

CRAN release: 2025-07-25

### Bug Fixes

- Fixed Rd cross-reference issues for CRAN submission by adding proper
  package anchors to external function links.
- Updated all `.r` file extensions to `.R` for consistency with R naming
  conventions.
- Updated GitHub Actions workflows to use latest action versions
  (<actions/checkout@v4>, <actions/upload-artifact@v4>).

## DataExplorer 0.8.3

CRAN release: 2024-01-23

### Enhancements

- [\#154 PR](https://github.com/boxuancui/DataExplorer/pull/154): Added
  YAML option to allow HTML elements when choosing PDF report.
- [\#165](https://github.com/boxuancui/DataExplorer/issues/165): Added
  `geom_jitter` option to `plot_boxplot` and `plot_scatterplot`.
- [\#176 PR](https://github.com/boxuancui/DataExplorer/pull/176):
  Improved legend ordering in `plot_missing`.
- [\#177 PR](https://github.com/boxuancui/DataExplorer/pull/177): Added
  group color customization in `plot_missing`.

## DataExplorer 0.8.2

CRAN release: 2020-12-15

### Enhancements

- [\#139](https://github.com/boxuancui/DataExplorer/issues/139): Added
  `by` argument to `plot_bar`.

### Bug Fixes

- [\#148](https://github.com/boxuancui/DataExplorer/issues/148): Address
  CRAN removal due to vignette build failure.

## DataExplorer 0.8.1

CRAN release: 2020-01-07

### Enhancements

- [\#111](https://github.com/boxuancui/DataExplorer/issues/111):
  Continuous distributions can now be plotted with different scales,
  i.e., histogram, density, boxplot, scatterplot.
- [\#126](https://github.com/boxuancui/DataExplorer/issues/126): Cleaned
  up labels in legend guide.
- [\#127 (PR)](https://github.com/boxuancui/DataExplorer/pull/127):
  Added option to plot columns with missing values only in
  `plot_missing`.
- Cleaned up code for `create_report`.

### Bug Fixes

- [\#109](https://github.com/boxuancui/DataExplorer/issues/109): Fixed a
  bug causing unordered bar charts.
- [\#114](https://github.com/boxuancui/DataExplorer/issues/114): Removed
  redundant message in `dummify`.
- [\#116](https://github.com/boxuancui/DataExplorer/issues/116): Fixed
  pandoc document conversion error 99.
- [\#120](https://github.com/boxuancui/DataExplorer/issues/120): Fixed
  type `logical` being parsed as `symbol` in `configure_report`.
- [\#121](https://github.com/boxuancui/DataExplorer/issues/121): Fixed
  missing value bug when `split_columns(..., binary_as_factor = TRUE)`.
- [\#130 (PR)](https://github.com/boxuancui/DataExplorer/pull/130):
  `plot_prcomp` now drops columns with zero variance.

## DataExplorer 0.8.0

CRAN release: 2019-03-17

### New Features

- [\#92](https://github.com/boxuancui/DataExplorer/issues/92): Added
  `update_columns` to transform any selected columns.

### Enhancements

- [\#87](https://github.com/boxuancui/DataExplorer/issues/87): Added
  `configure_report` function to customize report content.
- [\#89](https://github.com/boxuancui/DataExplorer/issues/89): Added
  option to customize `geom_text` and `geom_label` arguments.
- [\#91](https://github.com/boxuancui/DataExplorer/issues/91):
  `create_report` now displays full report directory after completion.
- [\#95](https://github.com/boxuancui/DataExplorer/issues/95): Added
  better exception handling for `plot_bar`.
- [\#98](https://github.com/boxuancui/DataExplorer/issues/98): Added
  band customization to `plot_missing`.
- [\#100](https://github.com/boxuancui/DataExplorer/issues/100):
  Switched `geom_text` to `geom_label`.
- [\#103](https://github.com/boxuancui/DataExplorer/issues/103): Report
  title can now be customized in `create_report`.
- [\#108](https://github.com/boxuancui/DataExplorer/issues/108): Added
  option to treat binary features as discrete in `plot_bar`,
  `plot_histogram`, `plot_density` and `plot_boxplot`.
- Updated d3.min.js to v5.9.2.

### Bug Fixes

- [\#88](https://github.com/boxuancui/DataExplorer/issues/88): Added
  `plot_intro` to report config.
- [\#90](https://github.com/boxuancui/DataExplorer/issues/90): Added
  first plot in `plot_prcomp` to output and `page_0`.
- [\#94](https://github.com/boxuancui/DataExplorer/issues/94): Fixed
  typo for PCA.

## DataExplorer 0.7.1

### Enhancements

- [\#86](https://github.com/boxuancui/DataExplorer/issues/86): Replaced
  [`gridExtra::grid.arrange`](https://rdrr.io/pkg/gridExtra/man/arrangeGrob.html)
  with facets.
- Added seeds to vignette and README for re-producible examples.
- Hid all internal functions.

## DataExplorer 0.7.0

CRAN release: 2018-10-19

### New Features

- [\#72](https://github.com/boxuancui/DataExplorer/issues/72): Added
  `plot_qq` for QQ plot.
- [\#76](https://github.com/boxuancui/DataExplorer/issues/76): Added
  `plot_intro` to visualize results of `introduce`.

### Enhancements

- [\#42](https://github.com/boxuancui/DataExplorer/issues/42): Applied
  S3 methods for plotting functions.
- [\#77](https://github.com/boxuancui/DataExplorer/issues/77): `dummify`
  now works on selected columns.
- [\#78](https://github.com/boxuancui/DataExplorer/issues/78): All
  ggplot objects from `plot_*` are now invisibly returned. As a result,
  extracted `profile_missing` from `plot_missing` for missing value
  profiles.
- [\#83](https://github.com/boxuancui/DataExplorer/issues/83): Removed
  all deprecated functions.
- [\#85](https://github.com/boxuancui/DataExplorer/issues/85): Users can
  now specify number of rows/columns for plot page layout.
- `plot_prcomp` now passed `scale. = TRUE` to `prcomp` by default.
- Added `sampled_rows` argument to `plot_scatterplot`.
- Added option to parallelize plot object construction.
- Updated default config for `create_report`.

### Bug Fixes

- [\#74](https://github.com/boxuancui/DataExplorer/issues/74): Fixed a
  bug causing `create_report` failure due to zero complete rows.
- [\#75](https://github.com/boxuancui/DataExplorer/issues/75): Fixed a
  bug in `plot_str` when plotting data.frame with more than 100 columns.
- [\#82](https://github.com/boxuancui/DataExplorer/issues/82): Removed
  hard-coded scales from all plot functions.
- Fixed a bug causing wrong column indices in `split_columns`.
- Fixed a bug using standard deviation instead of variance in
  `plot_prcomp`.

## DataExplorer 0.6.1

### Enhancements

- Updated vignette for better clarity.
- [\#71](https://github.com/boxuancui/DataExplorer/issues/71): Added
  better error handler for `plot_prcomp`.

### Bug Fixes

- [\#69](https://github.com/boxuancui/DataExplorer/issues/69): Fixed bug
  causing `create_report` failure (specifically from `plot_prcomp`) when
  `y` is specified.
- Added more unit tests for `create_report` and `plot_prcomp`.

## DataExplorer 0.6.0

CRAN release: 2018-05-30

### New Features

- [\#15](https://github.com/boxuancui/DataExplorer/issues/15): Added
  `plot_prcomp` to visualize principal component analysis.
- [\#54](https://github.com/boxuancui/DataExplorer/issues/54): Extracted
  `dummify` from `plot_correlation` as a new function.
- [\#59](https://github.com/boxuancui/DataExplorer/issues/59): Added
  `introduce` for basic metadata.

### Enhancements

- [\#41](https://github.com/boxuancui/DataExplorer/issues/41):
  `create_report` can now be customized.
- [\#53](https://github.com/boxuancui/DataExplorer/issues/53): Added
  page number for plots that span multiple pages.
- [\#56](https://github.com/boxuancui/DataExplorer/issues/56): Added
  support for theme and customization for individual components.
- [\#62](https://github.com/boxuancui/DataExplorer/issues/62):
  `plot_bar` now supports optional measures (in addition to categorical
  frequency) using argument `with`.
- [\#66](https://github.com/boxuancui/DataExplorer/issues/66): Feature
  engineering functions works on other classes in addition to just
  **data.table**.
- `plot_missing`:
  - Percentage text labels from output plot now has 2 decimals to
    prevent small percentages from being truncated to 0%.
  - Added example to quickly drop columns with too many missing values.
- Added `.ignoreCat` and `.getAllMissing` to helper.

### Bug Fixes

- [\#55](https://github.com/boxuancui/DataExplorer/issues/55): Fixed
  bugs and updated vignette with latest functions.
- [\#57](https://github.com/boxuancui/DataExplorer/issues/57): Fixed
  `plot_str` bug for not supporting S4 objects.
- [\#63](https://github.com/boxuancui/DataExplorer/issues/63): Fixed
  `plot_histogram` and `plot_density` not working with column names
  containing spaces.

## DataExplorer 0.5.0

CRAN release: 2018-01-10

### New Features

- [\#48](https://github.com/boxuancui/DataExplorer/issues/48): Added
  `plot_scatterplot` to visualize relationship of one feature against
  all other.
- [\#50](https://github.com/boxuancui/DataExplorer/issues/50): Added
  `plot_boxplot` to visualize continuous distributions broken down by
  another feature.

### Enhancements

- [\#44](https://github.com/boxuancui/DataExplorer/issues/44): Added
  option to exclude categories in `group_category`.
- [\#45](https://github.com/boxuancui/DataExplorer/issues/45): Added
  title option for all plots.
- [\#46](https://github.com/boxuancui/DataExplorer/issues/46): Added
  option to exclude columns in `set_missing`.
- [\#49](https://github.com/boxuancui/DataExplorer/issues/49)
  **\[Breaking Change\]**: Switched package to [tidyverse
  style](https://style.tidyverse.org/). All old functions are in
  `.Deprecated` mode. List of name changes in alphabetical order:
  - `BarDiscrete` -\> `plot_bar`
  - `CollapseCategory` -\> `group_category`
  - `CorrelationContinuous`-\>
    `plot_correlation(..., type = "continuous")`
  - `CorrelationDiscrete`-\> `plot_correlation(..., type = "discrete")`
  - `DensityContinuous` -\> `plot_density`
  - `DropVar` -\> `drop_columns`
  - `GenerateReport` -\> `create_report`
  - `HistogramContinuous` -\> `plot_histogram`
  - `PlotMissing` -\> `plot_missing`
  - `PlotStr` -\> `plot_str`
  - `SetNaTo` -\> `set_missing`
  - `SplitColType` -\> `split_columns`
- [\#52](https://github.com/boxuancui/DataExplorer/issues/52): Combined
  `CorrelationContinuous` and `CorrelationDiscrete` into one function,
  and added option to view correlation of all features at once.
- Optimized layout for multiple plots.

### Bug Fixes

- [\#47](https://github.com/boxuancui/DataExplorer/issues/47): Fixed
  color scale for correlation heatmap.

## DataExplorer 0.4.0

CRAN release: 2017-01-26

### New Features

- [\#33](https://github.com/boxuancui/DataExplorer/issues/33): Added
  `PlotStr` to visualize data structure.
- [\#40](https://github.com/boxuancui/DataExplorer/issues/40): Added
  network graph to `GenerateReport`.

### Bug Fixes

- [\#32](https://github.com/boxuancui/DataExplorer/issues/32): Fixed
  pandoc requirement error in unit test on cran.
- [\#34](https://github.com/boxuancui/DataExplorer/issues/34): Fixed
  error message when `quiet` is not supplied. In addition, report
  directory are printed through
  [`message()`](https://rdrr.io/r/base/message.html) instead of
  [`cat()`](https://rdrr.io/r/base/cat.html).
- [\#35](https://github.com/boxuancui/DataExplorer/issues/35): Fixed
  **rprojroot** not found error.

### Enhancements

- [\#12](https://github.com/boxuancui/DataExplorer/issues/12): Added
  vignette: **dataexplorer-intro**.
- [\#36](https://github.com/boxuancui/DataExplorer/issues/36): Fixed
  warnings from data.table in `DropVar`.
- [\#37](https://github.com/boxuancui/DataExplorer/issues/37): Changed
  all [`cat()`](https://rdrr.io/r/base/cat.html) to
  [`message()`](https://rdrr.io/r/base/message.html).
- [\#38](https://github.com/boxuancui/DataExplorer/issues/38): Added
  option to order bars in `BarDiscrete`.
- [\#39](https://github.com/boxuancui/DataExplorer/issues/39): Extended
  `SetNaTo` to discrete features.
- Added more examples to **README.md**.

## DataExplorer 0.3.0

CRAN release: 2016-11-19

### New Features

- [\#25](https://github.com/boxuancui/DataExplorer/issues/25): Added
  `SetNaTo` to quickly reset missing numerical values.
- [\#29](https://github.com/boxuancui/DataExplorer/issues/29): Added
  `DropVar` to quickly drop variables by either name or column position.

### Bug Fixes

- [\#24](https://github.com/boxuancui/DataExplorer/issues/24):
  `CorrelationDiscrete` now displays all factor levels instead of full
  rank matrix from `model.matrix`.

### Enhancements

- [\#11](https://github.com/boxuancui/DataExplorer/issues/11): Functions
  with return values will now match the input class and set it back.
- [\#22](https://github.com/boxuancui/DataExplorer/issues/22): Added
  documentation for `num_all_missing` in `SplitColType`.
- [\#23](https://github.com/boxuancui/DataExplorer/issues/23): Added
  additional measures (in addition to frequency) to `CollapseCategory`.
- [\#26](https://github.com/boxuancui/DataExplorer/issues/26): Removed
  density estimation section from report template.
- [\#31](https://github.com/boxuancui/DataExplorer/issues/31): Added
  flexibility to name the new category in `CollapseCategory`.

### Other notes

- [\#30](https://github.com/boxuancui/DataExplorer/issues/30): In
  `CollapseCategory`, `update = TRUE` will only work with input data as
  `data.table`. However, it is still possible to view the frequency
  distribution with any input data class, as long as `update = FALSE`.

## DataExplorer 0.2.6

CRAN release: 2016-05-08

### Bug Fixes

- [\#20](https://github.com/boxuancui/DataExplorer/issues/20): Fixed
  permission denied bug due to intermediates_dir argument in
  `knitr::render`.

### Enhancements

- [\#16](https://github.com/boxuancui/DataExplorer/issues/16): Improved
  handling of missing values.

## DataExplorer 0.2.5

### Bug Fixes

- [\#18](https://github.com/boxuancui/DataExplorer/issues/18):
  `GenerateReport` now handles data without discrete or continuous
  features.

### Enhancements

- [\#14](https://github.com/boxuancui/DataExplorer/issues/14): Updated
  rmarkdown template for `GenerateReport`.
- [\#1](https://github.com/boxuancui/DataExplorer/issues/1): Features
  with all `NA` values will be ignored in `BarDiscrete`.

## DataExplorer 0.2.4

CRAN release: 2016-03-02

### Bug Fixes

- Fixed a major bug in `GenerateReport` function due to package
  renaming.

### Enhancements

- `GenerateReport` will now print the directory of the report to
  console.

## DataExplorer 0.2.3

CRAN release: 2016-03-01

### New Features

- Added function `CollapseCategory` to collapse sparse categories for
  discrete features.
- Added correlation heatmap for both continuous and discrete features.
- Added density plot for continuous features.

### Bug Fixes

- Fixed a bug in `BarDiscrete` and `CorrelationDiscrete` for not
  plotting non-factor class.
- Minor changes for CRAN re-submission.

### Enhancements

- Changed grid layout for `BarDiscrete` and `HistogramContinuous`.
- Features with all missing values will be ignored.
- Switched position between continuous and discrete features in report
  template.
- Renamed package name to **DataExplorer**.
- Added **NEWS.md**.
- Removed `BoxplotContinuous`.
