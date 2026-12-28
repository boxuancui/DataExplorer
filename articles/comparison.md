# DataExplorer and other EDA tools

This page compares DataExplorer with other tools for exploring a
dataset: what each one does, and where another one does more. Every
statement about another package was checked on 2026-12-21 against the
sources at the end of the page, and the version checked is given there.
“Not checked” means the sources I read did not settle it. Check the
current documentation before you decide, as the packages change.

DataExplorer’s own entries describe version 1.0.0, the first with the
functions for AI agents
([`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
and the others).

## R packages

|  | DataExplorer | skimr | summarytools | dlookr |
|----|----|----|----|----|
| Report on the whole dataset in one call | [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md) | none in the reference index | `dfSummary()` makes a summary table (HTML output through `view()`); no report function | `eda_web_report()`, `diagnose_web_report()` |
| Missing values | [`plot_missing()`](https://boxuancui.github.io/DataExplorer/reference/plot_missing.md), [`plot_intro()`](https://boxuancui.github.io/DataExplorer/reference/plot_intro.md) | `skim()` counts them (`n_missing`, `complete_rate`); no plot function | `dfSummary()` shows counts and proportions; no plot function | `plot_na_pareto()`, `plot_na_hclust()`, `plot_na_intersect()` |
| Correlations | [`plot_correlation()`](https://boxuancui.github.io/DataExplorer/reference/plot_correlation.md) | none in the reference index | none among the exports | `correlate()` and its [`plot()`](https://rdrr.io/r/graphics/plot.default.html) method |
| Principal components | [`plot_prcomp()`](https://boxuancui.github.io/DataExplorer/reference/plot_prcomp.md) | none in the reference index | none among the exports | not listed in the reference index |
| Q-Q plots | [`plot_qq()`](https://boxuancui.github.io/DataExplorer/reference/plot_qq.md) | none in the reference index | none among the exports | `plot_qq_numeric()`, `plot_normality()` |
| Statistical tests | t, F and chi-squared tests of relationships, with adjusted p-values, in [`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md) and [`agent_section()`](https://boxuancui.github.io/DataExplorer/reference/agent_section.md); no normality test | none in the reference index | not checked | `normality()` (Shapiro-Wilk) |
| Fixing the data | [`set_missing()`](https://boxuancui.github.io/DataExplorer/reference/set_missing.md), [`group_category()`](https://boxuancui.github.io/DataExplorer/reference/group_category.md), [`dummify()`](https://boxuancui.github.io/DataExplorer/reference/dummify.md), [`update_columns()`](https://boxuancui.github.io/DataExplorer/reference/update_columns.md), [`drop_columns()`](https://boxuancui.github.io/DataExplorer/reference/drop_columns.md), [`split_columns()`](https://boxuancui.github.io/DataExplorer/reference/split_columns.md) | none in the reference index | none among the exports | `imputate_na()`, `imputate_outlier()`, `binning()`, [`transform()`](https://rdrr.io/r/base/transform.html) |
| Plain-text findings for AI agents | [`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md), [`agent_tools()`](https://boxuancui.github.io/DataExplorer/reference/agent_tools.md), [`agent_skill()`](https://boxuancui.github.io/DataExplorer/reference/agent_skill.md) | not checked | not checked | not checked |

What the others do that DataExplorer does not:

- **skimr** prints a compact per-column summary, with small inline
  histograms, that works in a pipe and can be extended with your own
  summary functions.
- **summarytools** has frequency tables, cross-tabulations and
  descriptive statistics, in plain text, Markdown or HTML (`freq()`,
  `ctable()`, `descr()`).
- **dlookr** goes further on data quality and treatment: outlier
  diagnosis, normality tests, binning, imputation, the predictive power
  score (`pps()`) and reports for data in a database.

## Python libraries

|  | DataExplorer (R) | ydata-profiling | sweetviz |
|----|----|----|----|
| Report on the whole dataset in one call | [`create_report()`](https://boxuancui.github.io/DataExplorer/reference/create_report.md) | `ProfileReport()`, exported as HTML or JSON | two lines of code, one self-contained HTML file |
| Missing values | [`plot_missing()`](https://boxuancui.github.io/DataExplorer/reference/plot_missing.md) | yes: a detailed analysis of missing data (the PyPI page lists it under multivariate analysis) | counted in the summary of each column |
| Correlations | [`plot_correlation()`](https://boxuancui.github.io/DataExplorer/reference/plot_correlation.md) | yes | associations for numeric, categorical and mixed columns |
| Principal components | [`plot_prcomp()`](https://boxuancui.github.io/DataExplorer/reference/plot_prcomp.md) | not checked | not checked |
| Comparing two datasets | none | yes | yes, a main feature |
| Analysis of a target column | the `by` argument of several plots; `agent_report(response =)` ranks what predicts it, and [`agent_baseline()`](https://boxuancui.github.io/DataExplorer/reference/agent_baseline.md) fits a baseline model | not checked | yes, a main feature |
| Time series and text columns | date columns are supported; `agent_report(goal = "forecast")` checks gaps, trend, seasonality and jumps, and scores a baseline forecast; no autocorrelation plot or text analysis | time-series and text analysis | not checked |
| Plain-text findings for AI agents | [`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md) | not checked; offers JSON export | not checked |

ydata-profiling and sweetviz work on pandas DataFrames, and DataExplorer
on R data frames. From Python, an agent can still run DataExplorer
through R, as the [AI agents
article](https://boxuancui.github.io/DataExplorer/articles/agents.md)
describes. The PyPI page of ydata-profiling says the package has been
renamed fg-data-profiling and that the old package will no longer be
updated.

## Sources

Checked on 2026-12-21. The CRAN versions and descriptions come from the
CRAN package database; the function lists come from each package’s
reference index, or from the `NAMESPACE` (exports) and help files in the
source package of the version named.

| Package | Version checked | Source |
|----|----|----|
| skimr | 2.2.2 | [reference index](https://docs.ropensci.org/skimr/reference/index.html), [CRAN](https://cran.r-project.org/package=skimr) |
| summarytools | 1.1.5 | [CRAN source package](https://cran.r-project.org/src/contrib/summarytools_1.1.5.tar.gz): exports, `dfSummary` and `view` help files |
| dlookr | 0.6.5 | [reference index](https://choonghyunryu.github.io/dlookr/reference/index.html), [CRAN](https://cran.r-project.org/package=dlookr) |
| ydata-profiling | 4.18.4 | [PyPI](https://pypi.org/project/ydata-profiling/) |
| sweetviz | 2.3.3 | [PyPI](https://pypi.org/project/sweetviz/) |

“None in the reference index” and “none among the exports” mean I found
no function for it in that list; a package may still do it through
another function or another package.
