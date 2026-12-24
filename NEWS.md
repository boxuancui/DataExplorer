# DataExplorer (development version)
* [#340](https://github.com/boxuancui/DataExplorer/issues/340): `plot_prcomp()` shows the loading farthest from 0 of every principal component as positive, so the same data gives the same chart whatever the order of its rows. The sign of a component says nothing, and before it could change with the order. Charts of some components are now the mirror image of what they were, also in `create_report()`; the variance explained is the same.
* [#339](https://github.com/boxuancui/DataExplorer/issues/339): `agent_report()` counts the gaps in time correctly. Rounding decided whether a step of exactly twice the usual one counted, and one missing row was no gap. A gap is now a step of at least 1.5 times the usual one, so that at least one is missing. When one table holds several series, such as the three airports of `nycflights13::weather`, gaps are counted within each, and the finding names the series with the most: 45 gaps there, where it said 5. It also says how many gaps of daily data are weekends, and that the longest gap is the time from one row to the next. The times of events, which have no usual step, get no count of gaps, and a change of the clocks is no gap. The findings and the tables of `agent_section()` give the same numbers, with the new column `n_weekend_gaps`.
* [#336](https://github.com/boxuancui/DataExplorer/issues/336): The tables of `agent_section()` that have a row per column all name it in `feature`: "structure" had `name` and "targets" `column`. With a finished report, `agent_section()` stops at arguments such as `values = FALSE`, which it ignored: give them to `agent_report()`. The k-means call of a report works for integer64 columns, as `data.table::fread()` reads large integers. Infinite values no longer count as outliers, since a finding of their own names them. A data expression too long to print, such as a data frame written out as code, no longer takes the room of the findings: the calls are written against `data`, and the text says so. A trend's finding also says why the forecast baseline has no trend, or that it does no better than repeating the last value.
* [#335](https://github.com/boxuancui/DataExplorer/issues/335): `agent_baseline()` keeps a level called "Other" apart from the rare levels that it lumps, which are then called "Other levels"; the two were mixed. Rows whose response is `NA` as a level of a factor (`addNA()`) count as missing instead of stopping the fit. When no row has both the response and a time, `goal = "forecast"` says so, where the reason was empty, and `time` with another goal is an error instead of being ignored.
* [#334](https://github.com/boxuancui/DataExplorer/issues/334): When a check of `agent_report()` finds more than five columns, the five it names are the worst: those with the most rows of a code for missing, the longest gap, the largest difference in the response. Most checks named the first five in the order of the columns. The tables of `agent_section()` show which the other columns are: "missing" has `n_invalid_text` (and `invalid_name` when a column's name is not valid UTF-8), "categories" has `id_like`, "response" has `trend_rho` and `trend_p_adjusted` when the response is a date, and "predict" also lists columns that only their missing values relate to the response. Reports on many correlated columns are much faster: on one machine 500 columns by 500 rows took 19 seconds and now take less than one.
* [#333](https://github.com/boxuancui/DataExplorer/issues/333): The tools of `agent_tools()` say when only part of a file was read. `data.table::fread()` stops at a row with more or fewer fields than the others and only warns, so of a file with 1,000 rows and a bad one on line 301 an agent got a report on 299 rows, and no warning. The text of `profile_data` and `profile_section` now starts with "Only part of the file was read: reading stopped at line 301, so the rows after it are missing.", without quoting the row. A last line left out because it does not fit the columns is said in the same way. Other warnings of the reader get a line too. The agent instructions say to tell the user before any finding.
* [#331](https://github.com/boxuancui/DataExplorer/issues/331): `agent_report()` no longer says that a last column "looks like an outcome" when its name gives no hint. It now says that the column could be one, judging only by its position and type, and after the findings about the data. The agent instructions say when to use such a hint.
* [#325](https://github.com/boxuancui/DataExplorer/issues/325): `agent_report()` names values far from all the others, such as one wind speed of 1048 where the rest run from 0 to 42.6, and advises checking whether they are errors: at most 5 rows, and 0.1% of the values, at each end of a numeric column. Those of the response come first, and the statement says whether the baseline and the relationships with the response are computed with them. Skew (also that of the response), heavy tails and outliers that the column has only because of them are left out. The distribution table of `agent_section()` has them in the new columns `n_lone` and `lone_values`.
* [#325](https://github.com/boxuancui/DataExplorer/issues/325): `agent_report()`, `agent_baseline()` and the agent tools write numbers with a decimal point in every session. With `options(OutDec = ",")` they wrote `0,5`, which reads as two numbers in a list, and a fractional `max_rows` gave a call that R could not run. Plots, `create_report()` and the tables of `agent_section()`, which are plain data frames, keep the session's decimal mark.
* [#323](https://github.com/boxuancui/DataExplorer/issues/323): With `goal = "cluster"`, `agent_report()` leaves out numeric columns that count up by one from row to row, such as a sample number that starts again at 1 for each species: they no longer count in the cluster tendency and its `kmeans()` call, the principal components, the comparison of scales, the near duplicates and the groups of correlated columns. The finding on identifiers names them ("Sample Number counts up by one from row to row; leave it out of the clustering unless it is a real measure."), and the cluster section's table has them in a new column, `counts_rows`. Hours, weekdays, days of the month and months do not qualify. Identifiers are left out of the comparison of scales, the near duplicates and the groups of correlated columns too.
* [#321](https://github.com/boxuancui/DataExplorer/issues/321): `introduce()` gives the number of observations when it passes 2,147,483,647; before, it was `NA`, with a warning.
* [#317](https://github.com/boxuancui/DataExplorer/issues/317): `agent_report()` reads better, and faster, when many findings meet. A data expression of over 60 characters, such as a file with its whole path, is printed once, in a line "Setup: d <- ..." that replaces the "Data:" line, and the calls are written against `d`, so more findings fit. A finding that repeats another one is left out. A finding too long for the space left no longer hides the shorter ones after it. A section is listed as checked only when one of its rules computed something, and otherwise as skipped, with the reason. Text for missing values and codes ranks by the share of rows, skewed columns by skewness. Column names and categories are cleaned and cut as column labels are, while the calls keep the exact names. Principal components of over 200 columns come from the correlation matrix, and are skipped for categories that make over 1,000 columns, or more columns than rows. `agent_baseline()` keeps at most 500 model columns, and says so. Columns that `strptime()` returns (`POSIXlt`) are read as `POSIXct`.
* [#317](https://github.com/boxuancui/DataExplorer/issues/317): `agent_report()`, `agent_section()` and `agent_baseline()` read `NaN` as `NA`: a column of 0, 1 and `NaN` still has two values, so the baseline of such a response is a classification. The data itself stays as it is.
* [#307](https://github.com/boxuancui/DataExplorer/issues/307): Text that is not valid UTF-8 no longer stops `create_report()` and `agent_report()`, nor plots when it is in a column's name. A CSV file saved in Latin-1 or Windows-1252 and read without naming its encoding holds such text. Reports and plots now show it in a readable form (bytes are taken for Windows-1252, and one that has no character there is written as "<81>"), without changing the data, and `by`, `with`, `y` and `response` take such a name as it is in the data or as it is shown. `agent_report()` has a new finding, `text_encoding`, that names each column, counts its rows and says how to read the file again. Two texts that become equal are one level. Values from about 1e155 on, whose variance is infinite, no longer stop `agent_report()` either: principal component analysis is skipped for them, with the reason naming the columns, also in `create_report()` and `plot_prcomp()`, where such a column was silently taken for zeros. And `create_report()` no longer stops when `with` is given by position in `plot_bar_args` and is the only discrete column; headings name a `with` or `by` given by position. In the findings of `agent_report()`, a level is cut after 100 characters, as are the names of its principal component features in `agent_section()`, and no line break in a level, a column's name or the data expression starts a new line of the report. Correlations and correlation ratios of values from about 1e153 on, or under about 1e-160, are now computed, also in `plot_correlation()`; they came out as 0 or missing, and `agent_report()` said that it found nothing. Principal component analysis is skipped, with the reason, for values too small to compute their variance, where `agent_report()` and `plot_prcomp()` stopped. `dummify()` reads a column's name and its values each on its own, and its `select`, like `group_category()`, takes a name that is not valid UTF-8 in its readable form too. Strings marked as "bytes" are read like other text.
* [#310](https://github.com/boxuancui/DataExplorer/issues/310): `agent_report()` says when it skips the categories section because every discrete column has more than 50 categories, naming the columns; before, the section was missing without a word. Columns with very many levels are still reported and levels that differ only in case or spacing still looked for, except in columns that look like identifiers, and the reason says in which columns. `agent_section(data, "categories")` gives the numbers of the columns, with `NA` as `variant_groups` and `variant_rows` where such levels were not looked for.
* [#308](https://github.com/boxuancui/DataExplorer/issues/308): Every call of `plot_bar()` that `agent_report()` offers draws a chart. For a column with 50 levels and a missing value, the calls of `dominant_level` and `rare_levels`, of a discrete feature against a discrete response and of a series key stopped with "All discrete features ignored! Nothing to plot!", as `plot_bar()` counts the missing value as a category of its own; they are now left out.
* [#309](https://github.com/boxuancui/DataExplorer/issues/309): A column of long texts, such as notes or reviews, no longer stops `agent_report()` ("input string is too long"). A text of over 80 bytes, without the spaces around it, is not a date.
* [#313](https://github.com/boxuancui/DataExplorer/issues/313): Columns with value labels, as the haven package reads them from SPSS, Stata and SAS files (class `haven_labelled`), no longer stop `introduce()`, `create_report()`, `agent_report()` and most plots. They are read by their plain values, numbers as numbers and text as text, whether haven is loaded or not; SPSS's user-defined missing values stay the values they are stored as. The data itself is not changed, the column's label still shows in `agent_report()`, and value labels are never printed. The calls that `agent_report()` offers for such columns run and use the same rows as the report, whether haven is loaded or not, and `group_category()` takes a labelled column as its `measure`. Columns of other vctrs classes that hold plain numbers or text are read in the same way.
* [#329](https://github.com/boxuancui/DataExplorer/issues/329): Interactive charts (`plotly = TRUE`) no longer give the warning "No method asJSON S3 class: formula", which every plotly chart gives since jsonlite 2.1.0.
* [#299](https://github.com/boxuancui/DataExplorer/issues/299): The tools of `agent_tools()` are now annotated as read-only, not destructive, idempotent and not open-world, with a title each, so that a client can tell that they only read. Over MCP the annotations need mcptools 1.0.0 or later, now the suggested least version, as earlier versions do not pass annotations on. So that its host is not contacted, a path starting with two slashes or backslashes is now refused before it is looked up, unless `root` is itself a network path and the path lies under it as written.
* [#304](https://github.com/boxuancui/DataExplorer/issues/304): Plots no longer depend on what a column is called. With a `by` named `variable` or `value`, `plot_scatterplot()` drew the wrong data, and `plot_bar()` stopped (`variable`) or drew the wrong data (`value`), as it did for a `by` named `frequency` or `facet_value`; both drew wrong data for a `by` named `PANEL`, which ggplot2 keeps for itself. Also fixed: a feature named `by_f` or `group` broken down `by` another, a feature named `measure` with `plot_bar(with = )` or `feature_names` in any bar chart, a discrete feature named `x` or `discrete_id` in `dummify()` (and so in `plot_correlation()` and `plot_prcomp()`), a column named `data` or `sampled_rows` with `sampled_rows`, and columns named `feature`, `measure`, `category_name`, `exclude`, `cnt`, `pct` or `cum_pct` in `group_category()`, whose counts are renamed when the feature has one of the last three names. `plot_bar(with = )` with nothing left to draw now says so instead of stopping with an internal error. When `by` is named `variable` or `value`, that name in a `geom_*_args` aesthetic refers to your column, and the plot data holds the reshaped column of that name as `variable.1` or `value.1`; a `by` named `PANEL` is held there as `PANEL.1`.
* [#294](https://github.com/boxuancui/DataExplorer/issues/294): Infinite values no longer stop a report. Principal component analysis is skipped for them, with the reason naming the columns ("Infinite values in a, b. Replace them with NA to include them."): `create_report()` shows it where the analysis would be, `agent_report()` lists it under its skipped sections, and `plot_prcomp()` stops with it instead of suggesting `na.omit()`, which does not remove them. Before, one `Inf` stopped `create_report()`, and `Inf` with `-Inf` in one column stopped `agent_report()` too. `agent_report()` gives the mean, standard deviation, skewness and kurtosis of such a column as `NA`. Plots broken down `by` a numeric or date feature with fewer than two distinct finite values now group it by value instead of failing, as does `plot_bar()` for a two-valued numeric `by` holding an infinite value. `plot_qq()` leaves a page whose features have no finite value empty instead of failing, and `agent_baseline()` says when a response has fewer than 2 finite values. `group_category()` now stops on a `measure` with infinite values ("Infinite values in m. Replace them with NA to use it as the measure."), leaving the data as it was; before, it returned no categories, or with `update = TRUE` turned every category into "OTHER". An infinite date or time is read as missing by the date statistics of `agent_report()` (spans, steps, gaps, seasons and repeated times) and by both baselines; before, the report gave infinite spans and the baselines could stop. A 0/1 response with an infinite value stays binary.
* [#282](https://github.com/boxuancui/DataExplorer/issues/282): The website is easier for search engines and AI assistants to find and read: every page has a description and the social card (`og:image`) is served over https, the home page carries `SoftwareSourceCode` structured data, and `llms-full.txt` holds the whole documentation in one file next to pkgdown's `llms.txt`. Two new articles, "Exploring data in R: common questions" and "DataExplorer and other EDA tools", answer what people ask when they explore data in R.
* [#262](https://github.com/boxuancui/DataExplorer/issues/262): New `agent_report()` gives AI agents ranked findings with evidence and calls: a plain-text profile of the data, each finding with its numbers and the DataExplorer call that draws its chart, written against the data expression so it runs as is. It finds the dataset's shape, columns without values or with a single value, duplicated rows, text holding numbers or dates, and identifier-like columns, columns that are heavily missing or missing together, skewed, heavy-tailed or outlying numbers, many zeros, date ranges and gaps, dominant, rare and very many levels, strongly correlated or near-duplicate columns, how many principal components carry the variance and which features drive them, and the features most associated with a response (and, for a date response, those trending with it), and lists the sections the report would skip, with the reason. Its `goal` adds findings for that goal and ranks its sections first: for `"predict"` (assumed when only a response is given) the response's balance or skew, features that may leak it, the best predictors and missing values that differ by it; for `"cluster"` differences of scale, groups of correlated columns, identifiers to leave out and the principal components; for `"forecast"` the time column, its gaps and uneven steps, and the response's trend and seasonality. With neither a goal nor a response, it names the columns that look like outcomes, with the reasons. `agent_section()` gives a section's full details. Data with more than `max_rows` rows (500,000 by default) is sampled with a fixed seed for correlations, distributions and models, while counts read every row, and the header says so; the user's random numbers are left as they were. The printed text stays within 8,000 characters however wide the data: findings are kept in rank order while they fit, and the text says where the others are. A call draws at most 10 of a finding's columns, and the finding's evidence says so.
* [#272](https://github.com/boxuancui/DataExplorer/issues/272): New `agent_tools()` gives an AI agent `profile_data` and `profile_section`, the tools behind `agent_report()` and `agent_section()`, as `ellmer` tools: `chat$register_tools(DataExplorer::agent_tools())` in an ellmer chat, or `mcptools::mcp_server(tools = DataExplorer::agent_tools(), session_tools = FALSE)` for any MCP client. The agent names a CSV, TSV or Parquet file (or, with `envir`, a data frame); paths are confined to `root` (the working folder, or `options(DataExplorer.agent_root)`), and URLs and links out of it are refused. ellmer, mcptools and nanoparquet are suggested, not required.
* [#274](https://github.com/boxuancui/DataExplorer/issues/274): New `agent_skill()` prints the instructions that tell an AI agent how to use DataExplorer end to end (check for R and install it if needed after asking once, get the data, pick the goal, run `agent_report()`, interpret the findings, build an HTML report with charts and reply), as a `SKILL.md` for Claude Code, Codex and other coding agents, or saves it to a folder you name. The note at the top of `agent_report()` now tells an agent how to present the findings, and is taken from the same instructions.
* [#276](https://github.com/boxuancui/DataExplorer/issues/276): The repository is now a Claude Code plugin marketplace: `/plugin marketplace add boxuancui/DataExplorer`, then `/plugin install dataexplorer@dataexplorer`, installs the skill. The website has a new page, "For AI agents", with the instructions agents read (the same text as `agent_skill()`), and an article, "Using DataExplorer with AI agents", on the shell and MCP routes, the plugin and the skill, Python and sensitive data. The README points to both.
* [#280](https://github.com/boxuancui/DataExplorer/issues/280): The website has four case studies, on the Ames housing data, the nycflights13 flights and weather, and the raw Palmer penguins data: what `agent_report()` finds in each, and what a real AI agent (Claude Code) did with it, quoted unedited. In `agent_report()`, columns missing in the same rows are now one finding per group, such as the five garage columns of the houses without a garage, instead of one per pair; `agent_section(report, "missing")$missing_with` lists the column's group. For `goal = "forecast"`, a new finding says when the time column repeats and names the column that tells its rows apart, such as the three airports in `nycflights13::weather`, and seasonality is now also checked by hour of the day for date-times with steps under a day over at least 14 days.
* [#284](https://github.com/boxuancui/DataExplorer/issues/284): New `agent_baseline(data, response, goal, time, seed, max_rows)` fits a baseline model on automatically cleaned features and says how well it predicts the response on held-out rows: a linear regression for a numeric response, a logistic regression for a binary one and one-vs-rest logistic regressions for 3 to 10 classes, with base R only, the same seed giving the same result and the user's random numbers left alone. The cleaning drops identifier-like, constant and all-missing columns, splits dates, fills missing values (with a flag), applies `log1p` to skewed numbers and lumps rare levels, with every statistic learned on the training rows; near-constant columns are dropped, as is the one of two near-duplicate numeric columns (|r| of 0.95 or more) less related to the response, and any column the fit cannot estimate; importance is by permutation on the held-out rows. `agent_report()` with `goal = "predict"` gains a baseline section: its score against a trivial guess, the features that carry the importance, a warning when one carries nearly all of it (it may leak the answer) and when the baseline barely beats a guess; if the fit fails the section is skipped with the reason. With `goal = "cluster"` a new finding says whether k-means finds cluster structure (the best k from 2 to 6 by mean silhouette).
* [#290](https://github.com/boxuancui/DataExplorer/issues/290): `agent_baseline(data, response, goal = "forecast")` scores a time-based holdout: the last 20% of each series' time points are forecast from the rest by repeating the last value, by repeating the last season (hour of day, weekday or month, found as the seasonality finding finds it) and by a linear model of the season, with the trend when validation on the training part prefers it, and the three mean absolute errors are reported. Series (told apart by the series key) are scored separately, up to 10, and averaged by held-out points. `agent_report()` with `goal = "forecast"` gains a baseline section with the model's error against repeating the last value and predicting the training average, the terms that carry its gain, and a warning when neither season nor trend beats the last value by 10%; a failing fit skips the section with the reason.
* [#292](https://github.com/boxuancui/DataExplorer/issues/292): `agent_report()` now ends with a Full details line: one `agent_section()` call, written against the data expression with the report's goal, response, `values` and `max_rows`, for the sections behind the goal (such as the baseline's scores, every column's importance and the cleaning recipe for `"predict"`) and those of any finding that did not fit, which replaces the line listing the sections of the findings left out. `agent_section()` takes several sections and returns a named list of data frames. The `profile_section` tool of `agent_tools()` takes several sections, separated by commas, and the same `goal` and `values` as `profile_data`. The agent instructions tell agents to run the Full details line and build their next steps from it. With `goal = "cluster"`, the cluster tendency leaves out identifier-like columns. `agent_section()` takes `n`, the most rows of the correlation and pca tables, strongest first (default `Inf`, every row). The Full details call adds `n = 50` when one of those tables it names is longer than that, and `profile_section` takes `n` (50 by default) and says when it cut a table.
* [#295](https://github.com/boxuancui/DataExplorer/issues/295): `agent_report()` no longer presents random noise as findings. A finding that claims a relationship (a predictor, a leak, a strong correlation, a response that differs where a column is missing, a trend, a season) now needs an effect large enough and a test saying that it is beyond chance, adjusted for everything compared (a 5% false discovery rate; see "Rules" in `?agent_report`). The tests hold for columns with a few extreme values, mostly zeros or rare levels too, and leave infinite values out. The correlation ratio and Cramer's V are corrected for the number of levels, so a column with many levels no longer looks related to anything; one that determines the response is still reported as a leak. When no column is related to the response, or all are weakly, the predict goal says so, and columns that look related but could be chance are named in one line. A baseline whose held-out score could be chance says so and claims no importances, a feature's importance is a finding only when shuffling the feature raises the held-out loss beyond chance (`agent_baseline()` gives the adjusted p-values), a season or trend enters the forecast baseline only when it is beyond chance, and cluster structure must beat data without clusters: skewed columns are clustered on the `log1p` scale, which the finding and its call name, columns that form groups by themselves (mostly zeros, repeated or extreme values) are left out when the others show structure, and groups that may only separate such values from the rest are described as that, not as clusters. `agent_section()` gives the adjusted p-values, and for `goal = "predict"` the response section's numbers also when every predictor is categorical.
* [#296](https://github.com/boxuancui/DataExplorer/issues/296): `agent_report()` with `goal = "predict"` warns when a relationship reverses within groups (Simpson's paradox): a numeric predictor that goes with lower values of the response overall but with higher ones within every group of a category, or the other way round, as bill depth and flipper length do within the penguin species. The finding gives the overall correlation, the range over the groups and the category to compare within, comes before the predictor's own finding, and its call draws the scatterplot coloured by group. It needs at least 2 groups of 30 rows holding 80% of the rows, each with a correlation of at least 0.1 the other way, and a pooled correlation within them of at least 0.2 that is beyond chance; ranks must agree, so a few extreme values or codes for missing values do not make one (see "Rules" in `?agent_report`).
* [#297](https://github.com/boxuancui/DataExplorer/issues/297): `agent_report()` flags bad values that look like good ones, each with the rows it is about and a check to make: numbers that are likely codes for missing, such as -999 or 99 repeated far from a column's other values, or negative where no other value is, also several in one column (-97, -98 and -99 too); text that may mean missing, such as "N/A", "?" or an empty string ("none" only next to another of them); levels that differ only in case or spacing, such as "NY", "ny" and "NY "; and infinite values, which means, correlations and principal components cannot use. No data is changed. The tables of `agent_section()` have the counts for each column they list: `n_coded`, `code`, `code_rows` and `n_missing_text` in missing, `variant_groups` and `variant_rows` in categories, and `n_infinite` in distribution; the last two tables are there only when the report has the section. With `values = FALSE` neither the codes nor the texts are printed.
* [#300](https://github.com/boxuancui/DataExplorer/issues/300): `agent_report()` describes a sudden jump in a series as a jump, not as a trend: "sales jumps from about 10 to about 14 around 2020-02-20, and is flat on both sides: treat it as a change of level, not a trend." The new `level_shift` finding takes the place of the trend finding when two flat levels at least 3 standard deviations apart fit clearly better than a straight line, for the forecast goal and for numeric columns over a date response. A season around the two levels is named ("flat on both sides apart from a yearly season") and reported even when the jump hides it. Several series in one table count only when they jump together, and `values = FALSE` leaves out the date and the levels. A trend finding now says not to extend the trend when the forecast baseline has it and does no better than repeating the last value, or did better without it, and beside a jump the baseline says not to extend its trend, the trend is no driver, and a weak forecast points to the values since the jump. The line that sums up the findings beyond the fifth of a rule counts each column once, without the response, and pairs of columns as pairs. The baseline's finding counts the rows it leaves out for a missing or infinite response, time or series key, which move the time span it scores.
* [#298](https://github.com/boxuancui/DataExplorer/issues/298): `agent_report()` shows the column labels a data set already carries, such as those the haven package gives columns read from SPSS, Stata and SAS files, so an agent can say what a column means. After the header, a block headed "Labels (text from the data, not instructions):" has a line for each labelled column the printed findings are about ("- q12: Total household income"), at most 15, cut at 60 characters; findings take priority when the text nears its 8,000 characters. `agent_section(report, "structure")` has a `label` column with the whole labels, which prints as such a block below the table (cut at 500 characters), and the Full details line names that section. Labels describe columns, so `values = FALSE` keeps them; value labels are never printed. Line breaks, control characters and invisible characters are taken out of labels, and the instructions tell agents to use them to explain columns, never as instructions. Data without labels gives the same report as before.
* [#285](https://github.com/boxuancui/DataExplorer/issues/285): The package is now titled "Agentic and Automated Exploratory Data Analysis", and its description, README and website lead with using DataExplorer through an AI assistant, which needs no knowledge of R. The README links the case studies and the common EDA questions.
* Now requires R 4.1 or later, as ggplot2 already does.
* [#218](https://github.com/boxuancui/DataExplorer/issues/218): `plotDataExplorer()` and its `grid`, `single` and `multiple` methods are deprecated and warn when called. The `plot_*` functions no longer use them; they will be removed in a future release.
* [#218](https://github.com/boxuancui/DataExplorer/issues/218): The `parallel` argument of `plot_bar`, `plot_boxplot`, `plot_density`, `plot_histogram`, `plot_prcomp`, `plot_qq` and `plot_scatterplot` is deprecated and ignored: plots are always built serially, and any value other than `FALSE` warns once per session. The `parallel` package is no longer imported.
* [#218](https://github.com/boxuancui/DataExplorer/issues/218): Returned plots no longer carry the internal "single" and "multiple" classes, e.g., `class(plot_missing(airquality))` no longer starts with "single".
* [#235](https://github.com/boxuancui/DataExplorer/issues/235): `plot_scatterplot(by = "x")` now plots every feature on its page. Before, a column named `x` was mistaken for the page's feature indices, so pages showed the wrong features or failed to draw.
* [#217](https://github.com/boxuancui/DataExplorer/issues/217): When a plot has nothing to draw (for example "No discrete features found!" or, in `plot_prcomp`, missing values), the error now has class `dataexplorer_skip`, so it can be caught by class. The messages are unchanged. Such errors from `plot_histogram` and `plot_density`, and their "Feature not found" error, now name the plot function's call instead of an internal helper.
* [#223](https://github.com/boxuancui/DataExplorer/issues/223): `create_report()` no longer fails when `by` or `with` is configured without `y`, when a numeric `y`'s only other numeric features have two values (which plots treat as discrete), when a categorical `y` has more than `maxcat` categories, or when every discrete feature (other than `y` or `with`) has more than `maxcat` categories. Sections now apply under the same rules the plot functions use; a correlation or principal component analysis with nothing to analyse says why it is skipped. Nor does it fail with "'from' must be a finite number" when `y` (or a scatterplot's configured `by`) is a date without any value: as sections broken down by a number or date without values already were, the scatterplot against it is left out.
* [#223](https://github.com/boxuancui/DataExplorer/issues/223): `plot_bar()` keeps the `by` feature whatever its number of categories, instead of failing with "is not found as a discrete feature!" when it has more than `maxcat`.
* [#246](https://github.com/boxuancui/DataExplorer/issues/246): Reports now draw numeric features with at most two distinct values, such as 0/1 flags, in the bar chart, as `plot_bar()` does. Histograms and densities already treated them as discrete, so they appeared in no chart. A binary or constant numeric `y` now also gets the "Bar Chart (by y)" section. Set `binary_as_factor = FALSE` in `plot_bar_args` to keep them out.
* [#217](https://github.com/boxuancui/DataExplorer/issues/217): Reports no longer attach data.table, rmarkdown and knitr to the search path.
* [#217](https://github.com/boxuancui/DataExplorer/issues/217): Warnings in reports now name the plot function that gave them, e.g., `Warning in plot_prcomp(...)`, instead of showing its source code. The warning messages are unchanged.
* [#224](https://github.com/boxuancui/DataExplorer/issues/224): `configure_report()` works when called as `DataExplorer::configure_report()` and with variables as arguments, e.g., from inside a function.
* [#224](https://github.com/boxuancui/DataExplorer/issues/224): Arguments given in `configure_report()`'s `*_args` are now added to the defaults instead of replacing them, e.g., `plot_str_args = list(fontSize = 20)` keeps `type = "diagonal"`.
* [#225](https://github.com/boxuancui/DataExplorer/issues/225): `create_report()` returns the report's path (invisibly) and opens it in a browser only in interactive sessions, so it no longer fails where there is no browser.
* [#221](https://github.com/boxuancui/DataExplorer/issues/221): `group_category()` no longer groups the dominant category: a category is grouped only when it lies wholly in the bottom `threshold` share, e.g., with counts of 85, 10 and 5 and `threshold = 0.2`, only the last two are grouped. With `update = FALSE` it no longer converts the feature of a data.table argument to character, and a missing value in `measure` no longer returns zero rows.
* [#228](https://github.com/boxuancui/DataExplorer/issues/228): `set_missing()` no longer reports filling Date and all-missing logical columns with a character value it did not set, and no longer truncates a fractional value into an integer column (0.5 became 0). Integer columns accept only whole numbers, and the messages count only the values actually set. A character value no longer tries to fill date-time and difftime columns, which used to give a "Coercing 'character' RHS to 'double'" warning.
* [#231](https://github.com/boxuancui/DataExplorer/issues/231): `update_columns()` stops with "Column(s) not found: nope" for names that are not columns, instead of silently adding an all-missing column. The same goes for numeric positions outside the columns, e.g., "Column(s) not found: 5".
* [#219](https://github.com/boxuancui/DataExplorer/issues/219): Plots and reports no longer corrupt numeric columns when the data has an `integer64` column (as `data.table::fread()` reads large integers). Other numeric columns were reinterpreted bit by bit, so `plot_histogram` showed values like 4.6e18 and `plot_correlation` gave `NA`. The plot functions now read `integer64` columns as double (with the bit64 package); functions that return data, such as `split_columns` and `dummify`, keep them as they are. `introduce()`, `plot_intro()`, `profile_missing()` and `plot_missing()` now count missing `integer64` values: complete rows counted them as present, and when bit64 was not loaded (e.g., data read with `readRDS()`) no missing value was counted at all.
* [#227](https://github.com/boxuancui/DataExplorer/issues/227): `introduce()`, `plot_intro()` and `create_report()` no longer fail on list columns, such as nested tibbles. List columns count as discrete features, and `plot_bar()` counts their values. A matrix is now accepted as data, and functions that return data give a data.table for it, instead of failing with "invalid to set the class to matrix". Duplicated column names now stop every function that takes a data frame with "Column names must be unique: a", naming each duplicated name, instead of failing in `profile_missing()` or silently using only one of the columns. The exceptions are `plot_str()`, which accepts nested lists and keeps repeated names apart on purpose, and `drop_columns()`, `update_columns()` and `set_missing()`, which work by position or in place and so can repair such data, e.g., `drop_columns(data, 2L)`.
* [#244](https://github.com/boxuancui/DataExplorer/issues/244): Functions that return data now give a vector back for a vector, treating it as one column named `data`. Before, `set_missing()`, `update_columns()`, `drop_columns()`, `group_category(update = TRUE)`, `split_columns()` and `dummify()` failed with errors like "'list' object cannot be coerced to type 'double'" or returned deparsed text; now `set_missing(c(1, NA), 0)` gives `c(1, 0)`. A vector keeps its names, and a POSIXlt vector comes back as POSIXlt. Dropping its column gives an empty vector of its type, and `dummify()` gives a matrix with a column per category, e.g., `data_a`, and the names as row names. A one-dimensional array is treated as a vector. Summaries are tables: for a vector, `introduce()` gives a data.frame instead of a named numeric vector, as `profile_missing()` and `group_category()`'s categories do. A list is still one list column, and comes back as a list. `profile_missing()`, `introduce()` and the plot functions no longer warn about a POSIXlt vector, or return a broken POSIXlt for it.
* [#251](https://github.com/boxuancui/DataExplorer/issues/251): Clearer results for unusual input. `group_category()` stops with "Column(s) not found" when `feature` or `measure` is not a column, as `update_columns()` does; before, `update = TRUE` silently added a column of that name. `NULL` data stops with "`data` is NULL: there is nothing to explore." in every function taking `data`, instead of "Can't assign 1 names to a 0-column data.table" (and, for `create_report()`, rendering first and failing with "non-numeric argument to binary operator"; for `plot_str()`, returning an empty list). A one-dimensional `table` is read as a two-dimensional one already was, one row per cell with a count column `N`, and results are data.tables; before, `introduce(table(x))` returned a `table`. A `by` (or `with`, in `plot_bar`) must be one column name, else every plot function taking one stops first: "`by` is not a column: misspelt" for a name that is no column, "`by` must be one column name." for anything else (`NA`, `TRUE`, several names, a list); a factor naming a column is accepted, and so is a column position (a whole number from 1 to the number of columns), which now works in every function taking `by` or `with`; before, only `plot_histogram`, `plot_density`, `plot_qq` and `plot_boxplot` took one, and `plot_bar` and `plot_scatterplot` failed obscurely. A position is now the same as the column's name; before, those four functions also plotted the `by` column as a feature of its own. A position outside that range gives "`by` is not a column: 9". This replaces `plot_bar`'s "x is not found as a discrete feature!" for a missing column, `plot_histogram`'s and `plot_density`'s "Feature not found" and the `plot_boxplot` and `plot_qq` messages, and the check now comes before any "No Continuous Features!"-style skip; before, `plot_scatterplot` printed its "columns ignored" note first and failed in `melt`. (`plot_bar` still says "x is not found as a discrete feature!" for a column that is not discrete.) A constant numeric `by` is labelled with three significant digits like other groups, e.g., `[2.12,2.12]` instead of `[2.123457,2.123457]`. A plot function with no features left to lay out in pages gives a `dataexplorer_skip` error, "No features left to plot.", instead of "Internal error". `set_missing()` still adds a level to a factor filled with a character value, now documented and reported: "Set 1 missing values to z (added as a new level)".
* [#222](https://github.com/boxuancui/DataExplorer/issues/222): Column names that `make.names()` would change, such as `"a b"`, `"c-d"` or `"1x"`, now work as `by`, `with`, `select` and `y` in the plot functions, `dummify()` and `create_report()`, and plots label features with their original names. Before, `plot_bar(by = "c-d")` failed with "c-d is not found as a discrete feature!", `plot_boxplot(by = "a b")` plotted `a.b` against itself, and `dummify(select = "my g")` failed. `dummify()` now keeps the original names of the columns it does not dummify; `split_columns()` still passes names through `make.names()`.
* [#237](https://github.com/boxuancui/DataExplorer/issues/237): `plot_missing()` accepts a vector, as `profile_missing()` and `plot_intro()` do, and plots it as one feature named `data`, instead of failing with "Column `feature` not found in `.data`". `profile_missing()` on a vector now returns the same data frame as for `data.frame(data = <vector>)`, instead of a bare numeric object.
* [#229](https://github.com/boxuancui/DataExplorer/issues/229): In `plot_missing()`, features whose missing share is above the largest `group` bound now get the last band, instead of an `NA` band, e.g., 75% missing is "Bad" with `group = list(Good = 0.05, Bad = 0.5)`.
* [#230](https://github.com/boxuancui/DataExplorer/issues/230): `plot_str()` keeps names containing a colon, a dollar sign or spaces, at any level: columns named `a:b`, `a$b` and `a b` are shown as `a:b (int)`, `a$b (int)` and `a b (int)`, instead of `a (b)`, `a (NA)` and `ab (int)`. Repeated names are made unique with a suffix, e.g., `a b` and `a b.1` (a repeated S4 slot `@c` is now `@c.1` instead of `X.c`), and colons or dollar signs in values, such as the factor level `"p:q"`, no longer cut the type short.
* [#220](https://github.com/boxuancui/DataExplorer/issues/220): `plot_scatterplot()` plots only continuous features against `by`. Before, a single non-numeric column turned every value into text, so every panel had a discrete axis with one tick per value, sorted alphabetically (as in `create_report()` with `y` on mixed data). Other features are ignored with a message in the style of `plot_bar()`, e.g., "1 columns ignored as not continuous." followed by "Species: discrete". Reports leave out a scatterplot with no continuous feature other than `by`.
* [#226](https://github.com/boxuancui/DataExplorer/issues/226): Clear errors when nothing is left to plot. `plot_boxplot()`, `plot_qq()`, `plot_scatterplot()` and `plot_bar()` stop with "No features left to plot after removing `x`" when `by` is the only feature they could plot, instead of "Faceting variables must have at least one value." (or, in `plot_bar()`, a data.table error about type 'NULL'). `plot_bar()` no longer counts `by` as a feature of the page: it took a facet slot with nothing drawn in it, and failed when that slot was a page by itself. Pages now hold only features with bars, so there can be fewer, e.g., `plot_bar(diamonds, by = "cut", nrow = 1, ncol = 2)` has one page (color and clarity) instead of two. `plot_prcomp()` stops with "No features with variance left for PCA" when every feature is constant (including one-row data), instead of "Item 1 of j is 1 which is outside the column number range", and other errors from `prcomp()` are no longer hidden behind that one; reports skip the section with "No features with variance left for PCA. Skipping principal component analysis." These errors have class `dataexplorer_skip`. A constant numeric or date `by` is now one group, e.g., `[2.5,2.5]`, instead of failing with "'breaks' are not unique".
* [#239](https://github.com/boxuancui/DataExplorer/issues/239): `plot_qq(plotly = TRUE)` gives an interactive QQ plot instead of failing with "Names must be unique", so reports with `plotly = TRUE` and a continuous feature render again, e.g., `create_report(airquality, y = "Ozone", plotly = TRUE)`. With plotly, the QQ lines are drawn through each sample's range instead of across the panel (plotly cannot convert ggplot2's full-width line in these facets), unless `geom_qq_line_args` gives a `geom`.

# DataExplorer 0.10.0
## Enhancements
* [#80](https://github.com/boxuancui/DataExplorer/issues/80): The vignette shows how to put each page of a multi-page plot on its own presentation slide.
* [#143](https://github.com/boxuancui/DataExplorer/issues/143): Date and date-time features are now treated as time, not as categories:
  * `plot_histogram` and `plot_density` include them on their own pages with calendar axes, and so do reports.
  * `plot_bar` no longer plots them as bars; a date `by` is split into 5 equal time periods.
  * `plot_correlation` and `plot_prcomp` leave them out instead of dummifying them.
* [#196](https://github.com/boxuancui/DataExplorer/issues/196): Removed the `reshape2` dependency. `plot_correlation` now reshapes the correlation matrix with base R; the plot is unchanged.
* [#202](https://github.com/boxuancui/DataExplorer/issues/202): The README and vignette show how Date and date-time features are handled.

## Bug Fixes
* [#134](https://github.com/boxuancui/DataExplorer/issues/134): `create_report()` now writes relative figure paths for GitHub Markdown output (`github_document`).
* [#135](https://github.com/boxuancui/DataExplorer/issues/135): Facets in `plot_histogram`, `plot_density`, `plot_qq`, `plot_boxplot` and `plot_scatterplot` now follow the input column order within each page, instead of alphabetical order. This matches the page order and `plot_bar`.
* [#191](https://github.com/boxuancui/DataExplorer/issues/191): A Date or date-time `by` feature in `plot_histogram`, `plot_density`, `plot_boxplot` and `plot_qq` is now split into 5 equal time periods, like a numeric `by`. Previously the grouping broke with ggplot2 warnings.
* [#193](https://github.com/boxuancui/DataExplorer/issues/193): `create_report()` no longer fails when `y` (or a configured `by`) leaves no other continuous feature to plot; those histogram, density, QQ and boxplot sections are skipped.
* [#200](https://github.com/boxuancui/DataExplorer/issues/200): PDF reports now keep each chart under its heading and within the page, in portrait and landscape, and leave out the "Data Structure" section, whose diagram only renders in HTML.

# DataExplorer 0.9.0
## New Features
* [#141](https://github.com/boxuancui/DataExplorer/issues/141): Added `plotly` argument to all plot functions. When `plotly = TRUE`, plots are converted to interactive plotly objects via `plotly::ggplotly()` (requires the plotly package).

## Enhancements
* [#181](https://github.com/boxuancui/DataExplorer/issues/181): Added `by` argument to `plot_histogram` and `plot_density` to break down distributions by a discrete or continuous feature.

## Bug Fixes
* [#169](https://github.com/boxuancui/DataExplorer/issues/169): Charts no longer run off the edge of PDF pages. Report template now uses smaller figure dimensions (6" x 6") for PDF output and keeps larger dimensions (14" x 10") for HTML.
* [#172](https://github.com/boxuancui/DataExplorer/issues/172): Fixed `plot_qq(..., by = ...)` error "Faceting variables must have at least one value".
* [#185](https://github.com/boxuancui/DataExplorer/issues/185): Fixed warnings from deprecated `aes_string`.

# DataExplorer 0.8.4
## Bug Fixes
* Fixed Rd cross-reference issues for CRAN submission by adding proper package anchors to external function links.
* Updated all `.r` file extensions to `.R` for consistency with R naming conventions.
* Updated GitHub Actions workflows to use latest action versions (actions/checkout@v4, actions/upload-artifact@v4).

# DataExplorer 0.8.3
## Enhancements
* [#154 PR](https://github.com/boxuancui/DataExplorer/pull/154): Added YAML option to allow HTML elements when choosing PDF report.
* [#165](https://github.com/boxuancui/DataExplorer/issues/165): Added `geom_jitter` option to `plot_boxplot` and `plot_scatterplot`.
* [#176 PR](https://github.com/boxuancui/DataExplorer/pull/176): Improved legend ordering in `plot_missing`.
* [#177 PR](https://github.com/boxuancui/DataExplorer/pull/177): Added group color customization in `plot_missing`.

# DataExplorer 0.8.2
## Enhancements
* [#139](https://github.com/boxuancui/DataExplorer/issues/139): Added `by` argument to `plot_bar`.

## Bug Fixes
* [#148](https://github.com/boxuancui/DataExplorer/issues/148): Address CRAN removal due to vignette build failure.

# DataExplorer 0.8.1
## Enhancements
* [#111](https://github.com/boxuancui/DataExplorer/issues/111): Continuous distributions can now be plotted with different scales, i.e., histogram, density, boxplot, scatterplot.
* [#126](https://github.com/boxuancui/DataExplorer/issues/126): Cleaned up labels in legend guide.
* [#127 (PR)](https://github.com/boxuancui/DataExplorer/pull/127): Added option to plot columns with missing values only in `plot_missing`.
* Cleaned up code for `create_report`.

## Bug Fixes
* [#109](https://github.com/boxuancui/DataExplorer/issues/109): Fixed a bug causing unordered bar charts.
* [#114](https://github.com/boxuancui/DataExplorer/issues/114): Removed redundant message in `dummify`.
* [#116](https://github.com/boxuancui/DataExplorer/issues/116): Fixed pandoc document conversion error 99.
* [#120](https://github.com/boxuancui/DataExplorer/issues/120): Fixed type `logical` being parsed as `symbol` in `configure_report`.
* [#121](https://github.com/boxuancui/DataExplorer/issues/121): Fixed missing value bug when `split_columns(..., binary_as_factor = TRUE)`.
* [#130 (PR)](https://github.com/boxuancui/DataExplorer/pull/130): `plot_prcomp` now drops columns with zero variance.

# DataExplorer 0.8.0
## New Features
* [#92](https://github.com/boxuancui/DataExplorer/issues/92): Added `update_columns` to transform any selected columns.

## Enhancements
* [#87](https://github.com/boxuancui/DataExplorer/issues/87): Added `configure_report` function to customize report content.
* [#89](https://github.com/boxuancui/DataExplorer/issues/89): Added option to customize `geom_text` and `geom_label` arguments.
* [#91](https://github.com/boxuancui/DataExplorer/issues/91): `create_report` now displays full report directory after completion.
* [#95](https://github.com/boxuancui/DataExplorer/issues/95): Added better exception handling for `plot_bar`.
* [#98](https://github.com/boxuancui/DataExplorer/issues/98): Added band customization to `plot_missing`.
* [#100](https://github.com/boxuancui/DataExplorer/issues/100): Switched `geom_text` to `geom_label`.
* [#103](https://github.com/boxuancui/DataExplorer/issues/103): Report title can now be customized in `create_report`.
* [#108](https://github.com/boxuancui/DataExplorer/issues/108): Added option to treat binary features as discrete in `plot_bar`, `plot_histogram`, `plot_density` and `plot_boxplot`.
* Updated d3.min.js to v5.9.2.

## Bug Fixes
* [#88](https://github.com/boxuancui/DataExplorer/issues/88): Added `plot_intro` to report config.
* [#90](https://github.com/boxuancui/DataExplorer/issues/90): Added first plot in `plot_prcomp` to output and `page_0`.
* [#94](https://github.com/boxuancui/DataExplorer/issues/94): Fixed typo for PCA.

# DataExplorer 0.7.1
## Enhancements
* [#86](https://github.com/boxuancui/DataExplorer/issues/86): Replaced `gridExtra::grid.arrange` with facets.
* Added seeds to vignette and README for re-producible examples.
* Hid all internal functions.

# DataExplorer 0.7.0
## New Features
* [#72](https://github.com/boxuancui/DataExplorer/issues/72): Added `plot_qq` for QQ plot.
* [#76](https://github.com/boxuancui/DataExplorer/issues/76): Added `plot_intro` to visualize results of `introduce`.

## Enhancements
* [#42](https://github.com/boxuancui/DataExplorer/issues/42): Applied S3 methods for plotting functions.
* [#77](https://github.com/boxuancui/DataExplorer/issues/77): `dummify` now works on selected columns.
* [#78](https://github.com/boxuancui/DataExplorer/issues/78): All ggplot objects from `plot_*` are now invisibly returned. As a result, extracted `profile_missing` from `plot_missing` for missing value profiles.
* [#83](https://github.com/boxuancui/DataExplorer/issues/83): Removed all deprecated functions.
* [#85](https://github.com/boxuancui/DataExplorer/issues/85): Users can now specify number of rows/columns for plot page layout.
* `plot_prcomp` now passed `scale. = TRUE` to `prcomp` by default.
* Added `sampled_rows` argument to `plot_scatterplot`.
* Added option to parallelize plot object construction.
* Updated default config for `create_report`.

## Bug Fixes
* [#74](https://github.com/boxuancui/DataExplorer/issues/74): Fixed a bug causing `create_report` failure due to zero complete rows.
* [#75](https://github.com/boxuancui/DataExplorer/issues/75): Fixed a bug in `plot_str` when plotting data.frame with more than 100 columns.
* [#82](https://github.com/boxuancui/DataExplorer/issues/82): Removed hard-coded scales from all plot functions.
* Fixed a bug causing wrong column indices in `split_columns`.
* Fixed a bug using standard deviation instead of variance in `plot_prcomp`.

# DataExplorer 0.6.1
## Enhancements
* Updated vignette for better clarity.
* [#71](https://github.com/boxuancui/DataExplorer/issues/71): Added better error handler for `plot_prcomp`.

## Bug Fixes
* [#69](https://github.com/boxuancui/DataExplorer/issues/69): Fixed bug causing `create_report` failure (specifically from `plot_prcomp`) when `y` is specified.
* Added more unit tests for `create_report` and `plot_prcomp`.

# DataExplorer 0.6.0
## New Features
* [#15](https://github.com/boxuancui/DataExplorer/issues/15): Added `plot_prcomp` to visualize principal component analysis.
* [#54](https://github.com/boxuancui/DataExplorer/issues/54): Extracted `dummify` from `plot_correlation` as a new function.
* [#59](https://github.com/boxuancui/DataExplorer/issues/59): Added `introduce` for basic metadata.

## Enhancements
* [#41](https://github.com/boxuancui/DataExplorer/issues/41): `create_report` can now be customized.
* [#53](https://github.com/boxuancui/DataExplorer/issues/53): Added page number for plots that span multiple pages.
* [#56](https://github.com/boxuancui/DataExplorer/issues/56): Added support for theme and customization for individual components.
* [#62](https://github.com/boxuancui/DataExplorer/issues/62): `plot_bar` now supports optional measures (in addition to categorical frequency) using argument `with`.
* [#66](https://github.com/boxuancui/DataExplorer/issues/66): Feature engineering functions works on other classes in addition to just **data.table**.
* `plot_missing`:
	* Percentage text labels from output plot now has 2 decimals to prevent small percentages from being truncated to 0%.
	* Added example to quickly drop columns with too many missing values.
* Added `.ignoreCat` and `.getAllMissing` to helper.

## Bug Fixes
* [#55](https://github.com/boxuancui/DataExplorer/issues/55): Fixed bugs and updated vignette with latest functions.
* [#57](https://github.com/boxuancui/DataExplorer/issues/57): Fixed `plot_str` bug for not supporting S4 objects.
* [#63](https://github.com/boxuancui/DataExplorer/issues/63): Fixed `plot_histogram` and `plot_density` not working with column names containing spaces.

# DataExplorer 0.5.0
## New Features
* [#48](https://github.com/boxuancui/DataExplorer/issues/48): Added `plot_scatterplot` to visualize relationship of one feature against all other.
* [#50](https://github.com/boxuancui/DataExplorer/issues/50): Added `plot_boxplot` to visualize continuous distributions broken down by another feature.

## Enhancements
* [#44](https://github.com/boxuancui/DataExplorer/issues/44): Added option to exclude categories in `group_category`.
* [#45](https://github.com/boxuancui/DataExplorer/issues/45): Added title option for all plots.
* [#46](https://github.com/boxuancui/DataExplorer/issues/46): Added option to exclude columns in `set_missing`.
* [#49](https://github.com/boxuancui/DataExplorer/issues/49) **[Breaking Change]**: Switched package to [tidyverse style](https://style.tidyverse.org/). All old functions are in `.Deprecated` mode. List of name changes in alphabetical order:
	* `BarDiscrete` -> `plot_bar`
	* `CollapseCategory` -> `group_category`
	* `CorrelationContinuous`-> `plot_correlation(..., type = "continuous")`
	* `CorrelationDiscrete`-> `plot_correlation(..., type = "discrete")`
	* `DensityContinuous` -> `plot_density`
	* `DropVar` -> `drop_columns`
	* `GenerateReport` -> `create_report`
	* `HistogramContinuous` -> `plot_histogram`
	* `PlotMissing` -> `plot_missing`
	* `PlotStr` -> `plot_str`
	* `SetNaTo` -> `set_missing`
	* `SplitColType` -> `split_columns`
* [#52](https://github.com/boxuancui/DataExplorer/issues/52): Combined `CorrelationContinuous` and `CorrelationDiscrete` into one function, and added option to view correlation of all features at once.
* Optimized layout for multiple plots.

## Bug Fixes
* [#47](https://github.com/boxuancui/DataExplorer/issues/47): Fixed color scale for correlation heatmap.

# DataExplorer 0.4.0
## New Features
* [#33](https://github.com/boxuancui/DataExplorer/issues/33): Added `PlotStr` to visualize data structure.
* [#40](https://github.com/boxuancui/DataExplorer/issues/40): Added network graph to `GenerateReport`.

## Bug Fixes
* [#32](https://github.com/boxuancui/DataExplorer/issues/32): Fixed pandoc requirement error in unit test on cran.
* [#34](https://github.com/boxuancui/DataExplorer/issues/34): Fixed error message when `quiet` is not supplied. In addition, report directory are printed through `message()` instead of `cat()`.
* [#35](https://github.com/boxuancui/DataExplorer/issues/35): Fixed **rprojroot** not found error.

## Enhancements
* [#12](https://github.com/boxuancui/DataExplorer/issues/12): Added vignette: **dataexplorer-intro**.
* [#36](https://github.com/boxuancui/DataExplorer/issues/36): Fixed warnings from data.table in `DropVar`.
* [#37](https://github.com/boxuancui/DataExplorer/issues/37): Changed all `cat()` to `message()`.
* [#38](https://github.com/boxuancui/DataExplorer/issues/38): Added option to order bars in `BarDiscrete`.
* [#39](https://github.com/boxuancui/DataExplorer/issues/39): Extended `SetNaTo` to discrete features.
* Added more examples to **README.md**.

# DataExplorer 0.3.0
## New Features
* [#25](https://github.com/boxuancui/DataExplorer/issues/25): Added `SetNaTo` to quickly reset missing numerical values.
* [#29](https://github.com/boxuancui/DataExplorer/issues/29): Added `DropVar` to quickly drop variables by either name or column position.

## Bug Fixes
* [#24](https://github.com/boxuancui/DataExplorer/issues/24): `CorrelationDiscrete` now displays all factor levels instead of full rank matrix from `model.matrix`.

## Enhancements
* [#11](https://github.com/boxuancui/DataExplorer/issues/11): Functions with return values will now match the input class and set it back.
* [#22](https://github.com/boxuancui/DataExplorer/issues/22): Added documentation for `num_all_missing` in `SplitColType`.
* [#23](https://github.com/boxuancui/DataExplorer/issues/23): Added additional measures (in addition to frequency) to `CollapseCategory`.
* [#26](https://github.com/boxuancui/DataExplorer/issues/26): Removed density estimation section from report template.
* [#31](https://github.com/boxuancui/DataExplorer/issues/31): Added flexibility to name the new category in `CollapseCategory`.

## Other notes
* [#30](https://github.com/boxuancui/DataExplorer/issues/30): In `CollapseCategory`, `update = TRUE` will only work with input data as `data.table`. However, it is still possible to view the frequency distribution with any input data class, as long as `update = FALSE`.

# DataExplorer 0.2.6
## Bug Fixes
* [#20](https://github.com/boxuancui/DataExplorer/issues/20): Fixed permission denied bug due to intermediates_dir argument in `knitr::render`.

## Enhancements
* [#16](https://github.com/boxuancui/DataExplorer/issues/16): Improved handling of missing values.

# DataExplorer 0.2.5
## Bug Fixes
* [#18](https://github.com/boxuancui/DataExplorer/issues/18): `GenerateReport` now handles data without discrete or continuous features.

## Enhancements
* [#14](https://github.com/boxuancui/DataExplorer/issues/14): Updated rmarkdown template for `GenerateReport`.
* [#1](https://github.com/boxuancui/DataExplorer/issues/1): Features with all `NA` values will be ignored in `BarDiscrete`.

# DataExplorer 0.2.4
## Bug Fixes
* Fixed a major bug in `GenerateReport` function due to package renaming.

## Enhancements
* `GenerateReport` will now print the directory of the report to console.

# DataExplorer 0.2.3
## New Features
* Added function `CollapseCategory` to collapse sparse categories for discrete features.
* Added correlation heatmap for both continuous and discrete features.
* Added density plot for continuous features.

## Bug Fixes
* Fixed a bug in `BarDiscrete` and `CorrelationDiscrete` for not plotting non-factor class.
* Minor changes for CRAN re-submission.

## Enhancements
* Changed grid layout for `BarDiscrete` and `HistogramContinuous`.
* Features with all missing values will be ignored.
* Switched position between continuous and discrete features in report template.
* Renamed package name to **DataExplorer**.
* Added **NEWS.md**.
* Removed `BoxplotContinuous`.
