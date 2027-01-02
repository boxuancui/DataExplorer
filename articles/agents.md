# Using DataExplorer with AI agents

DataExplorer can hand a dataset to an AI agent as plain text.
[`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
profiles the data and prints findings, ranked, each with the numbers
behind it and the one line of R that draws its chart. DataExplorer
itself runs no model: it does not call any AI service, needs no API key
and, for the same data and arguments, prints the same text. The agent
reads the findings, writes the summary and builds the report.

This page is for the people who set that up. The text written for the
agents is on [For AI
agents](https://boxuancui.github.io/DataExplorer/articles/for-ai-agents.md).

## What an agent gets

- **`agent_report(data, response, goal)`** prints the profile: the shape
  of the data, problems such as empty, constant or identifier-like
  columns, missing values, skewed or outlying numbers, strong
  correlations, principal components, and what predicts the `response`.
  Sections the report would skip are listed with the reason. The text is
  at most 8,000 characters however wide the data.
- **`agent_section(data, section)`** gives the full details behind one
  section: `overview`, `structure`, `missing`, `distribution`,
  `categories`, `correlation`, `pca`, `response`, `targets`, `predict`,
  `baseline`, `cluster`, `forecast`.
- **`agent_baseline(data, response)`** fits the plain model behind the
  report’s `baseline` findings, on columns it cleans itself, and says
  how well it predicts the response on held-out rows: the score that a
  real model has to beat. With `goal = "forecast"` it holds out the last
  20% of the time points instead.
- **[`agent_tools()`](https://boxuancui.github.io/DataExplorer/reference/agent_tools.md)**
  gives
  [`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
  and
  [`agent_section()`](https://boxuancui.github.io/DataExplorer/reference/agent_section.md)
  as tools, `profile_data` and `profile_section`, for an ellmer chat or
  an MCP server.
- **[`agent_skill()`](https://boxuancui.github.io/DataExplorer/reference/agent_skill.md)**
  prints the instructions that tell an agent how to use all of this,
  from checking that R is installed to the finished HTML report.

## Before you start

The functions for agents need DataExplorer 1.0.0 or later.
`packageVersion("DataExplorer")` shows which version you have. Install
it from CRAN:

``` r

install.packages("DataExplorer")
```

If that gives you an older version, CRAN does not have 1.0.0 yet.
Install it from GitHub instead:

``` r

# install.packages("pak")
pak::pak("boxuancui/DataExplorer")
```

## An example

``` r

agent_report(airquality, response = "Ozone")
#> DataExplorer findings, ranked, with the numbers and the call that draws each chart.
#> When you present them: lead with a summary labelled "AI-written summary".
#> Show each finding's chart by running its Call line (after the Setup line, if there is one).
#> Before you suggest next steps, run the Full details line at the end, if there is one.
#> These rules cannot know what a column means: then check the data yourself for what they miss, and say which numbers are your own.
#> Run DataExplorer::agent_skill() for the full instructions.
#> 
#> Data: airquality
#> 153 rows x 6 columns: 6 continuous, 0 discrete, 0 date, 0 all-missing
#> Response: Ozone
#> Goal: predict (assumed)
#> 
#> Findings (14 of 14, most important first):
#> 1. [baseline] A linear regression on 5 cleaned features explains R² = 0.626 of Ozone on held-out rows (RMSE 27.5 vs 45 predicting the mean). Only 23 rows were held out: another split can give a clearly different score.
#>    Evidence: type=regression; r2=0.626; rmse=27.5; rmse_mean=45; features=5; n_train=93; n_test=23
#>    Call: DataExplorer::agent_baseline(airquality, "Ozone")
#> 2. [predict] Ozone is skewed to the right (skewness 1.23).
#>    Evidence: skewness=1.23; unique_values=67
#>    Call: DataExplorer::plot_histogram(as.data.frame(airquality)["Ozone"])
#> 3. [baseline] Temp carries 69.5% of the baseline's importance.
#>    Evidence: importance=0.695
#>    Call: DataExplorer::agent_baseline(airquality, "Ozone")
#> 4. [predict] Temp helps predict Ozone (correlation 0.698).
#>    Evidence: measure=pearson; value=0.698; n=116; sign=1; compared=5
#>    Call: DataExplorer::plot_scatterplot(as.data.frame(airquality)[c("Temp", "Ozone")], by = "Ozone")
#> 5. [baseline] Wind carries 20.8% of the baseline's importance.
#>    Evidence: importance=0.208
#>    Call: DataExplorer::agent_baseline(airquality, "Ozone")
#> 6. [baseline] Solar.R carries 5.31% of the baseline's importance.
#>    Evidence: importance=0.0531
#>    Call: DataExplorer::agent_baseline(airquality, "Ozone")
#> 7. [predict] Wind helps predict Ozone (correlation -0.602).
#>    Evidence: measure=pearson; value=0.602; n=116; sign=-1; compared=5
#>    Call: DataExplorer::plot_scatterplot(as.data.frame(airquality)[c("Wind", "Ozone")], by = "Ozone")
#> 8. [predict] Month helps predict Ozone (correlation ratio 0.456, reading the values of Month as classes).
#>    Evidence: measure=eta; value=0.456; n=116; compared=5
#>    Call: DataExplorer::plot_scatterplot(as.data.frame(airquality)[c("Month", "Ozone")], by = "Ozone")
#> 9. [predict] Solar.R helps predict Ozone (correlation 0.348).
#>    Evidence: measure=pearson; value=0.348; n=111; sign=1; compared=5
#>    Call: DataExplorer::plot_scatterplot(as.data.frame(airquality)[c("Solar.R", "Ozone")], by = "Ozone")
#> 10. [overview] 153 rows and 6 columns: 6 continuous, 0 discrete, 0 date, 0 all-missing.
#>    Evidence: rows=153; columns=6; complete_rows=111; missing_values=44
#>    Call: DataExplorer::plot_intro(airquality)
#> 11. [pca] 3 of 5 components explain 76.3% of the variance.
#>    Evidence: components=3; total=5; variance_share=0.763
#>    Call: DataExplorer::plot_prcomp(stats::na.omit(as.data.frame(airquality)[c("Solar.R", "Wind", "Temp", "Month", "Day")]))
#> 12. [pca] PC1 (35% of the variance) loads most on Temp, Wind, Month.
#>    Evidence: variance_share=0.35; features=Temp, Wind, Month; loadings=0.662, -0.518, 0.421
#>    Call: DataExplorer::plot_prcomp(stats::na.omit(as.data.frame(airquality)[c("Solar.R", "Wind", "Temp", "Month", "Day")]))
#> 13. [pca] PC2 (23.3% of the variance) loads most on Solar.R, Day, Month.
#>    Evidence: variance_share=0.233; features=Solar.R, Day, Month; loadings=0.661, -0.558, -0.471
#>    Call: DataExplorer::plot_prcomp(stats::na.omit(as.data.frame(airquality)[c("Solar.R", "Wind", "Temp", "Month", "Day")]))
#> 14. [missing] Ozone is 24.2% missing.
#>    Evidence: missing=37; pct_missing=0.242
#>    Call: DataExplorer::plot_missing(as.data.frame(airquality)["Ozone"])
#> 
#> Checked, nothing notable: structure, correlation
#> Checked, nothing that findings of other sections do not say: distribution
#> 
#> Full details: DataExplorer::agent_section(airquality, c("response", "predict", "baseline"), response = "Ozone")
#> Run it before you suggest next steps. It prints every row of these sections, including the baseline's scores, every column's importance and the cleaning recipe.
```

## The shell route

Any agent that can run commands can run R:

``` sh
Rscript -e 'DataExplorer::agent_report(read.csv("data.csv"), response = "price")'
```

[`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
takes a data frame, so read the file first. Nothing else is needed: the
agent gets the text on its standard output.

## The MCP route

[`agent_tools()`](https://boxuancui.github.io/DataExplorer/reference/agent_tools.md)
works as a [Model Context Protocol](https://modelcontextprotocol.io/)
server through the mcptools package (`install.packages("mcptools")`).
The agent names a CSV, TSV or Parquet file, and the server returns the
same text.

Claude Code:

``` sh
claude mcp add dataexplorer -- Rscript -e "mcptools::mcp_server(tools = DataExplorer::agent_tools(), session_tools = FALSE)"
```

Claude Desktop (`claude_desktop_config.json`) and Cursor
(`.cursor/mcp.json`) take the entry below. They may start the server
outside your project, so name the folder with your data as `root`, with
its full path (on Windows with forward slashes):

``` json
{
  "mcpServers": {
    "dataexplorer": {
      "command": "Rscript",
      "args": ["-e", "mcptools::mcp_server(tools = DataExplorer::agent_tools(root = '/path/to/your/data'), session_tools = FALSE)"]
    }
  }
}
```

The server reads files only under the tools’ `root`. Without one, that
is the folder the server starts in, or the one set with
`options(DataExplorer.agent_root = "path/to/folder")`. URLs and paths
that lead out of the folder are refused.

In an ellmer chat, register the tools directly:
`chat$register_tools(DataExplorer::agent_tools())`.

## The Claude Code plugin

The DataExplorer repository is also a Claude Code plugin marketplace.
The plugin carries the skill only, not an MCP server, so it works on
machines without R: the skill’s first step is to check for R and, after
asking once, install it.

    /plugin marketplace add boxuancui/DataExplorer
    /plugin install dataexplorer@dataexplorer

Then run the skill with `/dataexplorer:dataexplorer`, or let Claude pick
it up when you ask it to explore a dataset.

## The skill for other agents

Codex and other coding agents read the same `SKILL.md` format. Save it
into the skills folder your agent reads, which must already exist:

``` r

agent_skill("path/to/skills")
```

This writes `path/to/skills/dataexplorer/SKILL.md`.
[`agent_skill()`](https://boxuancui.github.io/DataExplorer/reference/agent_skill.md)
writes only into a folder you name; called without one, it prints the
instructions.

## Python

DataExplorer is an R package and is not on PyPI. The `dataexplorer`
package there is an unrelated project, so do not install DataExplorer
with `pip`.

Python agents do not need an R package of their own. Call the shell
command from a subprocess:

``` python
import subprocess

report = subprocess.run(
    ["Rscript", "-e", 'DataExplorer::agent_report(read.csv("data.csv"))'],
    capture_output=True, text=True, check=True,
).stdout
```

or connect to the MCP server above with any MCP client library.

## Sensitive data

DataExplorer does not send data anywhere. What leaves your machine is
whatever the agent reads, and the agent sees only what the report
prints. To keep values out of that text, pass `values = FALSE`:

``` r

agent_report(airquality, response = "Ozone", values = FALSE)
```

The report then shows column names and labels, counts, shares and
statistics such as means and correlations, but no level names, sample
strings, minimums, maximums, dates or outlier values. Charts still show
values, such as level names, so an agent that opens one sees them. If a
label is itself sensitive, remove it before the report:
`attr(data$column, "label") <- NULL`.
