# Tools for AI agents

Wraps
[`agent_report`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
and
[`agent_section`](https://boxuancui.github.io/DataExplorer/reference/agent_section.md)
as ellmer tools, so an AI agent can profile data by calling them. An
ellmer chat can register them, and mcptools can serve them to any MCP
client (Claude Code, Claude Desktop, Positron Assistant and others). No
model runs inside DataExplorer: the tools read the data and return text.

## Usage

``` r
agent_tools(envir = NULL, root = getOption("DataExplorer.agent_root", getwd()))
```

## Arguments

- envir:

  an environment to look data frames up in by name (for an R session the
  agent shares, e.g.,
  [`globalenv()`](https://rdrr.io/r/base/environment.html)), or `NULL`
  (the default) to accept paths only. It is looked in before the folder,
  so a data frame hides a file with the same name: `./name` is the file.
  An object of that name that is not a data frame is an error; it is
  never read as a path.

- root:

  the folder that paths may lie in. Defaults to
  `getOption("DataExplorer.agent_root")`, and to the working directory
  when that is not set.

## Value

a list of two
[`ellmer::tool()`](https://ellmer.tidyverse.org/reference/tool.html)
objects, `profile_data` and `profile_section`.

## Details

The tools, in this order:

- profile_data:

  `profile_data(data, response = NULL, goal = NULL, values = TRUE)`
  returns the text of
  [`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md):
  ranked findings with their evidence and the call that draws each
  chart.

- profile_section:

  `profile_section(data, section, response = NULL, goal = NULL, values = TRUE, n = 50)`
  returns the full details of one section, or of several separated by
  commas (such as `"predict, baseline"`), as
  [`agent_section()`](https://boxuancui.github.io/DataExplorer/reference/agent_section.md)
  gives them, printed as tables: for several, each under a line
  `== <section> ==`. Column labels come under the structure table, each
  cut at 500 characters. At most `n` rows of the correlation and pca
  tables come back, strongest first (see `agent_section`), with a line
  under a cut table saying so. `profile_data` ends with a Full details
  line naming the sections to get.

When only part of the file was read, as when a row has more or fewer
fields than the others, the text of both tools starts with a line saying
so and at which line reading stopped, or that the last line was left
out. Another warning of the reader gets such a line too. The line quotes
nothing of the file.

`data` is a path to a CSV, TSV (or TXT) or Parquet file, or, with
`envir`, the name of a data frame in it. CSV and TSV files are read with
[`data.table::fread()`](https://rdrr.io/pkg/data.table/man/fread.html),
Parquet with
[`nanoparquet::read_parquet()`](https://nanoparquet.r-lib.org/reference/read_parquet.html).

Paths are confined to `root`: a path outside it, including one that
reaches it through a symbolic link, is refused, and so is a URL. A
network path, so that its host is not contacted, is treated more
strictly: a path starting with two slashes or backslashes is refused
before it is looked up, unless `root` is itself a network path and the
path lies under it as written. `root` is fixed when `agent_tools()` is
called, and a relative path is read against it, not against the working
directory. A tool's errors are plain messages, which the agent reads.

The tools change none of your files, and both say so in their
annotations
([`ellmer::tool_annotations()`](https://ellmer.tidyverse.org/reference/tool_annotations.html)):
read-only, not destructive, idempotent and not open-world, each with a
title. An MCP client can use these hints to decide whether to ask before
a call; what it does with them is up to the client.

## Requirements

The ellmer package (version 0.3.0 or later), which is not installed with
DataExplorer. Reading Parquet needs the nanoparquet package, and serving
the tools over MCP the mcptools package (1.0.0 or later, the first to
pass the annotations on).

## See also

[agent_report](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
and
[agent_section](https://boxuancui.github.io/DataExplorer/reference/agent_section.md),
whose text the tools return.

## Examples

``` r
if (FALSE) { # \dontrun{
# An ellmer chat that can profile data
chat <- ellmer::chat_anthropic()
chat$register_tools(DataExplorer::agent_tools())
chat$chat("Profile sales.csv and tell me what to look at first.")

# An MCP server, from a shell (the working folder is the root):
#   Rscript -e "mcptools::mcp_server(tools = DataExplorer::agent_tools(), session_tools = FALSE)"
} # }
```
