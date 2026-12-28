# Articles

### AI agents

- [For AI
  agents](https://boxuancui.github.io/DataExplorer/articles/for-ai-agents.md):

  Instructions for AI agents on profiling a dataset with DataExplorer:
  check for R, get the data, run agent_report(), interpret the findings
  and build the report.

- [Using DataExplorer with AI
  agents](https://boxuancui.github.io/DataExplorer/articles/agents.md):

  How to give an AI agent a dataset profile from DataExplorer: the R
  shell and MCP routes, the Claude Code plugin and the skill, Python
  users and sensitive data.

### Exploring data

- [Exploring data in R: common
  questions](https://boxuancui.github.io/DataExplorer/articles/eda-questions.md):

  Twelve questions people ask when they explore a new dataset in R, such
  as how to see missing values, distributions and correlations for every
  column, each answered with one line of DataExplorer code and its
  chart.

- [DataExplorer and other EDA
  tools](https://boxuancui.github.io/DataExplorer/articles/comparison.md):

  A feature table comparing DataExplorer with the R packages skimr,
  summarytools and dlookr, and the Python libraries ydata-profiling and
  sweetviz, with what each does that the others do not.

### Introduction

- [Introduction to
  DataExplorer](https://boxuancui.github.io/DataExplorer/articles/dataexplorer-intro.md):

  A tour of DataExplorer: describe a dataset, plot distributions,
  missing values, correlations and principal components, treat the data
  and build a report.

### Case studies

- [Case
  studies](https://boxuancui.github.io/DataExplorer/articles/case-studies.md):

  Four well-known datasets, what agent_report() finds in each, and what
  an AI agent did with the findings.

- [Case study: what sets the price of a house in
  Ames?](https://boxuancui.github.io/DataExplorer/articles/case-ames-housing.md):

  agent_report() and Claude Code on the raw Ames housing data: the
  likely target, missing values that mean none, a garage built in 2207
  and the identifiers.

- [Case study: what predicts a flight's arrival
  delay?](https://boxuancui.github.io/DataExplorer/articles/case-flight-delays.md):

  agent_report() and Claude Code on 336,776 New York flights: a column
  that leaks the outcome, a skewed target and almost perfectly
  correlated columns.

- [Case study: are there natural groups among the Palmer
  penguins?](https://boxuancui.github.io/DataExplorer/articles/case-penguins.md):

  agent_report() and Claude Code on the raw Palmer penguins data:
  columns on very different scales, a row counter and a mostly missing
  comments column before clustering.

- [Case study: is New York's hourly weather ready for a temperature
  forecast?](https://boxuancui.github.io/DataExplorer/articles/case-weather-forecast.md):

  agent_report() and Claude Code on the nycflights13 weather data: three
  stations in one table, gaps in the hourly steps, an impossible wind
  speed and a daily temperature cycle.
