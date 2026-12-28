# Contributing to DataExplorer

Thank you for helping to improve DataExplorer. You don’t need to write
code: a clear report of a problem is just as useful.

## Ask a question

Open an [issue](https://github.com/boxuancui/DataExplorer/issues) and
say what you want to find out about your data. [Common EDA
questions](https://boxuancui.github.io/DataExplorer/articles/eda-questions.html)
may already have the answer.

## Report a problem

Open an [issue](https://github.com/boxuancui/DataExplorer/issues) with:

- the code that shows the problem, on a dataset that comes with R (such
  as `airquality`) or a few made-up rows
- what you expected, and what happened instead
- the output of
  [`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html)

If an AI agent ran DataExplorer for you, add the call it made and the
finding that looks wrong. Issues are public, so leave out private data.
`agent_report(data, values = FALSE)` keeps the values of your data out
of the text, but not its column names and labels.

## Suggest a feature

Open an issue before you write code, so that we can agree on what it
should do. [Features to
consider](https://github.com/boxuancui/DataExplorer/issues/301) lists
ideas that are already waiting.

## Send a change

1.  Fork the repository and branch from `develop`, which holds the next
    release. `master` holds the last one.
2.  Add a test in `tests/testthat` that fails without your change.
3.  Change the documentation in the comments above the function, then
    run `roxygen2::roxygenise()`. Edit `README.Rmd`, not `README.md`.
4.  For a change to the instructions for AI agents, edit
    `inst/agent/instructions.md`, then run `Rscript dev/sync-agent.R`.
5.  Add a line to `NEWS.md` with the number of the issue.
6.  Run `R CMD check`, and open a pull request into `develop`. The same
    checks run there on Linux, macOS and Windows.

## Who decides

Boxuan Cui maintains DataExplorer, reviews every change and decides what
goes into a release. The reasons are given in the issue or pull request.

Everyone taking part follows the [code of
conduct](https://boxuancui.github.io/DataExplorer/code_of_conduct.html).
Contributions are released under the package’s [MIT
license](https://boxuancui.github.io/DataExplorer/LICENSE.html).
