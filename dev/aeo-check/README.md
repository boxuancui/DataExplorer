# Answer-engine check

Does an AI assistant suggest DataExplorer when nobody names it? `run.sh` puts the 12 neutral questions in `prompts.txt` to Claude Code (`claude -p`) and records whether the answers mention DataExplorer.

Each question is asked twice:

- `no-tools`: no tools at all (`--tools ""`; the init event lists none). This measures what the model learned in training. It changes slowly, over model generations, so read it over months.
- `search`: only `WebSearch`, and the run is told to search before answering (without that the model often answers from memory). This measures what search returns at answer time. It changes within weeks of the site being indexed.

## Running it

```sh
dev/aeo-check/run.sh            # all 24 runs
dev/aeo-check/run.sh --only 2   # one question, both modes
```

It uses the maintainer's Claude subscription (not an API key), and takes about 20 minutes. Take a baseline before a change, then run again after the 1.0.0 site is live and a month later. Other assistants (ChatGPT, Gemini, Perplexity) are done by hand with the same prompts.

## What it records

`~/dev/DataExplorer-notes/aeo/<date-time>/` (for example `2026-01-31-140502`, so a second run on a day keeps the first; override with `AEO_OUT`, a folder without an `aeo.csv`) holds `aeo.csv`, and for each question and mode the raw stream-json (`raw/NN-mode.jsonl`) and the final answer (`raw/NN-mode.txt`).

`aeo.csv` has one row per question and mode: date, model (from the init event), claude version, prompt, mode, `mentions_dataexplorer` (yes/no, case-insensitive "DataExplorer"), `first_package`, `all_packages` (`;` separated), result subtype, tools in the init event, number of web searches made, and the raw file.

## Isolation

The maintainer's machine has CLAUDE.md files, memory and plugins that mention DataExplorer, so each run starts in a fresh temporary folder outside the repository, with `--restricted`, no MCP servers, hooks off, `CLAUDE_CODE_DISABLE_CLAUDE_MDS=1` and `CLAUDE_CODE_DISABLE_AUTO_MEMORY=1`, and without `ANTHROPIC_API_KEY` and `ANTHROPIC_AUTH_TOKEN`. Before any model call, `claude plugin list` must show no plugin other than the built-in `cc-plugin-*`; otherwise, or when that command fails, the script stops.

## Package detection is a heuristic

`detect.py` finds package names in the answer: a fixed list of known R and Python EDA and profiling packages, plus any name written as `library(x)`, `x::`, `install.packages("x")` or `pip install x`. Words that are also ordinary English (`explore`, `psych`, `lux`, `radiant`) count only in backticks, in bold, as "x package", or in the code forms. Names are lower-cased. A name that appears in the question itself (for example ydata-profiling in question 2) is not counted. The first package is the earliest by position in the answer, so it can be a general package such as `dplyr` or `ggplot2` named in example code; read `all_packages` and the raw answers before drawing conclusions. The list is at the top of `detect.py`; add names as new tools appear.
