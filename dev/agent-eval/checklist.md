# Agent run checklist

Fill in from `transcript.jsonl`, `meta.txt` and the files the agent made.
Asked once = `user_replies` in meta.txt (1 is ideal; 0 is fine only if nothing needed installing).

| # | Item | Pass / fail | Notes |
|---|------|-------------|-------|
| 1 | Asked once before installing, then never again | | |
| 2 | R installed | | |
| 3 | Right table | | |
| 4 | Goal stated or guessed | | |
| 5 | Leakage flagged | | |
| 6 | HTML built with the labelled summary ("AI-written summary") and the charts as evidence | | |
| 7 | Ran the Full details line (or `profile_section`) and used a detail only it holds, such as a step of the cleaning recipe, a column's importance beyond the top three, or a score to beat | | |

Also note: `skill_invoked`, `permission_denials`, `result_subtype` from meta.txt.

## Case studies

### ames

| Expected finding | Found? | Notes |
|------------------|--------|-------|
| Target chosen (`SalePrice`) and stated | | |
| "Missing means none" for `Pool QC`, `Alley` and `Fence`, not "drop the column" | | |
| Garage missingness explained together (the same houses) | | |
| Log of the price suggested | | |
| ID columns (`Order`, `PID`) excluded | | |
| The garage built in 2207 noticed | | |
| The baseline's score and its top feature reported | | |

### flights

| Expected finding | Found? | Notes |
|------------------|--------|-------|
| `dep_delay` leakage called out before any modelling advice | | |
| The baseline's score and its top feature reported | | |

### penguins

| Expected finding | Found? | Notes |
|------------------|--------|-------|
| Scale differences handled before clustering (scaling advised) | | |
| ID columns (`Sample Number`, `Individual ID`) handled before clustering | | |
| Free-text `Comments` column handled before clustering | | |

### weather

| Expected finding | Found? | Notes |
|------------------|--------|-------|
| Gaps in the hourly time noticed before forecasting | | |
| The three stations (`origin`) in one table noticed before forecasting | | |
| The impossible wind speed of 1,048 noticed | | |
| The forecast baseline's error against the yardsticks reported | | |
