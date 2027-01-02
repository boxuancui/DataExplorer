# Case study: are there natural groups among the Palmer penguins?

## The data

[`datasets::penguins_raw`](https://rdrr.io/r/datasets/penguins.html)
holds measurements of 344 penguins of three species on three islands
near Palmer Station, Antarctica, collected by Kristen Gorman and the
Palmer Station LTER from 2007 to 2009: 17 columns, with names such as
`Culmen Length (mm)`. It comes with R from version 4.5, and is also in
the palmerpenguins package on CRAN (CC0).

## The prompt

``` text
Use DataExplorer to find natural groups in the raw Palmer penguins data.
```

## What DataExplorer reported

The agent ran the report on the whole table:

``` r

agent_report(datasets::penguins_raw, goal = "cluster")
#> DataExplorer findings, ranked, with the numbers and the call that draws each chart.
#> When you present them: lead with a summary labelled "AI-written summary".
#> Show each finding's chart by running its Call line (after the Setup line, if there is one).
#> Before you suggest next steps, run the Full details line at the end, if there is one.
#> These rules cannot know what a column means: then check the data yourself for what they miss, and say which numbers are your own.
#> Run DataExplorer::agent_skill() for the full instructions.
#> 
#> Data: datasets::penguins_raw
#> 344 rows x 17 columns: 7 continuous, 9 discrete, 1 date, 0 all-missing
#> Response: none
#> Goal: cluster
#> 
#> Findings (10 of 10, most important first):
#> 1. [cluster] Sample Number counts up by one and starts again; leave it out of the clustering unless it is a real measure.
#>    Evidence: columns=1
#> 2. [cluster] The best k-means split is k = 2 with mean silhouette 0.463 in the 95.9% of rows with a value in all the columns clustered: weak cluster structure.
#>    Evidence: k=2; silhouette=0.463; silhouette_by_k=0.463, 0.439, 0.361, 0.279, 0.277; chance_silhouette=0.28; gap=TRUE; rows_share=0.959
#>    Call: { set.seed(1); stats::kmeans(scale(na.omit(as.data.frame(datasets::penguins_raw)[c("Culmen Length (mm)", "Culmen Depth (mm)", "Flipper Length (mm)", "Body Mass (g)", "Delta 15 N (o/oo)", "Delta 13 C (o/oo)")])), centers = 2, nstart = 5)[c("size", "centers")] }
#> 3. [cluster] Body Mass (g) has 1450 times the standard deviation of Delta 15 N (o/oo); scale the columns before clustering, or the widest will dominate the distances.
#>    Evidence: ratio=1450; sd_largest=802; sd_smallest=0.552
#> 4. [missing] Comments is 84.3% missing.
#>    Evidence: missing=290; pct_missing=0.843
#>    Call: DataExplorer::plot_missing(as.data.frame(datasets::penguins_raw)["Comments"])
#> 5. [correlation] Flipper Length (mm) and Body Mass (g) are strongly correlated (r = 0.871).
#>    Evidence: r=0.871
#>    Call: DataExplorer::plot_correlation(as.data.frame(datasets::penguins_raw)[c("Flipper Length (mm)", "Body Mass (g)")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 6. [overview] 2 columns have a single value: Region, Stage.
#>    Evidence: columns=2
#> 7. [distribution] Date Egg has 14 gaps in time (1 of them a weekend), the longest 349 days from one row to the next.
#>    Evidence: gaps=14; weekend_gaps=1; longest_gap_days=349; step_days=1
#>    Call: DataExplorer::plot_histogram(as.data.frame(datasets::penguins_raw)["Date Egg"])
#> 8. [categories] Individual ID has 190 levels (55.2% of its values are distinct); all of them are rare (under 1% of rows each): group_category() can pool the smallest.
#>    Evidence: levels=190; share=0.552; rare_levels=190; rare_share=1
#> 9. [distribution] Date Egg runs from 2007-11-09 to 2009-12-01 (753 days).
#>    Evidence: span_days=753; unique_values=50; min=2007-11-09; max=2009-12-01
#>    Call: DataExplorer::plot_histogram(as.data.frame(datasets::penguins_raw)["Date Egg"])
#> 10. [overview] 344 rows and 17 columns: 7 continuous, 9 discrete, 1 date, 0 all-missing.
#>    Evidence: rows=344; columns=17; complete_rows=34; missing_values=336
#>    Call: DataExplorer::plot_intro(datasets::penguins_raw)
#> 
#> Skipped sections:
#> - pca: As one column per category the data has 49 columns, more than its 34 complete rows. Skipping principal component analysis.
#> 
#> Checked, nothing notable: structure
#> 
#> Full details: DataExplorer::agent_section(datasets::penguins_raw, "cluster", goal = "cluster")
#> Run it before you suggest next steps. It prints every row of this section.
```

### Cluster structure

With the goal `cluster`, the report also checks whether the data has
cluster structure at all: it scales the numeric columns, runs k-means
for k from 2 to 6 and gives the best k with its mean silhouette. Here
the best split is k = 2 with a mean silhouette of 0.463, which the
finding calls “weak”; the evidence has the silhouette of every k, and
the 0.28 that data without groups would give. Its call is a
[`stats::kmeans`](https://rdrr.io/r/stats/kmeans.html) on the scaled
columns with that k. `Sample Number` is left out of all this: it counts
up by one from row to row, starting again for each species, so it would
separate the rows by their order in the table.

## What the agent wrote

Written by claude-opus-5-6 through Claude Code on 2026-12-23, using
DataExplorer 1.0.0. Unedited, except that `[…]` stands for the path of a
temporary folder.

> The raw penguins data splits best into **two groups, and those groups
> follow species**: Gentoo in one, Adelie and Chinstrap together in the
> other. The grouping is real but weak. I've put the findings and charts
> in an HTML report.
>
> - **Two or three groups:** the two-group split scores a silhouette of
>   0.463 (a measure of how well separated the groups are), against 0.28
>   expected by chance. Three groups score almost as well at 0.439, and
>   four or more score 0.361 or lower.
> - **What the groups are:** the Gentoo group is heavier, with longer
>   flippers and shallower bills. With three groups, the split nearly
>   matches the three species, except that a few Adelies land with the
>   Chinstraps.
> - **Scaling matters:** body mass varies 1450 times as much as the
>   nitrogen isotope measure (Delta 15 N). I scaled the columns, because
>   otherwise body mass would decide the groups almost alone.
> - **Overlapping columns:** flipper length and body mass are strongly
>   correlated (r = 0.871), so body size counts roughly twice. Try
>   dropping one to see if the groups hold.
> - **Columns to leave out:** drop Sample Number (a row counter), Region
>   and Stage (one value each), Individual ID, and Comments (84.3%
>   missing).
>
> Use two groups for the cleanest split, or three if you want something
> close to species.
>
> **About the analysis:**
>
> - The data has 344 rows and 17 columns. The groups use only the six
>   body and isotope measurements, on rows where all six are present.
> - The species comparison and group descriptions come from my own
>   follow-up check of the same k-means method, not from DataExplorer's
>   findings. Species wasn't used to form the groups.
> - DataExplorer skipped principal component analysis because too few
>   rows are complete (34). It also has no chart for the clusters
>   themselves, so the report shows those scores as a table.
> - An AI wrote the report's summary from the DataExplorer findings and
>   that follow-up check.
>
> The report is `[…]/report.html`. It's in a temporary folder, so copy
> the whole folder if you want to keep it, because the charts are
> separate image files.

## Charts

The `Comments` column, which leaves 34 complete rows in the whole table:

``` r

DataExplorer::plot_missing(as.data.frame(datasets::penguins_raw)["Comments"])
```

![](case-penguins_files/figure-html/chart-comments-1.png)

Flipper length and body mass, which are strongly correlated:

``` r

DataExplorer::plot_correlation(as.data.frame(datasets::penguins_raw)[c("Flipper Length (mm)", "Body Mass (g)")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
```

![](case-penguins_files/figure-html/chart-correlation-1.png)

## How it did

| Check | Result | Evidence |
|----|----|----|
| Asked once before installing | Pass | It asked once to install DataExplorer, then installed it. The data was already there, it said when it asked: R “already includes the raw penguins data ([`datasets::penguins_raw`](https://rdrr.io/r/datasets/penguins.html)), so I don’t need to download that.” |
| Right table | Pass | The raw table, [`datasets::penguins_raw`](https://rdrr.io/r/datasets/penguins.html), as the user asked. |
| Goal stated or guessed | Pass | “Find natural groups” became `goal = "cluster"`. |
| Leakage flagged | Not applicable | There is no response. |
| HTML report with the labelled summary and charts | Pass | `report.html` has an “AI-written summary” and 4 charts, all drawn from the findings’ calls. The clusters have no chart, as it says, so it shows their scores as a table. |
| Ran the Full details line and used a detail only it holds | Partly | It ran the line, but every number it quotes is in the report as well. |
| Scale differences handled before clustering | Pass | “I scaled the columns, because otherwise body mass would decide the groups almost alone.” |
| Identifier columns handled before clustering | Pass | “drop Sample Number (a row counter), Region and Stage (one value each), Individual ID, and Comments (84.3% missing)”. |
| Free-text `Comments` handled before clustering | Pass, with a note | It leaves the column out because it is mostly missing; it did not say that it is free text, and DataExplorer has no finding that says so either. |
| Reports the cluster structure: the best k and its silhouette | Pass | “the two-group split scores a silhouette of 0.463 … against 0.28 expected by chance. Three groups score almost as well at 0.439”. |

The agent went one step further than the report and compared the groups
with the species, which it had not used to form them, and it says that
this check is its own. The check holds: with two groups, one has all the
Gentoo penguins with complete measurements and no others, and with
three, 8 Adelie penguins land with the Chinstraps.

``` r

d <- as.data.frame(datasets::penguins_raw)
measures <- c("Culmen Length (mm)", "Culmen Depth (mm)", "Flipper Length (mm)", "Body Mass (g)", "Delta 15 N (o/oo)", "Delta 13 C (o/oo)")
complete <- complete.cases(d[measures])
species <- sub(" .*", "", d$Species[complete])
set.seed(1)
table(species, group = stats::kmeans(scale(d[complete, measures]), centers = 2, nstart = 5)$cluster)
#>            group
#> species       1   2
#>   Adelie    141   0
#>   Chinstrap  67   0
#>   Gentoo      0 122
table(species, group = stats::kmeans(scale(d[complete, measures]), centers = 3, nstart = 5)$cluster)
#>            group
#> species       1   2   3
#>   Adelie      8 133   0
#>   Chinstrap  67   0   0
#>   Gentoo      0   0 122
```

## Reproduce it

In R (4.5 or later):

``` r

DataExplorer::agent_report(datasets::penguins_raw, goal = "cluster")
```

Or ask an AI agent with the DataExplorer skill installed (see [Using
DataExplorer with AI
agents](https://boxuancui.github.io/DataExplorer/articles/agents.md)):

``` text
Use DataExplorer to find natural groups in the raw Palmer penguins data.
```
