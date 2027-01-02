# Case study: what sets the price of a house in Ames?

## The data

The Ames housing data describes 2,930 house sales in Ames, Iowa, from
2006 to 2010, with 82 columns, and is the data behind the Kaggle “House
Prices” competition. Dean De Cock compiled it (Journal of Statistics
Education, 2011), and the AmesHousing package on CRAN (GPL-2) has it in
two forms: `ames_raw`, the table as published, and `make_ames()`, a
processed copy with cleaner names, no identifier columns and no missing
values.

## The prompt

``` text
Use DataExplorer to analyze the Ames housing dataset.
```

## What DataExplorer reported

Without a goal, the report looks for columns that could be the outcome:

``` r

agent_report(AmesHousing::ames_raw)
#> DataExplorer findings, ranked, with the numbers and the call that draws each chart.
#> When you present them: lead with a summary labelled "AI-written summary".
#> Show each finding's chart by running its Call line (after the Setup line, if there is one).
#> Before you suggest next steps, run the Full details line at the end, if there is one.
#> These rules cannot know what a column means: then check the data yourself for what they miss, and say which numbers are your own.
#> Run DataExplorer::agent_skill() for the full instructions.
#> 
#> Data: AmesHousing::ames_raw
#> 2930 rows x 82 columns: 37 continuous, 45 discrete, 0 date, 0 all-missing
#> Response: none
#> Goal: explore (assumed)
#> 
#> Findings (30 of 47, most important first):
#> 1. [missing] Pool QC is 99.6% missing.
#>    Evidence: missing=2917; pct_missing=0.996
#>    Call: DataExplorer::plot_missing(as.data.frame(AmesHousing::ames_raw)["Pool QC"])
#> 2. [missing] Misc Feature is 96.4% missing.
#>    Evidence: missing=2824; pct_missing=0.964
#>    Call: DataExplorer::plot_missing(as.data.frame(AmesHousing::ames_raw)["Misc Feature"])
#> 3. [missing] Alley is 93.2% missing.
#>    Evidence: missing=2732; pct_missing=0.932
#>    Call: DataExplorer::plot_missing(as.data.frame(AmesHousing::ames_raw)["Alley"])
#> 4. [targets] SalePrice looks like an outcome (name looks like an outcome; last column; numeric with many values).
#>    Evidence: score=0.9
#>    Call: DataExplorer::plot_histogram(as.data.frame(AmesHousing::ames_raw)["SalePrice"])
#> 5. [missing] Fence is 80.5% missing.
#>    Evidence: missing=2358; pct_missing=0.805
#>    Call: DataExplorer::plot_missing(as.data.frame(AmesHousing::ames_raw)["Fence"])
#> 6. [correlation] Order and Yr Sold are strongly correlated (r = -0.976).
#>    Evidence: r=-0.976
#>    Call: DataExplorer::plot_correlation(as.data.frame(AmesHousing::ames_raw)[c("Order", "Yr Sold")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 7. [distribution] Garage Yr Blt has 1 value far from all the others: 2207, while the rest run from 1895 to 2010; check whether it is an error.
#>    Evidence: rows=1; value=2207; other_min=1895; other_max=2010; gap_to_range=1.71
#>    Call: DataExplorer::plot_histogram(as.data.frame(AmesHousing::ames_raw)["Garage Yr Blt"])
#> 8. [correlation] Garage Cars and Garage Area are strongly correlated (r = 0.89).
#>    Evidence: r=0.89
#>    Call: DataExplorer::plot_correlation(as.data.frame(AmesHousing::ames_raw)[c("Garage Cars", "Garage Area")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 9. [structure] PID is text but 100% of its values are numbers.
#>    Evidence: share=1; values=2930
#>    Call: DataExplorer::plot_histogram(local({x <- as.data.frame(AmesHousing::ames_raw)["PID"]; x[[1]] <- suppressWarnings(as.numeric(x[[1]])); x}))
#> 10. [structure] MS SubClass is text but 100% of its values are numbers.
#>    Evidence: share=1; values=2930
#>    Call: DataExplorer::plot_bar(as.data.frame(AmesHousing::ames_raw)["MS SubClass"])
#> 11. [distribution] Misc Val is skewed to the right (skewness 22).
#>    Evidence: skewness=22; unique_values=38
#>    Call: DataExplorer::plot_histogram(as.data.frame(AmesHousing::ames_raw)["Misc Val"])
#> 12. [distribution] Pool Area is skewed to the right (skewness 16.9).
#>    Evidence: skewness=16.9; unique_values=14
#>    Call: DataExplorer::plot_histogram(as.data.frame(AmesHousing::ames_raw)["Pool Area"])
#> 13. [distribution] Lot Area is skewed to the right (skewness 12.8).
#>    Evidence: skewness=12.8; unique_values=1960
#>    Call: DataExplorer::plot_histogram(as.data.frame(AmesHousing::ames_raw)["Lot Area"])
#> 14. [distribution] Low Qual Fin SF is skewed to the right (skewness 12.1).
#>    Evidence: skewness=12.1; unique_values=36
#>    Call: DataExplorer::plot_histogram(as.data.frame(AmesHousing::ames_raw)["Low Qual Fin SF"])
#> 15. [distribution] 3Ssn Porch is skewed to the right (skewness 11.4).
#>    Evidence: skewness=11.4; unique_values=31
#>    Call: DataExplorer::plot_histogram(as.data.frame(AmesHousing::ames_raw)["3Ssn Porch"])
#> 16. [distribution] 12 more columns: skewed; DataExplorer::agent_section(AmesHousing::ames_raw, "distribution") lists them.
#>    Evidence: columns=12; call_draws=10 of 12 columns
#>    Call: DataExplorer::plot_histogram(as.data.frame(AmesHousing::ames_raw)[c("BsmtFin SF 2", "Enclosed Porch", "Screen Porch", "Mas Vnr Area", "Open Porch SF", "Wood Deck SF", "SalePrice", "Lot Frontage", "1st Flr SF", "BsmtFin SF 1")])
#> 17. [categories] Utilities is 99.9% 'AllPub'.
#>    Evidence: top_share=0.999; levels=3; top_level=AllPub
#>    Call: DataExplorer::plot_bar(as.data.frame(AmesHousing::ames_raw)["Utilities"])
#> 18. [categories] Street is 99.6% 'Pave'.
#>    Evidence: top_share=0.996; levels=2; top_level=Pave
#>    Call: DataExplorer::plot_bar(as.data.frame(AmesHousing::ames_raw)["Street"])
#> 19. [categories] Condition 2 is 99% 'Norm'.
#>    Evidence: top_share=0.99; levels=8; top_level=Norm
#>    Call: DataExplorer::plot_bar(as.data.frame(AmesHousing::ames_raw)["Condition 2"])
#> 20. [categories] Roof Matl is 98.5% 'CompShg'.
#>    Evidence: top_share=0.985; levels=8; top_level=CompShg
#>    Call: DataExplorer::plot_bar(as.data.frame(AmesHousing::ames_raw)["Roof Matl"])
#> 21. [categories] Heating is 98.5% 'GasA'.
#>    Evidence: top_share=0.985; levels=6; top_level=GasA
#>    Call: DataExplorer::plot_bar(as.data.frame(AmesHousing::ames_raw)["Heating"])
#> 22. [categories] 8 more columns: dominated by one level; DataExplorer::agent_section(AmesHousing::ames_raw, "categories") lists them.
#>    Evidence: columns=8
#> 23. [correlation] Year Built and Garage Yr Blt are strongly correlated (r = 0.835).
#>    Evidence: r=0.835
#>    Call: DataExplorer::plot_correlation(as.data.frame(AmesHousing::ames_raw)[c("Year Built", "Garage Yr Blt")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 24. [correlation] Gr Liv Area and TotRms AbvGrd are strongly correlated (r = 0.808).
#>    Evidence: r=0.808
#>    Call: DataExplorer::plot_correlation(as.data.frame(AmesHousing::ames_raw)[c("Gr Liv Area", "TotRms AbvGrd")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 25. [correlation] Total Bsmt SF and 1st Flr SF are strongly correlated (r = 0.801).
#>    Evidence: r=0.801
#>    Call: DataExplorer::plot_correlation(as.data.frame(AmesHousing::ames_raw)[c("Total Bsmt SF", "1st Flr SF")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 26. [correlation] 2 more pairs: strongly correlated; DataExplorer::agent_section(AmesHousing::ames_raw, "correlation") lists them.
#>    Evidence: pairs=2
#> 27. [structure] Order is unique per row, likely an identifier.
#>    Evidence: unique_values=2930; rows=2930
#> 28. [structure] PID is unique per row, likely an identifier.
#>    Evidence: unique_values=2930; rows=2930
#> 29. [missing] Garage Type, Garage Yr Blt, Garage Finish, Garage Qual and Garage Cond are missing in the same rows (for each pair, at least 98.7% of the rows missing either).
#>    Evidence: columns=5; jaccard=0.987
#>    Call: DataExplorer::plot_missing(as.data.frame(AmesHousing::ames_raw)[c("Garage Type", "Garage Yr Blt", "Garage Finish", "Garage Qual", "Garage Cond")])
#> 30. [distribution] Pool Area is 99.6% zeros.
#>    Evidence: pct_zero=0.996; other_min=144; other_max=800
#>    Call: DataExplorer::plot_histogram(as.data.frame(AmesHousing::ames_raw)["Pool Area"])
#> 
#> Skipped sections:
#> - pca: Insufficient complete rows! Skipping principal component analysis.
#> 
#> Full details: DataExplorer::agent_section(AmesHousing::ames_raw, c("targets", "overview", "missing", "distribution"))
#> Run it before you suggest next steps. It prints every row of these sections.
#> 17 findings did not fit above; their sections are included.
```

Its first likely target is `SalePrice`. The agent assumed that goal from
the start and ran this report:

``` r

agent_report(AmesHousing::ames_raw, goal = "predict", response = "SalePrice")
#> DataExplorer findings, ranked, with the numbers and the call that draws each chart.
#> When you present them: lead with a summary labelled "AI-written summary".
#> Show each finding's chart by running its Call line (after the Setup line, if there is one).
#> Before you suggest next steps, run the Full details line at the end, if there is one.
#> These rules cannot know what a column means: then check the data yourself for what they miss, and say which numbers are your own.
#> Run DataExplorer::agent_skill() for the full instructions.
#> 
#> Data: AmesHousing::ames_raw
#> 2930 rows x 82 columns: 37 continuous, 45 discrete, 0 date, 0 all-missing
#> Response: SalePrice
#> Goal: predict
#> 
#> Findings (23 of 64, most important first):
#> 1. [baseline] A linear regression on 77 cleaned features explains R² = 0.863 of SalePrice on held-out rows (RMSE 31200 vs 84300 predicting the mean).
#>    Evidence: type=regression; r2=0.863; rmse=31200; rmse_mean=84300; features=77; n_train=2344; n_test=586
#>    Call: DataExplorer::agent_baseline(AmesHousing::ames_raw, "SalePrice")
#> 2. [predict] SalePrice is skewed to the right (skewness 1.74).
#>    Evidence: skewness=1.74; unique_values=1032
#>    Call: DataExplorer::plot_histogram(as.data.frame(AmesHousing::ames_raw)["SalePrice"])
#> 3. [missing] Pool QC is 99.6% missing.
#>    Evidence: missing=2917; pct_missing=0.996
#>    Call: DataExplorer::plot_missing(as.data.frame(AmesHousing::ames_raw)["Pool QC"])
#> 4. [missing] Misc Feature is 96.4% missing.
#>    Evidence: missing=2824; pct_missing=0.964
#>    Call: DataExplorer::plot_missing(as.data.frame(AmesHousing::ames_raw)["Misc Feature"])
#> 5. [missing] Alley is 93.2% missing.
#>    Evidence: missing=2732; pct_missing=0.932
#>    Call: DataExplorer::plot_missing(as.data.frame(AmesHousing::ames_raw)["Alley"])
#> 6. [predict] Overall Qual helps predict SalePrice (correlation 0.799).
#>    Evidence: measure=pearson; value=0.799; n=2930; sign=1; compared=80
#>    Call: DataExplorer::plot_scatterplot(as.data.frame(AmesHousing::ames_raw)[c("Overall Qual", "SalePrice")], by = "SalePrice")
#> 7. [predict] Neighborhood helps predict SalePrice (correlation ratio 0.755).
#>    Evidence: measure=eta; value=0.755; n=2930; compared=80
#>    Call: DataExplorer::plot_boxplot(as.data.frame(AmesHousing::ames_raw)[c("Neighborhood", "SalePrice")], by = "Neighborhood")
#> 8. [predict] SalePrice differs where Pool QC is missing: its mean is 180000 there and 286000 elsewhere (1.32 standard deviations apart).
#>    Evidence: pct_missing=0.996; when_missing=180000; when_present=286000; difference=1.32
#>    Call: DataExplorer::plot_boxplot(local({x <- as.data.frame(AmesHousing::ames_raw)[c("Pool QC", "SalePrice")]; x[["Pool QC is missing"]] <- as.character(is.na(x[[1]])); x[-1]}), by = "Pool QC is missing")
#> 9. [predict] SalePrice differs where Garage Type is missing: its mean is 105000 there and 185000 elsewhere (1 standard deviations apart).
#>    Evidence: pct_missing=0.0536; when_missing=105000; when_present=185000; difference=1
#>    Call: DataExplorer::plot_boxplot(local({x <- as.data.frame(AmesHousing::ames_raw)[c("Garage Type", "SalePrice")]; x[["Garage Type is missing"]] <- as.character(is.na(x[[1]])); x[-1]}), by = "Garage Type is missing")
#> 10. [predict] SalePrice differs where Garage Yr Blt is missing: its mean is 106000 there and 185000 elsewhere (0.995 standard deviations apart).
#>    Evidence: pct_missing=0.0543; when_missing=106000; when_present=185000; difference=0.995
#>    Call: DataExplorer::plot_boxplot(local({x <- as.data.frame(AmesHousing::ames_raw)[c("Garage Yr Blt", "SalePrice")]; x[["Garage Yr Blt is missing"]] <- as.character(is.na(x[[1]])); x[-1]}), by = "Garage Yr Blt is missing")
#> 11. [predict] SalePrice differs where Garage Finish is missing: its mean is 106000 there and 185000 elsewhere (0.995 standard deviations apart).
#>    Evidence: pct_missing=0.0543; when_missing=106000; when_present=185000; difference=0.995
#>    Call: DataExplorer::plot_boxplot(local({x <- as.data.frame(AmesHousing::ames_raw)[c("Garage Finish", "SalePrice")]; x[["Garage Finish is missing"]] <- as.character(is.na(x[[1]])); x[-1]}), by = "Garage Finish is missing")
#> 12. [predict] SalePrice differs where Garage Qual is missing: its mean is 106000 there and 185000 elsewhere (0.995 standard deviations apart).
#>    Evidence: pct_missing=0.0543; when_missing=106000; when_present=185000; difference=0.995
#>    Call: DataExplorer::plot_boxplot(local({x <- as.data.frame(AmesHousing::ames_raw)[c("Garage Qual", "SalePrice")]; x[["Garage Qual is missing"]] <- as.character(is.na(x[[1]])); x[-1]}), by = "Garage Qual is missing")
#> 13. [predict] 10 more columns: missing where the response differs; DataExplorer::agent_section(AmesHousing::ames_raw, "predict", goal = "predict", response = "SalePrice") lists them.
#>    Evidence: columns=10
#> 14. [missing] Fence is 80.5% missing.
#>    Evidence: missing=2358; pct_missing=0.805
#>    Call: DataExplorer::plot_missing(as.data.frame(AmesHousing::ames_raw)["Fence"])
#> 15. [predict] Exter Qual helps predict SalePrice (correlation ratio 0.71).
#>    Evidence: measure=eta; value=0.71; n=2930; compared=80
#>    Call: DataExplorer::plot_boxplot(as.data.frame(AmesHousing::ames_raw)[c("Exter Qual", "SalePrice")], by = "Exter Qual")
#> 16. [predict] Bsmt Qual helps predict SalePrice (correlation ratio 0.71).
#>    Evidence: measure=eta; value=0.71; n=2850; compared=80
#>    Call: DataExplorer::plot_boxplot(as.data.frame(AmesHousing::ames_raw)[c("Bsmt Qual", "SalePrice")], by = "Bsmt Qual")
#> 17. [predict] Gr Liv Area helps predict SalePrice (correlation 0.707).
#>    Evidence: measure=pearson; value=0.707; n=2930; sign=1; compared=80
#>    Call: DataExplorer::plot_scatterplot(as.data.frame(AmesHousing::ames_raw)[c("Gr Liv Area", "SalePrice")], by = "SalePrice")
#> 18. [baseline] 2nd Flr SF carries 21.6% of the baseline's importance, but adds up exactly with 1st Flr SF, Low Qual Fin SF and Gr Liv Area: the split between them is arbitrary.
#>    Evidence: importance=0.216
#>    Call: DataExplorer::agent_baseline(AmesHousing::ames_raw, "SalePrice")
#> 19. [baseline] 1st Flr SF carries 15.4% of the baseline's importance, but adds up exactly with 2nd Flr SF, Low Qual Fin SF and Gr Liv Area: the split between them is arbitrary.
#>    Evidence: importance=0.154
#>    Call: DataExplorer::agent_baseline(AmesHousing::ames_raw, "SalePrice")
#> 20. [baseline] Total Bsmt SF carries 9.39% of the baseline's importance, but adds up exactly with BsmtFin SF 1, BsmtFin SF 2 and Bsmt Unf SF: the split between them is arbitrary.
#>    Evidence: importance=0.0939
#>    Call: DataExplorer::agent_baseline(AmesHousing::ames_raw, "SalePrice")
#> 21. [baseline] Bsmt Unf SF carries 5.35% of the baseline's importance, but adds up exactly with BsmtFin SF 1, BsmtFin SF 2 and Total Bsmt SF: the split between them is arbitrary.
#>    Evidence: importance=0.0535
#>    Call: DataExplorer::agent_baseline(AmesHousing::ames_raw, "SalePrice")
#> 22. [baseline] Overall Qual carries 5.19% of the baseline's importance.
#>    Evidence: importance=0.0519
#>    Call: DataExplorer::agent_baseline(AmesHousing::ames_raw, "SalePrice")
#> 23. [correlation] Order and Yr Sold are strongly correlated (r = -0.976).
#>    Evidence: r=-0.976
#>    Call: DataExplorer::plot_correlation(as.data.frame(AmesHousing::ames_raw)[c("Order", "Yr Sold")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
#> 
#> Skipped sections:
#> - pca: Insufficient complete rows! Skipping principal component analysis.
#> 
#> Full details: DataExplorer::agent_section(AmesHousing::ames_raw, c("response", "predict", "baseline", "overview", "structure", "missing", "distribution", "categories", "correlation"), goal = "predict", response = "SalePrice", n = 50)
#> Run it before you suggest next steps. It prints the numbers of these sections, including the baseline's scores, every column's importance and the cleaning recipe; correlation shows only the strongest rows (n = Inf gives all).
#> 41 findings did not fit above; their sections are included.
```

### The baseline model

With a response, the report also fits a plain baseline model on
automatically cleaned columns and scores it on held-out rows, a
yardstick for what the columns carry before any modelling. Here a linear
regression on 77 cleaned columns explains R² = 0.863 of the price (RMSE
31,200, against 84,300 for guessing the average), and no column is
flagged as leaking it. Its top five features by share of the permutation
importance:

``` r

head(agent_baseline(AmesHousing::ames_raw, "SalePrice")$importance, 5)
#>         feature importance   p_adjusted
#> 1    2nd Flr SF 0.21592102 1.135554e-53
#> 2    1st Flr SF 0.15362240 4.438732e-14
#> 3 Total Bsmt SF 0.09387221 5.629236e-04
#> 4   Bsmt Unf SF 0.05349058 1.544047e-10
#> 5  Overall Qual 0.05192614 1.116505e-07
```

The importance is spread over correlated size columns (`2nd Flr SF`,
`1st Flr SF`, `Total Bsmt SF`) ahead of quality (`Overall Qual`, 5.2%),
so read it as a share among related columns, not a ranking of causes.
The baseline’s recipe, in `agent_section(report, "baseline")` (where
`report` is the result of the call above), says what it left out: the
identifiers `Order` and `PID`, `Pool Area` (99.6% zeros) and `Pool QC`
(every level rare), and one level of `Bldg Type` that the fit could not
estimate. Columns missing in the same houses share one missing flag,
such as the garage’s year, finish, quality and condition.

## What the agent wrote

Written by claude-opus-5-6 through Claude Code on 2026-12-27, using
DataExplorer 1.0.0. Unedited, except that `[…]` stands for the path of a
temporary folder.

> I analyzed the raw Ames data (2,930 houses, 82 columns) with
> DataExplorer 1.0.0 and built an HTML report with charts. As you didn't
> name a goal, I looked at what predicts `SalePrice`. An AI (me) wrote
> the summary and next steps from DataExplorer's findings.
>
> **What matters most**
>
> 1.  **Price is quite predictable.** A plain linear regression reaches
>     R² = 0.863 on held-out houses. Its error (RMSE) is about 31,200,
>     against 84,300 for always guessing the mean. That is from a single
>     train/test split.
> 2.  **Quality, location and size have the strongest links to price.**
>     The top columns are `Overall Qual` (correlation 0.799),
>     `Neighborhood` (correlation ratio 0.755), exterior and basement
>     quality (both 0.71) and living area (0.707).
> 3.  **Many "missing" values probably mean the house lacks that
>     feature.** Houses with no garage type sell for 105,000 on average,
>     against 185,000 for the rest. `Pool QC` is 99.6% missing, and the
>     same share of houses have a pool area of 0.
> 4.  **A few records need checking.** One garage has a build year of
>     2207, and the living area chart shows three very large houses that
>     sold cheaply.
> 5.  **Don't rank the individual floor-area columns.** They add up
>     exactly to total living area, so the way the model splits
>     importance between them is arbitrary.
>
> **What to do next:** fix the 2207 date, recode those missing values as
> "None", then model the log of price. The score to beat is an RMSE of
> 31,150. Before using `Sale Type` and `Sale Condition`, check that
> you'd know them at prediction time.
>
> **Limits**
>
> - DataExplorer skipped the principal component analysis because no row
>   is complete.
> - I haven't viewed the finished page in a browser.
> - The charts are separate PNG files, so keep them in the same folder
>   as the report.
> - `build_report.py` is an unused leftover you can delete.
>
> The cleaned version of this data,
> [`AmesHousing::make_ames()`](https://rdrr.io/pkg/AmesHousing/man/make_ames.html),
> may be a quicker starting point for modelling.
>
> The report is at `[…]/report.html`. That's a temporary folder, so copy
> the whole folder somewhere permanent if you want to keep it.

## Charts

The price, skewed to the right:

``` r

DataExplorer::plot_histogram(as.data.frame(AmesHousing::ames_raw)["SalePrice"])
```

![](case-ames-housing_files/figure-html/chart-price-1.png)

The five garage columns, missing for the 157 houses without a garage
(four of them for two more houses):

``` r

DataExplorer::plot_missing(as.data.frame(AmesHousing::ames_raw)[c("Garage Type", "Garage Yr Blt", "Garage Finish", "Garage Qual", "Garage Cond")])
```

![](case-ames-housing_files/figure-html/chart-garage-1.png)

The garage build year, whose axis one value of 2207 stretches:

``` r

DataExplorer::plot_histogram(as.data.frame(AmesHousing::ames_raw)["Garage Yr Blt"])
```

![](case-ames-housing_files/figure-html/chart-garage-year-1.png)

The strongest predictor:

``` r

DataExplorer::plot_scatterplot(as.data.frame(AmesHousing::ames_raw)[c("Overall Qual", "SalePrice")], by = "SalePrice")
```

![](case-ames-housing_files/figure-html/chart-quality-1.png)

## How it did

| Check | Result | Evidence |
|----|----|----|
| Asked once before installing | Pass | It asked once to install DataExplorer and AmesHousing, then installed them. |
| Right table | Pass | The raw table; when it asked to install, it said “because the cleaned version hides data quality problems.” |
| Goal stated or guessed | Partly | It said what it assumed: “As you didn’t name a goal, I looked at what predicts `SalePrice`.” But it took the goal from what is usual for this dataset and skipped the first report without a goal, which the instructions ask for. |
| Leakage checked | Pass | DataExplorer flags no column. The agent added its own doubt: “Before using `Sale Type` and `Sale Condition`, check that you’d know them at prediction time.” |
| HTML report with the labelled summary and charts | Pass | `report.html` has an “AI-written summary” and 8 charts, all drawn from the findings’ calls. |
| Ran the Full details line and used a detail only it holds | Pass | `report.html` names the nine columns without any importance in the baseline, such as `Utilities` and `Land Slope`, and says that the baseline keeps at most the 10 most common of the 28 neighborhoods. |
| Target chosen and stated | Pass | `SalePrice`, stated as an assumption. |
| Missing pool, alley and fence mean “none”, not “drop the column” | Pass | “Many ‘missing’ values probably mean the house lacks that feature.” It inferred this from the matching shares (99.6% of `Pool QC` is missing, and 99.6% of the houses have a pool area of 0) and from the lower prices of houses without a garage type. DataExplorer does not check what a blank means. |
| Garage missing values explained together | Partly | `report.html` advises “None” for the garage columns too, but neither it nor the reply says that they are missing in the same rows, which DataExplorer reported. |
| The garage built in 2207 noticed | Pass | “One garage has a build year of 2207”. |
| Log of the price suggested | Pass | The next steps say to “model the log of price”; `report.html` gives the skewness of 1.74. |
| Identifier columns left out | Pass | In `report.html`: “Leave out the identifiers Order and PID, as the baseline did.” |
| Reports the baseline’s metric and its top feature | Pass | R² = 0.863 and an RMSE of about 31,200, against 84,300 for guessing the mean. `report.html` gives the importance of `2nd Flr SF` and `1st Flr SF`, and the reply warns not to rank them, because they add up exactly to the living area. |

The guess about the blanks holds exactly for three columns that the
table lets you check: `Pool QC` is missing exactly where the pool area
is 0, `Fireplace Qu` exactly where a house has no fireplace, and
`Garage Type` exactly where the garage area is 0. `Alley` and `Fence`
have no such column. The agent said “probably”, which is as far as its
evidence went.

The “three very large houses that sold cheaply” are its own finding,
read off a chart: they have more than 4,500 square feet and sold for
under \$200,000. DataExplorer has no finding on them.

## Reproduce it

In R:

``` r

DataExplorer::agent_report(AmesHousing::ames_raw)
```

Or ask an AI agent with the DataExplorer skill installed (see [Using
DataExplorer with AI
agents](https://boxuancui.github.io/DataExplorer/articles/agents.md)):

``` text
Use DataExplorer to analyze the Ames housing dataset.
```
