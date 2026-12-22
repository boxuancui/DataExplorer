# the agent report snapshot is stable

    Code
      print(agent_report(airquality))
    Output
      DataExplorer findings, ranked, with the numbers and the call that draws each chart.
      When you present them: lead with a summary labelled "AI-written summary".
      Show each finding's chart by running its Call line.
      Before you suggest next steps, run the Full numbers line at the end.
      Never state a number that is not in this report or its full numbers.
      Run DataExplorer::agent_skill() for the full instructions.
      
      Data: airquality
      153 rows x 6 columns: 6 continuous, 0 discrete, 0 date, 0 all-missing
      Response: none
      Goal: explore (assumed)
      
      Findings (7 of 7, most important first):
      1. [targets] Day looks like an outcome (last column; numeric with many values).
         Evidence: score=0.4
      2. [overview] 153 rows and 6 columns: 6 continuous, 0 discrete, 0 date, 0 all-missing.
         Evidence: rows=153; columns=6; complete_rows=111; missing_values=44
         Call: DataExplorer::plot_intro(airquality)
      3. [pca] 3 of 6 components explain 76.3% of the variance.
         Evidence: components=3; total=6; variance_share=0.763
         Call: DataExplorer::plot_prcomp(stats::na.omit(airquality))
      4. [pca] PC1 (41.1% of the variance) is driven by Temp, Ozone, Wind.
         Evidence: variance_share=0.411; features=Temp, Ozone, Wind; loadings=0.558, 0.557, -0.481
         Call: DataExplorer::plot_prcomp(stats::na.omit(airquality))
      5. [pca] PC2 (18.6% of the variance) is driven by Month, Solar.R, Day.
         Evidence: variance_share=0.186; features=Month, Solar.R, Day; loadings=0.71, -0.657, 0.17
         Call: DataExplorer::plot_prcomp(stats::na.omit(airquality))
      6. [missing] Ozone is 24.2% missing.
         Evidence: missing=37; pct_missing=0.242
         Call: DataExplorer::plot_missing(as.data.frame(airquality)["Ozone"])
      7. [distribution] Ozone is skewed to the right (skewness 1.23).
         Evidence: skewness=1.23; unique_values=67
         Call: DataExplorer::plot_histogram(as.data.frame(airquality)["Ozone"])
      
      Checked, nothing notable: structure, correlation
      
      Full numbers: DataExplorer::agent_section(airquality, "targets")
      Run it before you suggest next steps. It prints every row behind the findings above.

---

    Code
      print(agent_report(data.frame(id = 1:25, n = as.character(1:25), d = "2020-01-01",
      k = 1, e = NA)))
    Output
      DataExplorer findings, ranked, with the numbers and the call that draws each chart.
      When you present them: lead with a summary labelled "AI-written summary".
      Show each finding's chart by running its Call line.
      Before you suggest next steps, run the Full numbers line at the end.
      Never state a number that is not in this report or its full numbers.
      Run DataExplorer::agent_skill() for the full instructions.
      
      Data: data.frame(id = 1:25, n = as.character(1:25), d = "2020-01-01", k = 1, e = NA)
      25 rows x 5 columns: 2 continuous, 2 discrete, 0 date, 1 all-missing
      Response: none
      Goal: explore (assumed)
      
      Findings (7 of 7, most important first):
      1. [overview] 1 columns have no values: e.
         Evidence: columns=1; share=0.2
         Call: DataExplorer::plot_missing(as.data.frame(data.frame(id = 1:25, n = as.character(1:25), d = "2020-01-01", k = 1, e = NA))["e"])
      2. [overview] 2 columns have a single value: d, k.
         Evidence: columns=2
      3. [structure] n is text but 100% of its values are numbers.
         Evidence: share=1; values=25
      4. [structure] d is text but holds dates.
         Evidence: share=1; values=25
      5. [structure] id is unique per row, likely an identifier.
         Evidence: unique_values=25; rows=25
      6. [structure] n is unique per row, likely an identifier.
         Evidence: unique_values=25; rows=25
      7. [overview] 25 rows and 5 columns: 2 continuous, 2 discrete, 0 date, 1 all-missing.
         Evidence: rows=25; columns=5; complete_rows=0; missing_values=25
         Call: DataExplorer::plot_intro(data.frame(id = 1:25, n = as.character(1:25), d = "2020-01-01", k = 1, e = NA))
      
      Skipped sections:
      - correlation: Insufficient complete rows! Skipping correlation analysis.
      - pca: Insufficient complete rows! Skipping principal component analysis.
      
      Checked, nothing notable: missing, distribution, categories, targets
      
      Full numbers: DataExplorer::agent_section(data.frame(id = 1:25, n = as.character(1:25), d = "2020-01-01", k = 1, e = NA), "targets")
      Run it before you suggest next steps. It prints every row behind the findings above.

