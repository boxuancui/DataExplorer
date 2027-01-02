# the goal snapshots are stable

    Code
      print(agent_report(iris, goal = "cluster"))
    Output
      DataExplorer findings, ranked, with the numbers and the call that draws each chart.
      When you present them: lead with a summary labelled "AI-written summary".
      Show each finding's chart by running its Call line (after the Setup line, if there is one).
      Before you suggest next steps, run the Full details line at the end, if there is one.
      These rules cannot know what a column means: then check the data yourself for what they miss, and say which numbers are your own.
      Run DataExplorer::agent_skill() for the full instructions.
      
      Data: iris
      150 rows x 5 columns: 4 continuous, 1 discrete, 0 date, 0 all-missing
      Response: none
      Goal: cluster
      
      Findings (10 of 10, most important first):
      1. [cluster] The best k-means split is k = 2 with mean silhouette 0.582: strong cluster structure.
         Evidence: k=2; silhouette=0.582; silhouette_by_k=0.582, 0.46, 0.384, 0.346, 0.344; chance_silhouette=0.406; gap=TRUE
         Call: { set.seed(1); stats::kmeans(scale(na.omit(as.data.frame(iris)[c("Sepal.Length", "Sepal.Width", "Petal.Length", "Petal.Width")])), centers = 2, nstart = 5)[c("size", "centers")] }
      2. [cluster] Sepal.Length, Petal.Length, Petal.Width form a group of correlated columns (each linked to another by |r| of 0.8 or more); they count several times in the distances, so keep one or combine them.
         Evidence: columns=3; links=3; weakest_r=0.818
         Call: DataExplorer::plot_correlation(as.data.frame(iris)[c("Sepal.Length", "Petal.Length", "Petal.Width")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
      3. [correlation] Petal.Length and Petal.Width are strongly correlated (r = 0.963).
         Evidence: r=0.963
         Call: DataExplorer::plot_correlation(as.data.frame(iris)[c("Petal.Length", "Petal.Width")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
      4. [correlation] Sepal.Length and Petal.Length are strongly correlated (r = 0.872).
         Evidence: r=0.872
         Call: DataExplorer::plot_correlation(as.data.frame(iris)[c("Sepal.Length", "Petal.Length")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
      5. [cluster] 1 of 7 components explain 62.2% of the variance; clustering on it uses 1 dimension instead of 7 and leaves out the other 37.8% of the variance.
         Evidence: components=1; total=7; variance_share=0.622
         Call: DataExplorer::plot_prcomp(iris)
      6. [correlation] Sepal.Length and Petal.Width are strongly correlated (r = 0.818).
         Evidence: r=0.818
         Call: DataExplorer::plot_correlation(as.data.frame(iris)[c("Sepal.Length", "Petal.Width")], type = "continuous", cor_args = list(use = "pairwise.complete.obs"))
      7. [overview] 1 row (0.667%) repeats an earlier row.
         Evidence: duplicate_rows=1; share=0.00667
      8. [pca] PC1 (62.2% of the variance) loads most on Petal.Length, Petal.Width, Species_setosa.
         Evidence: variance_share=0.622; features=Petal.Length, Petal.Width, Species_setosa; loadings=0.475, 0.465, -0.451
         Call: DataExplorer::plot_prcomp(iris)
      9. [pca] PC2 (25.1% of the variance) loads most on Species_versicolor, Species_virginica, Sepal.Width.
         Evidence: variance_share=0.251; features=Species_versicolor, Species_virginica, Sepal.Width; loadings=0.7, -0.472, -0.449
         Call: DataExplorer::plot_prcomp(iris)
      10. [overview] 150 rows and 5 columns: 4 continuous, 1 discrete, 0 date, 0 all-missing.
         Evidence: rows=150; columns=5; complete_rows=150; missing_values=0
         Call: DataExplorer::plot_intro(iris)
      
      Checked, nothing notable: structure, missing, distribution, categories
      
      Full details: DataExplorer::agent_section(iris, "cluster", goal = "cluster")
      Run it before you suggest next steps. It prints every row of this section.

---

    Code
      print(agent_report(airquality, response = "Ozone"))
    Output
      DataExplorer findings, ranked, with the numbers and the call that draws each chart.
      When you present them: lead with a summary labelled "AI-written summary".
      Show each finding's chart by running its Call line (after the Setup line, if there is one).
      Before you suggest next steps, run the Full details line at the end, if there is one.
      These rules cannot know what a column means: then check the data yourself for what they miss, and say which numbers are your own.
      Run DataExplorer::agent_skill() for the full instructions.
      
      Data: airquality
      153 rows x 6 columns: 6 continuous, 0 discrete, 0 date, 0 all-missing
      Response: Ozone
      Goal: predict (assumed)
      
      Findings (14 of 14, most important first):
      1. [baseline] A linear regression on 5 cleaned features explains R² = 0.626 of Ozone on held-out rows (RMSE 27.5 vs 45 predicting the mean). Only 23 rows were held out: another split can give a clearly different score.
         Evidence: type=regression; r2=0.626; rmse=27.5; rmse_mean=45; features=5; n_train=93; n_test=23
         Call: DataExplorer::agent_baseline(airquality, "Ozone")
      2. [predict] Ozone is skewed to the right (skewness 1.23).
         Evidence: skewness=1.23; unique_values=67
         Call: DataExplorer::plot_histogram(as.data.frame(airquality)["Ozone"])
      3. [baseline] Temp carries 69.5% of the baseline's importance.
         Evidence: importance=0.695
         Call: DataExplorer::agent_baseline(airquality, "Ozone")
      4. [predict] Temp helps predict Ozone (correlation 0.698).
         Evidence: measure=pearson; value=0.698; n=116; sign=1; compared=5
         Call: DataExplorer::plot_scatterplot(as.data.frame(airquality)[c("Temp", "Ozone")], by = "Ozone")
      5. [baseline] Wind carries 20.8% of the baseline's importance.
         Evidence: importance=0.208
         Call: DataExplorer::agent_baseline(airquality, "Ozone")
      6. [baseline] Solar.R carries 5.31% of the baseline's importance.
         Evidence: importance=0.0531
         Call: DataExplorer::agent_baseline(airquality, "Ozone")
      7. [predict] Wind helps predict Ozone (correlation -0.602).
         Evidence: measure=pearson; value=0.602; n=116; sign=-1; compared=5
         Call: DataExplorer::plot_scatterplot(as.data.frame(airquality)[c("Wind", "Ozone")], by = "Ozone")
      8. [predict] Month helps predict Ozone (correlation ratio 0.456, reading the values of Month as classes).
         Evidence: measure=eta; value=0.456; n=116; compared=5
         Call: DataExplorer::plot_scatterplot(as.data.frame(airquality)[c("Month", "Ozone")], by = "Ozone")
      9. [predict] Solar.R helps predict Ozone (correlation 0.348).
         Evidence: measure=pearson; value=0.348; n=111; sign=1; compared=5
         Call: DataExplorer::plot_scatterplot(as.data.frame(airquality)[c("Solar.R", "Ozone")], by = "Ozone")
      10. [overview] 153 rows and 6 columns: 6 continuous, 0 discrete, 0 date, 0 all-missing.
         Evidence: rows=153; columns=6; complete_rows=111; missing_values=44
         Call: DataExplorer::plot_intro(airquality)
      11. [pca] 3 of 5 components explain 76.3% of the variance.
         Evidence: components=3; total=5; variance_share=0.763
         Call: DataExplorer::plot_prcomp(stats::na.omit(as.data.frame(airquality)[c("Solar.R", "Wind", "Temp", "Month", "Day")]))
      12. [pca] PC1 (35% of the variance) loads most on Temp, Wind, Month.
         Evidence: variance_share=0.35; features=Temp, Wind, Month; loadings=0.662, -0.518, 0.421
         Call: DataExplorer::plot_prcomp(stats::na.omit(as.data.frame(airquality)[c("Solar.R", "Wind", "Temp", "Month", "Day")]))
      13. [pca] PC2 (23.3% of the variance) loads most on Solar.R, Day, Month.
         Evidence: variance_share=0.233; features=Solar.R, Day, Month; loadings=0.661, -0.558, -0.471
         Call: DataExplorer::plot_prcomp(stats::na.omit(as.data.frame(airquality)[c("Solar.R", "Wind", "Temp", "Month", "Day")]))
      14. [missing] Ozone is 24.2% missing.
         Evidence: missing=37; pct_missing=0.242
         Call: DataExplorer::plot_missing(as.data.frame(airquality)["Ozone"])
      
      Checked, nothing notable: structure, correlation
      Checked, nothing that findings of other sections do not say: distribution
      
      Full details: DataExplorer::agent_section(airquality, c("response", "predict", "baseline"), response = "Ozone")
      Run it before you suggest next steps. It prints every row of these sections, including the baseline's scores, every column's importance and the cleaning recipe.

