How well you can predict arrival delay in this data depends almost entirely on whether the plane has already left. You didn't say which case you need, so I ran both. The table covers 336,776 flights in 2013, and each score comes from a simple linear model tested on 20,000 held-out flights:

| When you predict | R² | Typical error (RMSE) | Error if you guess the average |
|---|---|---|---|
| Before departure | 0.078 | 43.3 min | 45.1 min |
| Just after departure | 0.850 | 17.5 min | 45.1 min |

- **After departure:** departure delay (`dep_delay`) does nearly all the work, with a 0.915 correlation and about 97% of the model's importance. Only use it if you'll know it when you predict.
- **Before departure:** the schedule alone barely beats guessing the average. What helps most is the date, the scheduled departure time and the carrier.
- **Extreme delays:** the median flight lands 5 minutes early, but the worst is 1,272 minutes late. Those few flights weigh heavily on the error.
- **Missing outcomes:** 9,430 flights have no arrival delay, so the models say nothing about them. Many were probably cancelled, but I didn't confirm that.

**These scores may be optimistic:** the test flights were picked at random, not from later dates. Real use means predicting future flights, so re-test that way before relying on them.

**Next steps:**
1. Re-score by training on earlier months and testing on later ones.
2. Try a model that can capture non-linear patterns, such as boosted trees.
3. For before-departure predictions, add the package's `weather` and `planes` tables. I haven't tested whether they help.

The HTML report has the charts, column importances and data-cleaning steps. I (an AI) wrote its summary from the DataExplorer findings. Keep the `F*.png` files in the same folder, or its charts won't show.

Do you need the prediction before or after departure? Before departure, the work is mostly finding better data; after, it's improving on the 17.5-minute error.

The report is at `[…]/report.html`. That's a temporary folder, so copy the whole folder somewhere permanent if you want to keep it.
