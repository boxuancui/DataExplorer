I ran DataExplorer on `nycflights13::flights` with `arr_delay` as the target. That table holds 336,776 flights from New York airports in 2013, with 19 columns. The report is in **`report.html`** in the working folder, with 8 charts next to it (`F1.png`–`F8.png`).

**Main findings:**

1. **One column gives away the answer.** `dep_delay` almost determines `arr_delay` (r = 0.915), and DataExplorer flagged it as possible leakage. Leave it out unless you're predicting arrival delay after takeoff. For the same reason, I'd also leave out `dep_time`, `arr_time` and `air_time`, because they're only known once the flight has left. DataExplorer didn't flag those three; that advice is mine. `dep_time` is still the top predictor once `dep_delay` is removed (r = 0.232), and its chart shows why: flights leaving just after midnight are mostly late evening flights, so the column carries part of the delay.
2. **The target is very lopsided.** `arr_delay` is skewed to the right (skewness 3.72) with heavy tails (excess kurtosis 29.2). 3.77% of values are outliers, and the largest is 1,270 minutes. Consider a robust loss, transforming the target, or predicting late vs. on time instead of minutes.
3. **Columns known before departure predict weakly.** The best are `sched_dep_time` (r = 0.174), `hour` (0.173), `sched_arr_time` (0.133) and `carrier` (eta 0.123). `origin`, `distance`, `month` and `day` are all weak.
4. **Some columns can go.** `sched_dep_time` and `hour` are near duplicates (r = 0.999), and so are `air_time` and `distance` (r = 0.991). `year` has only one value. `tailnum` has 4,043 levels, and 73 of the 105 `dest` levels are rare, so those need pooling or a different encoding.
5. **Missing data:** `arr_delay` is missing for 9,430 rows (2.8%), most likely cancelled flights. DataExplorer found that the missingness doesn't differ by the target.

**Next steps:** since the signal before departure is weak, join the `weather` table (on `origin` + `time_hour`), which is likely to help most, plus `planes` and `airports`. Add day-of-week and holiday features, and try a tree-based model.

**Notes:**
- I only profiled the main `flights` table; I didn't analyse the joined tables.
- All 8 charts rendered.
- The summary in the report was written by an AI from the DataExplorer findings. Every number in it comes from DataExplorer's output.
