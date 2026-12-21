I profiled `nycflights13::flights` (336,776 flights from NYC airports in 2013, 19 columns) to predict `arr_delay`. The main result is that the baseline model's high score depends on information you wouldn't have before the flight, so it isn't a realistic measure of how well delays can be predicted.

**Main findings:**

1. **Departure delay gives the answer away.** `dep_delay` correlates with `arr_delay` at r = 0.915. `dep_time`, `arr_time` and `air_time` are also only known after the flight has left or landed.
2. **The baseline score is inflated.** A linear regression explains R² = 0.877 of `arr_delay` on held-out rows (RMSE 15.8 vs 45.1 for just predicting the mean). But about 98% of its importance sits in `air_time` (36.3%), `distance` (35.9%) and `dep_delay` (25.6%). On their own, `air_time` and `distance` barely correlate with the delay (−0.035 and −0.062), and they are near duplicates of each other (r = 0.991). That pattern suggests the model is using the gap between actual and expected flight time, which only exists after the flight.
3. **Columns known in advance are weak predictors.** The best are `sched_dep_time` (0.174), `hour` (0.173), `sched_arr_time` (0.133), `carrier` (0.123) and `origin` (0.037). Expect a much lower R² from a model built only on these.
4. **The delays are skewed.** Skewness is 3.72 and 3.77% of values are extreme outliers, up to 1,270 minutes. A robust loss, a transformed target, or a "delayed more than X minutes" yes/no target would handle this better.
5. **Some columns need cleaning:**
   - `year` has only one value.
   - `hour` duplicates `sched_dep_time` (r = 0.999).
   - `tailnum` has 4,043 levels, all rare.
   - `dest` has 105 levels, 73 of them rare.
   - `arr_delay` is missing for 2.80% of rows, the same share as `air_time`, which probably means cancelled or diverted flights.

**Suggested next steps:**
- Decide when the prediction is made and drop the columns that aren't known by then.
- Test on later months rather than a random sample, since the data runs through the year in order.
- Join the `weather` table (by `origin` and `time_hour`) for pre-departure information. `planes`, `airports` and `airlines` can also be joined.

The report is at `/private/var/folders/bc/5q46hvl12c34zscj59mwpmbr0000gn/T/tmp.rZ9zo0x4Yd/work/report.html`, with 8 charts (`F*.png`) beside it, and every chart rendered. The baseline model has no chart, so I showed its importance table instead.

The summary was written by an AI from the DataExplorer findings, and every number comes from the DataExplorer output. Calling `air_time` and the other columns leaky, and the "gap in flight time" explanation, are my reading of the numbers. DataExplorer itself flagged only `dep_delay`.
