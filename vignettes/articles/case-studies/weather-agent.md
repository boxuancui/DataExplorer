I've profiled the weather data with DataExplorer and built an HTML report. The main result is that **the daily temperature cycle is real, but it isn't enough to forecast with**.

The data is hourly weather for 2013 at three airports (EWR, JFK and LGA), 26,115 rows in all. DataExplorer held out the last 73 days and forecast all of them from one starting point:

| Forecast | Mean absolute error |
|---|---|
| Hour-of-day model | 15.1 |
| Always the training average | 15.2 |
| Repeat the last day | 20.5 |
| Repeat the last value | 23.5 |

**This doesn't show how well you could forecast the next few hours.** Recent temperatures should help much more there, but DataExplorer didn't test that. The errors are also pooled across the airports, so I can't give you one for each.

- **Daily cycle:** hour of day explains 46.7% of the temperature variation within a day, so keep it in the model.
- **Trend:** leave out a straight-line trend; it raised the validation error from 12.5 to 23.4.
- **Gaps:** there are 5 gaps in the hourly record, the longest 6 hours. Fill them before using a model that needs regular steps.
- **Dew point:** it tracks temperature closely (correlation 0.894), but you won't know its future values. Use past readings only.
- **Bad or missing values:** one wind speed reads 1,048 when the rest are 42.6 or lower, so it's probably an error. Wind gust is 79.6% missing.

One year of data also can't show a repeating yearly pattern, so forecasting weeks ahead needs more years.

**How far ahead do you need to forecast?** For hours to a day or two, I'd next build a model for each airport from recent temperatures and hour of day. I'd test it from many starting points against repeating the last value and the last day.

The report's summary, like this one, is AI-written from the DataExplorer findings. Keep the `F*.png` chart files in the same folder as the report, or its charts won't show.

The report is at `[…]/report.html`. That's a temporary folder, so copy the whole folder somewhere permanent if you want to keep it.
