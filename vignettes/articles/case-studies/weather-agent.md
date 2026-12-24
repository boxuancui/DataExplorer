I've explored the weather data with DataExplorer and built an HTML report with charts. **Hour of day alone won't give you a useful temperature forecast.** On the last 73 days, that simple model was off by about 15°F on average, about the same as always guessing the training average.

| Forecast | Mean absolute error (°F) |
|---|---|
| Hour-of-day model | 15.06 |
| Training average | 15.19 |
| Repeat the last day | 20.53 |
| Repeat the last value | 23.46 |

This tests one long 73-day forecast, so it says nothing about accuracy an hour or a day ahead.

**What matters for your forecast**
- **Three series:** the 26,115 rows cover three airports (EWR, JFK and LGA) through 2013. Forecast each one separately.
- **Daily cycle:** hour of day explains 46.7% of the temperature variation within a day, so keep it as an input. Weekday explains none, and adding a trend made the model worse.
- **Dew point:** it tracks temperature closely (correlation 0.894), but you won't know the same-hour value in advance. Use only past readings.
- **Data problems:**
  - There are 5 time gaps, the longest 6 hours.
  - One wind speed of 1,048 mph is almost certainly an error.
  - `wind_gust` is 79.6% missing.

**Next steps**
1. Fill the gaps so each airport has a complete hourly series.
2. Add recent temperatures as inputs, such as 1 and 24 hours earlier, using only readings available when the forecast is made.
3. Test with repeated forecasts through the year, and recompute the simple baselines at the same horizon.

One year of data can't teach a model a repeating yearly cycle, so forecasting months ahead would need more years.

**How far ahead do you need to forecast?** That decides which inputs you can use and which baseline to beat. For the next few hours, recent temperatures will probably matter most; for a day ahead, I'd start with the same hour yesterday plus hour of day.

The report's summary is AI-written from the DataExplorer findings. Everything is in a temporary folder, so copy the report and its `F*.png` charts together if you want to keep them. `F13.png` is an unused extra you can delete.

The report is at `[…]/report.html`.
