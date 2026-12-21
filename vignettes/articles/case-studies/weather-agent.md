I profiled `nycflights13::weather` with DataExplorer, using a forecast goal with `temp` as the target. The report is at `report.html` in the working folder, with 8 charts.

**The data:** 26,115 hourly rows and 15 columns, from 2013-01-01 01:00 to 2013-12-30 18:00 (364 days).

**What matters for forecasting temperature:**

1. **There are three series, not one.** The 26,115 rows cover only 8,714 distinct times, because `origin` (the three airports) splits them. Forecast each airport on its own.
2. **There is a strong daily cycle.** Hour of day explains 46.7% of the variation in temperature within a day.
3. **The timestamps have a few gaps.** There are 5 gaps longer than twice the usual hourly step, the longest 0.25 days (6 hours). Fill them or aggregate before using a model that expects regular steps.
4. **The simple trend model did badly, which is surprising.** On the last 20% of each series (73.1 days), a trend + hour-of-day model had a mean absolute error of 44.4, about 89% worse than the 23.5 from repeating the last value. Repeating the last day scored 20.5, and the plain series average scored best at 15.2.
   - My guess at the cause: the training period ends around October, so a straight-line trend fitted on the warming months keeps rising into late autumn. With only one year of data, the yearly cycle can't be learned as a repeating season.
   - What to do: model the yearly cycle directly (for example, sine and cosine terms on the day of the year) and add recent temperatures as inputs. Measure any model against the 20.5 and 15.2 baselines, not only the last value.
5. **Other columns:**
   - **Dew point** tracks temperature closely (correlation 0.894). Its future values aren't known in advance, so only past values can help a forecast.
   - **Wind gust** is 79.6% missing.
   - **Wind speed** is extremely skewed (skewness 68.9), and its histogram runs past 900, which suggests at least one impossible reading to remove.
   - **Year** has only one value and can be dropped. Only 4,980 rows have no missing values.

To be clear about the limits: an AI wrote the summary in the report from the DataExplorer findings. The yearly-cycle explanation is my reading of the results, not something DataExplorer reported. Two charts weren't drawn: the baseline comparison only prints a table, and the gaps finding uses the same time histogram as the date-range finding.

Files are in `/private/var/folders/bc/5q46hvl12c34zscj59mwpmbr0000gn/T/tmp.2ch536FQRT/work/`:
- `report.html`
- F*.png
- charts.R
