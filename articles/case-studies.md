# Case studies

Each case study takes a well-known dataset and a one-line request, as a
user would type it to an AI coding agent. It shows what
[`agent_report()`](https://boxuancui.github.io/DataExplorer/reference/agent_report.md)
found, evaluated when this site was built, and the reply that Claude
Code wrote after following the DataExplorer skill, quoted unedited apart
from the paths of temporary folders. Each one then lists what the agent
got right and what it missed.

| Dataset | Size | Goal | Headline findings | Case study |
|----|----|----|----|----|
| [`AmesHousing::ames_raw`](https://rdrr.io/pkg/AmesHousing/man/ames_raw.html) | 2,930 × 82 | explore, then predict `SalePrice` | `Pool QC` (99.6%), `Alley` and `Fence` mostly missing; the five garage columns missing for the same houses; one garage built in 2207; `SalePrice` skewed (1.74); `Order` and `PID` are identifiers | [House prices](https://boxuancui.github.io/DataExplorer/articles/case-ames-housing.md) |
| [`nycflights13::flights`](https://rdrr.io/pkg/nycflights13/man/flights.html) | 336,776 × 19 | predict `arr_delay` | `dep_delay` almost determines `arr_delay` (r = 0.915), so it may leak the outcome; `arr_delay` skewed; almost perfectly correlated columns | [Flight delays](https://boxuancui.github.io/DataExplorer/articles/case-flight-delays.md) |
| [`datasets::penguins_raw`](https://rdrr.io/r/datasets/penguins.html) | 344 × 17 | cluster | `Body Mass (g)` has 1,450 times the standard deviation of `Delta 15 N (o/oo)`; `Sample Number` only counts up and is left out; two groups, weakly separated (silhouette 0.463); `Comments` 84.3% missing; two constant columns | [Penguin groups](https://boxuancui.github.io/DataExplorer/articles/case-penguins.md) |
| [`nycflights13::weather`](https://rdrr.io/pkg/nycflights13/man/weather.html) | 26,115 × 15 | forecast `temp` | three airports’ series in one table; uneven hourly steps with gaps; one wind speed of 1,048; the hour of the day explains 47.3% of `temp`’s variance within a day; `wind_gust` 79.6% missing | [Weather forecast](https://boxuancui.github.io/DataExplorer/articles/case-weather-forecast.md) |
