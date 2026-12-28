# Profile missing values

Analyze missing value profile

## Usage

``` r
profile_missing(data)
```

## Arguments

- data:

  input data

## Value

the number and share of missing values of each feature, in input data
class (a data.frame for a vector, a plain tibble for a grouped one).

## See also

[plot_missing](https://boxuancui.github.io/DataExplorer/reference/plot_missing.md)

## Examples

``` r
profile_missing(airquality)
#>   feature num_missing pct_missing
#> 1   Ozone          37  0.24183007
#> 2 Solar.R           7  0.04575163
#> 3    Wind           0  0.00000000
#> 4    Temp           0  0.00000000
#> 5   Month           0  0.00000000
#> 6     Day           0  0.00000000
```
