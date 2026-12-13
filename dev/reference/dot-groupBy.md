# Group a feature for breakdown

Prepare the `by` feature for plots that break down distributions.
Numeric and date features are split into 5 equal ranges; other features
are returned as is.

## Usage

``` r
.groupBy(x)
```

## Arguments

- x:

  input vector.

## Value

a factor for numeric and date features, otherwise `x`.
