# Compute descriptive summary statistics

Computes a set of descriptive summary statistics from a numeric vector.
This function provides the generic engine used internally to compute
descriptive statistics for specific indicators of interest (e.g.
[`compute_cpue_per_trip_statistics()`](https://fdiwg.github.io/artfishr/reference/compute_cpue_per_trip_statistics.md),
[`compute_effort_activity_coefficient_per_observation_statistics()`](https://fdiwg.github.io/artfishr/reference/compute_effort_activity_coefficient_per_observation_statistics.md)).

## Usage

``` r
compute_summary_statistics(x, confidence = 0.9, keep_values = TRUE)
```

## Arguments

- x:

  A numeric vector.

- confidence:

  Confidence level used to compute confidence intervals.Default is
  `0.90`.

- keep_values:

  Logical. Should the original values be returned in the output? Default
  is `TRUE`.

## Value

A tibble containing descriptive statistics.
