# Compute CPUE per trip descriptive statistics

Computes descriptive and precision statistics for fishing-trip CPUE
values, aggregated by year, month, fishing unit and optionally by minor
strata. This function relies on the generic descriptive statistics
engine
[`compute_summary_statistics()`](https://fdiwg.github.io/artfishr/reference/compute_summary_statistics.md).

Unlike
[`compute_cpue()`](https://fdiwg.github.io/artfishr/reference/compute_cpue.md),
which returns aggregated CPUE estimates, this function summarises the
distribution of individual fishing-trip CPUE observations.

## Usage

``` r
compute_cpue_per_trip_statistics(
  landings,
  minor_strata = NULL,
  confidence = 0.9,
  keep_values = TRUE
)
```

## Arguments

- landings:

  A standardized landings dataset.

- minor_strata:

  Optional column name defining the minor strata. Default is `NULL`.

- confidence:

  Confidence level used to compute confidence intervals.Default is
  `0.90`.

- keep_values:

  Logical. Should the original values be returned in the output? Default
  is `TRUE`.

## Value

A tibble containing descriptive statistics.
