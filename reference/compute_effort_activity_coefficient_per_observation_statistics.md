# Compute activity coefficient descriptive statistics

Computes descriptive and precision statistics on individual activity
coefficient values. This function relies on the generic descriptive
statistics engine
[`compute_summary_statistics()`](https://fdiwg.github.io/artfishr/reference/compute_summary_statistics.md).

Unlike
[`compute_effort_activity_coefficient()`](https://fdiwg.github.io/artfishr/reference/compute_effort_activity_coefficient.md),
which returns aggregated activity coefficient estimates, this function
summarises the distribution of coefficient values at observation level.

For fisher interview data, one observation corresponds to one fisher
interview and the activity coefficient is computed as the ratio between
fishing duration and the fishing reference period.

For boat counting data, one observation corresponds to one boat counting
event and the activity coefficient is computed as the ratio between
fleet engagement number and fleet engagement maximum.

## Usage

``` r
compute_effort_activity_coefficient_per_observation_statistics(
  effort,
  effort_source = c("fisher_interview", "boat_counting"),
  minor_strata = NULL,
  confidence = 0.9,
  keep_values = TRUE
)
```

## Arguments

- effort:

  A standardized effort dataset.

- effort_source:

  Source of effort observations.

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
