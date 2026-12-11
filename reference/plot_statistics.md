# Plot descriptive statistics over time

Produces a standardized diagnostic visualization from the output of
`compute_*_statistics()` functions.

The function displays the temporal evolution of descriptive statistics,
confidence intervals, dispersion and estimation precision for a single
fishing unit (and optionally a single minor stratum).

When raw values are available, additional distribution diagnostics are
automatically displayed.

## Usage

``` r
plot_statistics(data, prefix, minor_strata = NULL)
```

## Arguments

- data:

  Output from a `compute_*_statistics()` function.

- prefix:

  Variable prefix used in the statistics table (e.g.
  `"catch_cpue_per_trip"`).

- minor_strata:

  Optional name of the minor strata column.

## Value

A patchwork object composed of several ggplot panels.
