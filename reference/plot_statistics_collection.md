# Generate a collection of statistics plots

Recursively applies
[`plot_statistics()`](https://fdiwg.github.io/artfishr/reference/plot_statistics.md)
over one or several grouping variables and returns the resulting plots
as a nested named list.

## Usage

``` r
plot_statistics_collection(data, prefix, minor_strata = NULL, by = NULL)
```

## Arguments

- data:

  Output from a `compute_*_statistics()` function.

- prefix:

  Variable prefix used in the statistics table (e.g.
  `"catch_cpue_per_trip"`).

- minor_strata:

  Optional name of the minor strata column.

- by:

  Character vector defining the grouping hierarchy

## Value

A nested named list of patchwork objects.
