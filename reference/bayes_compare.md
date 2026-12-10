# Compare treatment pairs

Produce a table of comparisons of all treatment pairs for Bayesian
models using
[`gemtc::relative.effect.table()`](https://rdrr.io/pkg/gemtc/man/relative.effect.table.html)

## Usage

``` r
bayes_compare(model, logger = NULL)

covariate_compare(...)
```

## Arguments

- model:

  list. Object created by
  [`bayes_model()`](https://apps.crsu.org.uk/MetaInsight/docs/reference/bayes_model.md)
  or
  [`covariate_model()`](https://apps.crsu.org.uk/MetaInsight/docs/reference/covariate_model.md)

- logger:

  Stores all notification messages to be displayed in the Log Window.
  Insert the logger reactive list here for running in shiny, otherwise
  leave the default `NULL`

- ...:

  Parameters passed to `bayes_compare()`

## Value

Relative effects table

## Examples

``` r
configured_data_path <- system.file("extdata", "configured_data.Rds", package = "metainsight")
configured_data <- readRDS(configured_data_path)

# n_adapt and n_iter are set low to run quickly, but should be left as the
# default values in real use

fitted_bayes_model <- bayes_model(configured_data = configured_data,
                                  n_adapt = 100,
                                  n_iter = 100)

bayes_compare(model = fitted_bayes_model)
#>                     the_Butcher              the_Great          the_Little
#> the_Butcher         the_Butcher -12.26 (-15.23, -9.92) -0.04 (-5.95, 4.43)
#> the_Great   12.26 (9.92, 15.23)              the_Great 12.16 (8.47, 16.73)
#> the_Little   0.04 (-4.43, 5.95) -12.16 (-16.73, -8.47)          the_Little
#> the_Younger  0.53 (-3.56, 6.85)  -11.6 (-14.88, -7.76)  0.59 (-5.13, 6.29)
#>                     the_Younger
#> the_Butcher -0.53 (-6.85, 3.56)
#> the_Great    11.6 (7.76, 14.88)
#> the_Little  -0.59 (-6.29, 5.13)
#> the_Younger         the_Younger
```
