# Analysis of heterogeneity

Produce a table containing heterogeneity statistics for Bayesian models
using
[`gemtc::mtc.anohe()`](https://rdrr.io/pkg/gemtc/man/mtc.anohe.html)

## Usage

``` r
bayes_anohe(model, n_adapt = 5000, n_iter = 20000, logger = NULL)
```

## Arguments

- model:

  list. Object created by
  [`bayes_model()`](https://apps.crsu.org.uk/MetaInsight/docs/reference/bayes_model.md)

- n_adapt:

  numeric. Number of adaptation iterations for each of the models fitted
  by
  [`gemtc::mtc.anohe()`](https://rdrr.io/pkg/gemtc/man/mtc.anohe.html).
  Default 5000.

- n_iter:

  numeric. Number of iterations for each of the models fitted by
  [`gemtc::mtc.anohe()`](https://rdrr.io/pkg/gemtc/man/mtc.anohe.html).
  Default 20000.

- logger:

  Stores all notification messages to be displayed in the Log Window.
  Insert the logger reactive list here for running in shiny, otherwise
  leave the default `NULL`

## Value

Data frame of pairwise and global heterogeneity statistics, with columns
`t1`, `t2`, `i2.pair`, `i2.cons`, and `incons.p`.

## Examples

``` r
configured_data_path <- system.file("extdata", "configured_data.Rds", package = "metainsight")
configured_data <- readRDS(configured_data_path)

fitted_bayes_model <- bayes_model(configured_data = configured_data,
                                  n_adapt = 100,
                                  n_iter = 100)

# n_adapt and n_iter are set low to run quickly, but should be left as the
# default values in real use
bayes_anohe(model = fitted_bayes_model,
            n_adapt = 100,
            n_iter = 100)
#> Compiling model graph
#>    Resolving undeclared variables
#>    Allocating nodes
#> Graph information:
#>    Fully observed stochastic nodes: 10
#>    Unobserved stochastic nodes: 10
#>    Total graph size: 111
#> 
#> Initializing model
#> 
#> Compiling model graph
#>    Resolving undeclared variables
#>    Allocating nodes
#> Graph information:
#>    Fully observed stochastic nodes: 10
#>    Unobserved stochastic nodes: 14
#>    Total graph size: 140
#> 
#> Initializing model
#> 
#> Compiling model graph
#>    Resolving undeclared variables
#>    Allocating nodes
#> Graph information:
#>    Fully observed stochastic nodes: 10
#>    Unobserved stochastic nodes: 14
#>    Total graph size: 156
#> 
#> Initializing model
#> 
#>            t1          t2    i2.pair    i2.cons incons.p
#> 1 the_Butcher   the_Great  0.0000000  0.0000000       NA
#> 2   the_Great  the_Little         NA         NA       NA
#> 3   the_Great the_Younger 88.4612729 88.3868525       NA
#> 4      Global           -  0.7753509  0.7723764       NA
```
