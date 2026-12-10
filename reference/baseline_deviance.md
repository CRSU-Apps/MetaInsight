# Produce deviance plots for baseline risk models

Produce deviance plotly plots for baseline risk models. Unlike for
`bayes_model` output, only stem and leverage plots are produced.

## Usage

``` r
baseline_deviance(model, async = FALSE)
```

## Arguments

- model:

  Output model produced by
  [`baseline_model()`](https://apps.crsu.org.uk/MetaInsight/docs/reference/baseline_model.md)

- async:

  Whether or not the function is being used asynchronously. Default
  `FALSE`

## Value

list containing:

- deviance_mtc:

  equivalent summary to that produced by
  [`gemtc::mtc.deviance()`](https://rdrr.io/pkg/gemtc/man/mtc.deviance.html)

- stem_plot:

  plotly object

- lev_plot:

  plotly object

## Examples

``` r
configured_data_path <- system.file("extdata", "configured_data.Rds", package = "metainsight")
configured_data <- readRDS(configured_data_path)

# n_iter, max_iter and check_iter are set low to run quickly, but should
# be left as the default values in real use

fitted_baseline_model <- baseline_model(configured_data = configured_data,
                                        regressor_type = "shared",
                                        n_iter = 120,
                                        max_iter = 120,
                                        check_iter = 10)

baseline_deviance(model = fitted_baseline_model)
#> $deviance_mtc
#> $dev.ab
#>           [,1]      [,2]
#> [1,] 0.8728150 0.9509667
#> [2,] 0.9797322 0.9673389
#> [3,] 1.0257358 0.9095392
#> [4,] 1.1234190 0.8964455
#> [5,] 1.0331033 1.0093579
#> 
#> $fit.ab
#>              [,1]         [,2]
#> [1,] 0.0026942352 0.0122205489
#> [2,] 0.0077485278 0.0005693188
#> [3,] 0.0017979669 0.0009955202
#> [4,] 0.0339673505 0.0011700805
#> [5,] 0.0002014279 0.0001741143
#> 
#> $dev.re
#> NULL
#> 
#> $fit.re
#> NULL
#> 
#> $nd.ab
#> [1] 2 2 2 2 2
#> 
#> $nd.re
#> NULL
#> 
#> attr(,"class")
#> [1] "mtc.deviance"
#> 
#> $stem_plot
#> A marker object has been specified, but markers is not in the mode
#> Adding markers to the mode...
#> A marker object has been specified, but markers is not in the mode
#> Adding markers to the mode...
#> A marker object has been specified, but markers is not in the mode
#> Adding markers to the mode...
#> A marker object has been specified, but markers is not in the mode
#> Adding markers to the mode...
#> A marker object has been specified, but markers is not in the mode
#> Adding markers to the mode...
#> A marker object has been specified, but markers is not in the mode
#> Adding markers to the mode...
#> A marker object has been specified, but markers is not in the mode
#> Adding markers to the mode...
#> A marker object has been specified, but markers is not in the mode
#> Adding markers to the mode...
#> A marker object has been specified, but markers is not in the mode
#> Adding markers to the mode...
#> A marker object has been specified, but markers is not in the mode
#> Adding markers to the mode...
#> 
#> $lev_plot
#> No trace type specified:
#>   Based on info supplied, a 'scatter' trace seems appropriate.
#>   Read more about this trace type -> https://plotly.com/r/reference/#scatter
#> No trace type specified:
#>   Based on info supplied, a 'scatter' trace seems appropriate.
#>   Read more about this trace type -> https://plotly.com/r/reference/#scatter
#> No trace type specified:
#>   Based on info supplied, a 'scatter' trace seems appropriate.
#>   Read more about this trace type -> https://plotly.com/r/reference/#scatter
#> No trace type specified:
#>   Based on info supplied, a 'scatter' trace seems appropriate.
#>   Read more about this trace type -> https://plotly.com/r/reference/#scatter
#> No trace type specified:
#>   Based on info supplied, a 'scatter' trace seems appropriate.
#>   Read more about this trace type -> https://plotly.com/r/reference/#scatter
#> No scatter mode specifed:
#>   Setting the mode to markers
#>   Read more about this attribute -> https://plotly.com/r/reference/#scatter-mode
#> 
```
