# Produce deviance plots

Produce deviance plots using the output of
[`gemtc::mtc.deviance()`](https://rdrr.io/pkg/gemtc/man/mtc.deviance.html)
for Bayesian and covariate models. Because these plots are interactive,
it is not currently possible to download them, although they can be
included in html reports.

## Usage

``` r
bayes_deviance(model, n_adapt = 5000, n_iter = 20000, async = FALSE)

covariate_deviance(...)
```

## Arguments

- model:

  Bayesian model produced by
  [`bayes_model()`](https://apps.crsu.org.uk/MetaInsight/docs/reference/bayes_model.md)
  or
  [`covariate_model()`](https://apps.crsu.org.uk/MetaInsight/docs/reference/covariate_model.md)

- n_adapt:

  numeric. Number of adaptation iterations. Defaults to `5000` and can
  normally be left unchanged

- n_iter:

  numeric. Number of simulation iterations. Defaults to `20000` and can
  normally be left unchanged

- async:

  Whether or not the function is being used asynchronously. Default
  `FALSE`

- ...:

  Parameters passed to `bayes_deviance()`

## Value

A list containing different elements depending on the input model:

When `model` was created by
[`bayes_model()`](https://apps.crsu.org.uk/MetaInsight/docs/reference/bayes_model.md)
containing:

- deviance_mtc:

  results from
  [`gemtc::mtc.deviance()`](https://rdrr.io/pkg/gemtc/man/mtc.deviance.html)
  for model\$mtcResults

- deviance_ume:

  results from
  [`gemtc::mtc.deviance()`](https://rdrr.io/pkg/gemtc/man/mtc.deviance.html)
  for UME model

- scat_plot:

  plotly object

- stem_plot:

  plotly object

- lev_plot:

  plotly object

When `model` was created by
[`covariate_model()`](https://apps.crsu.org.uk/MetaInsight/docs/reference/covariate_model.md)
containing:

- deviance_mtc:

  results from
  [`gemtc::mtc.deviance()`](https://rdrr.io/pkg/gemtc/man/mtc.deviance.html)
  for model\$mtcResults

- stem_plot:

  plotly object

- lev_plot:

  plotly object

## Examples

``` r
configured_data_path <- system.file("extdata", "configured_data.Rds", package = "metainsight")
configured_data <- readRDS(configured_data_path)

# n_adapt and n_iter are set low to run quickly, but should be left as the
# default values in real use

fitted_bayes_model <- bayes_model(configured_data = configured_data,
                                  n_adapt = 100,
                                  n_iter = 100)

bayes_deviance(model = fitted_bayes_model,
               n_adapt = 100,
               n_iter = 100)
#> $deviance_mtc
#> $Dbar
#> [1] 10.28187
#> 
#> $pD
#> [1] 10.02254
#> 
#> $DIC
#> [1] 20.3044
#> 
#> $`data points`
#> [1] 10
#> 
#> $dev.ab
#>                  [,1]      [,2]
#> Constantine 1.0685352 1.1464689
#> Justinian   1.0592065 1.0191852
#> Leo         1.1172999 1.0083778
#> Minerva     1.0141041 1.0217408
#> Nero        0.8816111 0.9453384
#> 
#> $dev.re
#> NULL
#> 
#> $fit.ab
#>                     [,1]         [,2]
#> Constantine 4.423940e-02 0.0464271354
#> Justinian   2.702682e-02 0.0031114160
#> Leo         1.002372e-01 0.0367999175
#> Minerva     4.615663e-06 0.0001830311
#> Nero        5.416286e-04 0.0007617485
#> 
#> $fit.re
#> NULL
#> 
#> $lev.ab
#>                  [,1]      [,2]
#> Constantine 1.0242958 1.1000418
#> Justinian   1.0321797 1.0160737
#> Leo         1.0170627 0.9715779
#> Minerva     1.0140995 1.0215577
#> Nero        0.8810695 0.9445767
#> 
#> $lev.re
#> NULL
#> 
#> $nd.ab
#> Constantine   Justinian         Leo     Minerva        Nero 
#>           2           2           2           2           2 
#> 
#> $nd.re
#> NULL
#> 
#> $fitted
#> $fitted$theta
#>           [,1]      [,2]
#> [1,]  1.061599 12.238699
#> [2,] 15.527027  3.290703
#> [3,]  2.255113 14.367101
#> [4,]  5.500340 17.697887
#> [5,] 16.596273  4.404477
#> 
#> 
#> attr(,"class")
#> [1] "mtc.deviance"
#> 
#> $deviance_ume
#> $Dbar
#> [1] 10.42367
#> 
#> $pD
#> [1] 10.18715
#> 
#> $DIC
#> [1] 20.61082
#> 
#> $`data points`
#> [1] 10
#> 
#> $dev.ab
#>                 [,1]      [,2]
#> Constantine 1.038002 1.0786482
#> Justinian   1.102346 0.9302213
#> Leo         1.040471 0.9659868
#> Minerva     1.072594 1.0660963
#> Nero        1.027698 1.1016034
#> 
#> $dev.re
#> NULL
#> 
#> $fit.ab
#>                     [,1]         [,2]
#> Constantine 0.0782123367 0.0594898510
#> Justinian   0.0002620523 0.0001059147
#> Leo         0.0427190523 0.0252062119
#> Minerva     0.0200915538 0.0000421323
#> Nero        0.0074138564 0.0029750604
#> 
#> $fit.re
#> NULL
#> 
#> $lev.ab
#>                  [,1]      [,2]
#> Constantine 0.9597900 1.0191584
#> Justinian   1.1020843 0.9301154
#> Leo         0.9977522 0.9407806
#> Minerva     1.0525023 1.0660542
#> Nero        1.0202837 1.0986284
#> 
#> $lev.re
#> NULL
#> 
#> $nd.ab
#> Constantine   Justinian         Leo     Minerva        Nero 
#>           2           2           2           2           2 
#> 
#> $nd.re
#> NULL
#> 
#> $fitted
#> $fitted$theta
#>           [,1]      [,2]
#> [1,]  1.048940 12.243807
#> [2,] 15.502661  3.301715
#> [3,]  2.235979 14.372772
#> [4,]  5.522412 17.701014
#> [5,] 16.586212  4.408848
#> 
#> 
#> attr(,"class")
#> [1] "mtc.deviance"
#> 
#> $scat_plot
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
