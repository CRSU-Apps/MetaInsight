# Compare treatment pairs

Produce a table of comparisons of all treatment pairs for baseline risk
models using
[`bnma::relative.effects.table()`](https://rdrr.io/pkg/bnma/man/relative.effects.table.html)

## Usage

``` r
baseline_compare(model, logger = NULL)
```

## Arguments

- model:

  list. Object produced by
  [`baseline_model()`](https://apps.crsu.org.uk/MetaInsight/docs/reference/baseline_model.md)

- logger:

  Stores all notification messages to be displayed in the Log Window.
  Insert the logger reactive list here for running in shiny, otherwise
  leave the default `NULL`

## Value

Relative effects table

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

baseline_compare(model = fitted_baseline_model)
#>             the_Great               the_Younger            
#> the_Great   "the_Great"             "12.49 (-0.97, 62.19)" 
#> the_Younger "-12.49 (-62.19, 0.97)" "the_Younger"          
#> the_Butcher "-11.94 (-18.62, 7.32)" "0.49 (-15.13, 69.61)" 
#> the_Little  "-10.7 (-28.86, 56.25)" "1.51 (-24.51, 111.61)"
#>             the_Butcher             the_Little              
#> the_Great   "11.94 (-7.32, 18.62)"  "10.7 (-56.25, 28.86)"  
#> the_Younger "-0.49 (-69.61, 15.13)" "-1.51 (-111.61, 24.51)"
#> the_Butcher "the_Butcher"           "-1.04 (-58.24, 15.56)" 
#> the_Little  "1.04 (-15.56, 58.24)"  "the_Little"            
```
