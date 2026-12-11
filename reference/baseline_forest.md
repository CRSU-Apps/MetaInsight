# Produce a forest plot for baseline risk models

Produce a forest plot for a baseline risk model using
[`gemtc::blobbogram()`](https://rdrr.io/pkg/gemtc/man/blobbogram.html)

## Usage

``` r
baseline_forest(
  model,
  xmin = NULL,
  xmax = NULL,
  title = "Baseline risk regression analysis",
  ranking = FALSE,
  logger = NULL
)
```

## Arguments

- model:

  Output produced by
  [`baseline_model()`](https://apps.crsu.org.uk/MetaInsight/docs/reference/baseline_model.md)

- xmin:

  numeric. Minimum x-axis value. Default `NULL` in which case it is
  calculated internally

- xmax:

  numeric. Maximum x-axis value. Default `NULL` in which case it is
  calculated internally

- title:

  character. Title for the plot. Defaults to
  `Baseline risk regression analysis`

- ranking:

  logical. Whether the function is being used in `baseline_ranking`

- logger:

  Stores all notification messages to be displayed in the Log Window.
  Insert the logger reactive list here for running in shiny, otherwise
  leave the default `NULL`

## Value

html. Contains the svg string to generate the plot. This will display
the plot when at the end of a quarto or rmarkdown chunk. To view in the
viewer panel of Rstudio, use
[`htmltools::browsable()`](https://rstudio.github.io/htmltools/reference/browsable.html).
The output can be saved using
[`write_plot()`](https://apps.crsu.org.uk/MetaInsight/docs/reference/write_plot.md).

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

baseline_forest(model = fitted_baseline_model)
#> <?xml version="1.0" encoding="UTF-8"?>
#> <svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="-1 15 470 201">
#>   <g class="svglite">
#>     <defs>
#>       <style type="text/css"><![CDATA[
#>     @import url("https://fonts.googleapis.com/css2?family=Arimo:wght@400;700&display=swap");
#>     .svglite line, .svglite polyline, .svglite polygon, .svglite path, .svglite rect, .svglite circle {
#>       fill: none;
#>       stroke: #000000;
#>       stroke-linecap: round;
#>       stroke-linejoin: round;
#>       stroke-miterlimit: 10.00;
#>     }
#>     .svglite text {
#>       white-space: pre;
#>     }
#>     .svglite g.glyphgroup path {
#>       fill: inherit;
#>       stroke: none;
#>     }
#>   ]]></style>
#>     </defs>
#>     <rect width="460.80" height="285.00" style="stroke: none; fill: #FFFFFF;"/>
#>     <defs>
#>       <clipPath id="cpMC4wMHw0NjAuODB8MC4wMHwyODUuMDA=">
#>         <rect x="0.00" y="0.00" width="460.80" height="285.00"/>
#>       </clipPath>
#>     </defs>
#>     <g clip-path="url(#cpMC4wMHw0NjAuODB8MC4wMHwyODUuMDA=)">
#>       <text x="396.22" y="95.03" text-anchor="middle" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="157.34px" lengthAdjust="spacingAndGlyphs">Mean difference (95% CrI)</text>
#>       <text x="8.09" y="113.03" style="font-size: 12.00px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="172.89px" lengthAdjust="spacingAndGlyphs">Compared with the_Great</text>
#>       <text x="8.09" y="131.03" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="73.95px" lengthAdjust="spacingAndGlyphs">the_Younger</text>
#>       <polyline points="253.85,126.66 322.70,126.66 " style="stroke-width: 0.75;"/>
#>       <circle cx="268.52" cy="126.66" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="339.72" y="131.03" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="112.98px" lengthAdjust="spacingAndGlyphs">12.5 (-0.967, 62.2)</text>
#>       <text x="8.09" y="145.43" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="72.78px" lengthAdjust="spacingAndGlyphs">the_Butcher</text>
#>       <polyline points="246.92,141.06 275.20,141.06 " style="stroke-width: 0.75;"/>
#>       <circle cx="267.92" cy="141.06" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="339.72" y="145.43" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="105.34px" lengthAdjust="spacingAndGlyphs">11.9 (-7.32, 18.6)</text>
#>       <text x="8.09" y="159.83" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="55.84px" lengthAdjust="spacingAndGlyphs">the_Little</text>
#>       <polyline points="193.57,155.46 286.37,155.46 " style="stroke-width: 0.75;"/>
#>       <circle cx="266.57" cy="155.46" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="339.72" y="159.83" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="105.34px" lengthAdjust="spacingAndGlyphs">10.7 (-56.3, 28.9)</text>
#>       <polyline points="254.90,169.86 254.90,97.86 " style="stroke-width: 0.75;"/>
#>       <polyline points="189.49,162.66 331.22,162.66 " style="stroke-width: 0.75;"/>
#>       <polyline points="189.49,169.86 189.49,162.66 " style="stroke-width: 0.75;"/>
#>       <polyline points="331.22,169.86 331.22,162.66 " style="stroke-width: 0.75;"/>
#>       <text x="254.90" y="181.43" text-anchor="middle" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="7.64px" lengthAdjust="spacingAndGlyphs">0</text>
#>       <text x="189.49" y="181.43" text-anchor="middle" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="19.61px" lengthAdjust="spacingAndGlyphs">-60</text>
#>       <text x="331.22" y="181.43" text-anchor="middle" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="15.28px" lengthAdjust="spacingAndGlyphs">70</text>
#>       <text x="244.80" y="34.77" text-anchor="middle" style="font-size: 14.40px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="266.36px" lengthAdjust="spacingAndGlyphs">Baseline risk regression analysis</text>
#>       <text x="244.80" y="53.33" text-anchor="middle" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="245.25px" lengthAdjust="spacingAndGlyphs">Between-study standard deviation: 5.04 </text>
#>       <text x="244.80" y="67.73" text-anchor="middle" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="204.61px" lengthAdjust="spacingAndGlyphs"> 95% credible interval: 0.4 , 21.42</text>
#>       <text x="244.80" y="205.58" text-anchor="middle" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="197.39px" lengthAdjust="spacingAndGlyphs">Value for baseline risk set at 3.3 </text>
#>     </g>
#>   </g>
#> </svg>
#> 
```
