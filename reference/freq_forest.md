# Produce a frequentist forest plot

Produce an annotated frequentist forest plot using
[`meta::forest()`](https://wviechtb.github.io/metafor/reference/forest.html)

## Usage

``` r
freq_forest(
  configured_data,
  xmin = NULL,
  xmax = NULL,
  title = "",
  logger = NULL
)
```

## Arguments

- configured_data:

  list. Input dataset created by
  [`setup_configure()`](https://apps.crsu.org.uk/MetaInsight/docs/reference/setup_configure.md)
  or
  [`setup_exclude()`](https://apps.crsu.org.uk/MetaInsight/docs/reference/setup_exclude.md)

- xmin:

  numeric. Minimum x-axis value. Default `NULL` in which case it is
  calculated internally

- xmax:

  numeric. Maximum x-axis value. Default `NULL` in which case it is
  calculated internally

- title:

  character. Title for the plot.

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

freq_forest(configured_data = configured_data)
#> <?xml version="1.0" encoding="UTF-8"?>
#> <svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="-7 24 454 176">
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
#>     <rect width="439.20" height="285.00" style="stroke: none; fill: #FFFFFF;"/>
#>     <defs>
#>       <clipPath id="cpMC4wMHw0MzkuMjB8MC4wMHwyODUuMDA=">
#>         <rect x="0.00" y="0.00" width="439.20" height="285.00"/>
#>       </clipPath>
#>     </defs>
#>     <g clip-path="url(#cpMC4wMHw0MzkuMjB8MC4wMHwyODUuMDA=)">
#>       <text x="2.64" y="114.47" style="font-size: 12.00px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="69.69px" lengthAdjust="spacingAndGlyphs">Treatment</text>
#>       <text x="2.64" y="143.27" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="72.78px" lengthAdjust="spacingAndGlyphs">the_Butcher</text>
#>       <text x="2.64" y="157.67" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="55.84px" lengthAdjust="spacingAndGlyphs">the_Little</text>
#>       <text x="2.64" y="172.07" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="73.95px" lengthAdjust="spacingAndGlyphs">the_Younger</text>
#>       <polygon points="108.52,174.90 278.60,174.90 278.60,124.50 108.52,124.50 " style="stroke-width: 0.75; stroke: none;"/>
#>       <polyline points="108.52,174.90 278.60,174.90 " style="stroke-width: 0.75;"/>
#>       <line x1="108.52" y1="174.90" x2="108.52" y2="178.50" style="stroke-width: 0.75;"/>
#>       <line x1="142.54" y1="174.90" x2="142.54" y2="178.50" style="stroke-width: 0.75;"/>
#>       <line x1="176.55" y1="174.90" x2="176.55" y2="178.50" style="stroke-width: 0.75;"/>
#>       <line x1="210.57" y1="174.90" x2="210.57" y2="178.50" style="stroke-width: 0.75;"/>
#>       <line x1="244.59" y1="174.90" x2="244.59" y2="178.50" style="stroke-width: 0.75;"/>
#>       <line x1="278.60" y1="174.90" x2="278.60" y2="178.50" style="stroke-width: 0.75;"/>
#>       <text x="108.52" y="189.71" text-anchor="middle" style="font-size: 11.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="14.00px" lengthAdjust="spacingAndGlyphs">10</text>
#>       <text x="142.54" y="189.71" text-anchor="middle" style="font-size: 11.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="14.00px" lengthAdjust="spacingAndGlyphs">12</text>
#>       <text x="176.55" y="189.71" text-anchor="middle" style="font-size: 11.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="14.00px" lengthAdjust="spacingAndGlyphs">14</text>
#>       <text x="210.57" y="189.71" text-anchor="middle" style="font-size: 11.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="14.00px" lengthAdjust="spacingAndGlyphs">16</text>
#>       <text x="244.59" y="189.71" text-anchor="middle" style="font-size: 11.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="14.00px" lengthAdjust="spacingAndGlyphs">18</text>
#>       <text x="278.60" y="189.71" text-anchor="middle" style="font-size: 11.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="14.00px" lengthAdjust="spacingAndGlyphs">20</text>
#>       <text x="193.56" y="100.07" text-anchor="middle" style="font-size: 12.00px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="222.59px" lengthAdjust="spacingAndGlyphs">Comparison: other vs 'the_Great'</text>
#>       <text x="193.56" y="114.47" text-anchor="middle" style="font-size: 12.00px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="161.61px" lengthAdjust="spacingAndGlyphs">(Random Effects Model)</text>
#>       <rect x="140.76" y="133.72" width="10.37" height="10.37" style="stroke-width: 0.75; stroke: #BEBEBE; fill: #BEBEBE;"/>
#>       <polyline points="145.94,140.34 145.94,137.46 " style="stroke-width: 0.75;"/>
#>       <polyline points="133.60,138.90 158.28,138.90 " style="stroke-width: 0.75;"/>
#>       <rect x="140.76" y="148.12" width="10.37" height="10.37" style="stroke-width: 0.75; stroke: #BEBEBE; fill: #BEBEBE;"/>
#>       <polyline points="145.94,154.74 145.94,151.86 " style="stroke-width: 0.75;"/>
#>       <polyline points="128.62,153.30 163.26,153.30 " style="stroke-width: 0.75;"/>
#>       <rect x="131.50" y="162.52" width="10.37" height="10.37" style="stroke-width: 0.75; stroke: #BEBEBE; fill: #BEBEBE;"/>
#>       <polyline points="136.68,169.14 136.68,166.26 " style="stroke-width: 0.75;"/>
#>       <polyline points="124.14,167.70 149.23,167.70 " style="stroke-width: 0.75;"/>
#>       <text x="344.90" y="114.47" text-anchor="end" style="font-size: 12.00px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="21.91px" lengthAdjust="spacingAndGlyphs">MD</text>
#>       <text x="344.90" y="143.27" text-anchor="end" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.38px" lengthAdjust="spacingAndGlyphs">12.20</text>
#>       <text x="344.90" y="157.67" text-anchor="end" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.38px" lengthAdjust="spacingAndGlyphs">12.20</text>
#>       <text x="344.90" y="172.07" text-anchor="end" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.38px" lengthAdjust="spacingAndGlyphs">11.66</text>
#>       <text x="436.56" y="114.47" text-anchor="end" style="font-size: 12.00px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="46.17px" lengthAdjust="spacingAndGlyphs">95% CI</text>
#>       <text x="436.56" y="143.27" text-anchor="end" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="85.98px" lengthAdjust="spacingAndGlyphs">[11.47; 12.93]</text>
#>       <text x="436.56" y="157.67" text-anchor="end" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="85.98px" lengthAdjust="spacingAndGlyphs">[11.18; 13.22]</text>
#>       <text x="436.56" y="172.07" text-anchor="end" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="85.98px" lengthAdjust="spacingAndGlyphs">[10.92; 12.39]</text>
#>       <polyline points="2.64,124.50 76.60,124.50 " style="stroke-width: 0.75;"/>
#>       <polyline points="76.60,124.50 108.52,124.50 " style="stroke-width: 0.75;"/>
#>       <polyline points="108.52,124.50 278.60,124.50 " style="stroke-width: 0.75;"/>
#>       <polyline points="278.60,124.50 310.53,124.50 " style="stroke-width: 0.75;"/>
#>       <polyline points="310.53,124.50 344.90,124.50 " style="stroke-width: 0.75;"/>
#>       <polyline points="344.90,124.50 350.57,124.50 " style="stroke-width: 0.75;"/>
#>       <polyline points="350.57,124.50 436.56,124.50 " style="stroke-width: 0.75;"/>
#>       <text x="219.60" y="42.53" text-anchor="middle" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="241.44px" lengthAdjust="spacingAndGlyphs">Between-study standard deviation: 0.47</text>
#>       <text x="219.60" y="59.81" text-anchor="middle" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="286.91px" lengthAdjust="spacingAndGlyphs"> Number of studies: 5, Number of treatments: 4</text>
#>     </g>
#>   </g>
#> </svg>
#> 
```
