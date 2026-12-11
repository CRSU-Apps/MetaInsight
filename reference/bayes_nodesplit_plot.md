# Bayesian nodesplitting forest plot

Produce a forest plot from nodesplitting results

## Usage

``` r
bayes_nodesplit_plot(nodesplit, main_analysis = TRUE, logger = NULL)
```

## Arguments

- nodesplit:

  `mtc.nodesplit` object produced by
  [`bayes_nodesplit()`](https://apps.crsu.org.uk/MetaInsight/docs/reference/bayes_nodesplit.md)

- main_analysis:

  logical. Whether the analysis is the main or sensitivity analysis.
  Default `TRUE`.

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
# \donttest{
nodesplit_path <- system.file("extdata", "continuous_nodesplit.csv", package = "metainsight")
loaded_data <- setup_load(data_path = nodesplit_path,
                          outcome = "continuous")

configured_data <- setup_configure(loaded_data = loaded_data,
                                   reference_treatment = "Placebo",
                                   effects = "random",
                                   outcome_measure = "MD",
                                   ranking_option = "good",
                                   seed = 123)

nodesplit_model <- bayes_nodesplit(configured_data,
                                   n_adapt = 100,
                                   n_iter = 100)

bayes_nodesplit_plot(nodesplit_model)
#> <?xml version="1.0" encoding="UTF-8"?>
#> <svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="39 6 510 630">
#>   <g class="svglite">
#>     <defs>
#>       <style type="text/css"><![CDATA[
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
#>     <rect width="576.00" height="720.00" style="stroke: none; fill: #FFFFFF;"/>
#>     <defs>
#>       <clipPath id="cpMC4wMHw1NzYuMDB8MC4wMHw3MjAuMDA=">
#>         <rect x="0.00" y="0.00" width="576.00" height="720.00"/>
#>       </clipPath>
#>     </defs>
#>     <g clip-path="url(#cpMC4wMHw1NzYuMDB8MC4wMHw3MjAuMDA=)">
#>       <text x="47.61" y="85.73" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.67px" lengthAdjust="spacingAndGlyphs">Study</text>
#>       <text x="144.42" y="85.73" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="43.77px" lengthAdjust="spacingAndGlyphs">P-value</text>
#>       <text x="459.93" y="85.73" text-anchor="middle" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="158.95px" lengthAdjust="spacingAndGlyphs">Mean Difference (95% CrI)</text>
#>       <text x="47.61" y="103.73" style="font-size: 12.00px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="159.34px" lengthAdjust="spacingAndGlyphs">Sibutramine vs Placebo</text>
#>       <text x="47.61" y="121.73" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.31px" lengthAdjust="spacingAndGlyphs">direct</text>
#>       <polyline points="277.58,117.36 288.37,117.36 " style="stroke-width: 0.75;"/>
#>       <circle cx="282.60" cy="117.36" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="121.73" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="114.00px" lengthAdjust="spacingAndGlyphs">-1.66 (-1.95, -1.34)</text>
#>       <text x="47.61" y="136.13" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="45.25px" lengthAdjust="spacingAndGlyphs">indirect</text>
#>       <text x="144.42" y="136.13" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.38px" lengthAdjust="spacingAndGlyphs">0.285</text>
#>       <polyline points="273.66,131.76 319.94,131.76 " style="stroke-width: 0.75;"/>
#>       <circle cx="297.19" cy="131.76" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="136.13" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="124.95px" lengthAdjust="spacingAndGlyphs">-0.842 (-2.17, 0.443)</text>
#>       <text x="47.61" y="150.53" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="48.75px" lengthAdjust="spacingAndGlyphs">network</text>
#>       <polyline points="277.32,146.16 287.13,146.16 " style="stroke-width: 0.75;"/>
#>       <circle cx="282.06" cy="146.16" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="150.53" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="114.00px" lengthAdjust="spacingAndGlyphs">-1.70 (-1.96, -1.41)</text>
#>       <text x="47.61" y="168.53" style="font-size: 12.00px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="127.45px" lengthAdjust="spacingAndGlyphs">Orlistat vs Placebo</text>
#>       <text x="47.61" y="186.53" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.31px" lengthAdjust="spacingAndGlyphs">direct</text>
#>       <polyline points="282.82,182.16 299.37,182.16 " style="stroke-width: 0.75;"/>
#>       <circle cx="290.79" cy="182.16" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="186.53" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="121.64px" lengthAdjust="spacingAndGlyphs">-1.20 (-1.65, -0.718)</text>
#>       <text x="47.61" y="200.93" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="45.25px" lengthAdjust="spacingAndGlyphs">indirect</text>
#>       <text x="144.42" y="200.93" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="26.73px" lengthAdjust="spacingAndGlyphs">0.85</text>
#>       <polyline points="269.17,196.56 311.06,196.56 " style="stroke-width: 0.75;"/>
#>       <circle cx="292.74" cy="196.56" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="200.93" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="129.28px" lengthAdjust="spacingAndGlyphs">-1.09 (-2.42, -0.0586)</text>
#>       <text x="47.61" y="215.33" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="48.75px" lengthAdjust="spacingAndGlyphs">network</text>
#>       <polyline points="285.83,210.96 298.11,210.96 " style="stroke-width: 0.75;"/>
#>       <circle cx="291.88" cy="210.96" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="215.33" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="121.64px" lengthAdjust="spacingAndGlyphs">-1.14 (-1.48, -0.790)</text>
#>       <text x="47.61" y="233.33" style="font-size: 12.00px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="157.30px" lengthAdjust="spacingAndGlyphs">Sibutramine vs Orlistat</text>
#>       <text x="47.61" y="251.33" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.31px" lengthAdjust="spacingAndGlyphs">direct</text>
#>       <polyline points="292.15,246.96 315.38,246.96 " style="stroke-width: 0.75;"/>
#>       <circle cx="304.70" cy="246.96" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="251.33" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="124.95px" lengthAdjust="spacingAndGlyphs">-0.418 (-1.13, 0.186)</text>
#>       <text x="47.61" y="265.73" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="45.25px" lengthAdjust="spacingAndGlyphs">indirect</text>
#>       <text x="144.42" y="265.73" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.38px" lengthAdjust="spacingAndGlyphs">0.565</text>
#>       <polyline points="284.22,261.36 313.17,261.36 " style="stroke-width: 0.75;"/>
#>       <circle cx="299.26" cy="261.36" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="265.73" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="132.59px" lengthAdjust="spacingAndGlyphs">-0.724 (-1.57, 0.0608)</text>
#>       <text x="47.61" y="280.13" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="48.75px" lengthAdjust="spacingAndGlyphs">network</text>
#>       <polyline points="295.93,275.76 309.17,275.76 " style="stroke-width: 0.75;"/>
#>       <circle cx="302.02" cy="275.76" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="280.13" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="136.92px" lengthAdjust="spacingAndGlyphs">-0.569 (-0.913, -0.165)</text>
#>       <text x="47.61" y="298.13" style="font-size: 12.00px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="140.33px" lengthAdjust="spacingAndGlyphs">Orli_Sibut vs Orlistat</text>
#>       <text x="47.61" y="316.13" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.31px" lengthAdjust="spacingAndGlyphs">direct</text>
#>       <polyline points="267.12,311.76 302.61,311.76 " style="stroke-width: 0.75;"/>
#>       <circle cx="286.09" cy="311.76" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="316.13" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="121.64px" lengthAdjust="spacingAndGlyphs">-1.47 (-2.54, -0.535)</text>
#>       <text x="47.61" y="330.53" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="45.25px" lengthAdjust="spacingAndGlyphs">indirect</text>
#>       <text x="144.42" y="330.53" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.38px" lengthAdjust="spacingAndGlyphs">0.035</text>
#>       <polyline points="296.75,326.16 371.65,326.16 " style="stroke-width: 0.75;"/>
#>       <circle cx="333.84" cy="326.16" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="330.53" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="112.98px" lengthAdjust="spacingAndGlyphs">1.23 (-0.866, 3.36)</text>
#>       <text x="47.61" y="344.93" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="48.75px" lengthAdjust="spacingAndGlyphs">network</text>
#>       <polyline points="281.02,340.56 311.49,340.56 " style="stroke-width: 0.75;"/>
#>       <circle cx="293.02" cy="340.56" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="344.93" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="129.28px" lengthAdjust="spacingAndGlyphs">-1.08 (-1.75, -0.0341)</text>
#>       <text x="47.61" y="362.93" style="font-size: 12.00px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="172.22px" lengthAdjust="spacingAndGlyphs">Orli_Sibut vs Sibutramine</text>
#>       <text x="47.61" y="380.93" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.31px" lengthAdjust="spacingAndGlyphs">direct</text>
#>       <polyline points="277.37,376.56 319.20,376.56 " style="stroke-width: 0.75;"/>
#>       <circle cx="299.41" cy="376.56" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="380.93" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="124.95px" lengthAdjust="spacingAndGlyphs">-0.716 (-1.96, 0.401)</text>
#>       <text x="47.61" y="395.33" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="45.25px" lengthAdjust="spacingAndGlyphs">indirect</text>
#>       <text x="144.42" y="395.33" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.38px" lengthAdjust="spacingAndGlyphs">0.025</text>
#>       <polyline points="304.34,390.96 382.03,390.96 " style="stroke-width: 0.75;"/>
#>       <circle cx="343.61" cy="390.96" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="395.33" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="112.98px" lengthAdjust="spacingAndGlyphs">1.78 (-0.438, 3.95)</text>
#>       <text x="47.61" y="409.73" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="48.75px" lengthAdjust="spacingAndGlyphs">network</text>
#>       <polyline points="290.39,405.36 318.76,405.36 " style="stroke-width: 0.75;"/>
#>       <circle cx="303.08" cy="405.36" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="409.73" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="124.95px" lengthAdjust="spacingAndGlyphs">-0.509 (-1.22, 0.376)</text>
#>       <text x="47.61" y="427.73" style="font-size: 12.00px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="146.77px" lengthAdjust="spacingAndGlyphs">Metformin vs Placebo</text>
#>       <text x="47.61" y="445.73" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.31px" lengthAdjust="spacingAndGlyphs">direct</text>
#>       <polyline points="261.95,441.36 321.23,441.36 " style="stroke-width: 0.75;"/>
#>       <circle cx="291.09" cy="441.36" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="445.73" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="117.31px" lengthAdjust="spacingAndGlyphs">-1.19 (-2.83, 0.516)</text>
#>       <text x="47.61" y="460.13" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="45.25px" lengthAdjust="spacingAndGlyphs">indirect</text>
#>       <text x="144.42" y="460.13" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="26.73px" lengthAdjust="spacingAndGlyphs">0.19</text>
#>       <polyline points="244.44,455.76 288.59,455.76 " style="stroke-width: 0.75;"/>
#>       <circle cx="268.03" cy="455.76" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="460.13" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="114.00px" lengthAdjust="spacingAndGlyphs">-2.49 (-3.82, -1.33)</text>
#>       <text x="47.61" y="474.53" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="48.75px" lengthAdjust="spacingAndGlyphs">network</text>
#>       <polyline points="259.03,470.16 288.57,470.16 " style="stroke-width: 0.75;"/>
#>       <circle cx="273.67" cy="470.16" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="474.53" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="114.00px" lengthAdjust="spacingAndGlyphs">-2.17 (-3.00, -1.33)</text>
#>       <text x="47.61" y="492.53" style="font-size: 12.00px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="144.72px" lengthAdjust="spacingAndGlyphs">Metformin vs Orlistat</text>
#>       <text x="47.61" y="510.53" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.31px" lengthAdjust="spacingAndGlyphs">direct</text>
#>       <polyline points="264.78,506.16 305.53,506.16 " style="stroke-width: 0.75;"/>
#>       <circle cx="287.33" cy="506.16" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="510.53" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="121.64px" lengthAdjust="spacingAndGlyphs">-1.40 (-2.67, -0.371)</text>
#>       <text x="47.61" y="524.93" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="45.25px" lengthAdjust="spacingAndGlyphs">indirect</text>
#>       <text x="144.42" y="524.93" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.38px" lengthAdjust="spacingAndGlyphs">0.115</text>
#>       <polyline points="288.00,520.56 344.42,520.56 " style="stroke-width: 0.75;"/>
#>       <circle cx="310.77" cy="520.56" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="524.93" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="124.95px" lengthAdjust="spacingAndGlyphs">-0.0750 (-1.36, 1.82)</text>
#>       <text x="47.61" y="539.33" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="48.75px" lengthAdjust="spacingAndGlyphs">network</text>
#>       <polyline points="275.90,534.96 308.47,534.96 " style="stroke-width: 0.75;"/>
#>       <circle cx="294.25" cy="534.96" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="539.33" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="121.64px" lengthAdjust="spacingAndGlyphs">-1.01 (-2.04, -0.205)</text>
#>       <text x="47.61" y="557.33" style="font-size: 12.00px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="176.61px" lengthAdjust="spacingAndGlyphs">Metformin vs Sibutramine</text>
#>       <text x="47.61" y="575.33" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="34.31px" lengthAdjust="spacingAndGlyphs">direct</text>
#>       <polyline points="295.24,570.96 353.17,570.96 " style="stroke-width: 0.75;"/>
#>       <circle cx="326.77" cy="570.96" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="575.33" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="120.62px" lengthAdjust="spacingAndGlyphs">0.829 (-0.951, 2.32)</text>
#>       <text x="47.61" y="589.73" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="45.25px" lengthAdjust="spacingAndGlyphs">indirect</text>
#>       <text x="144.42" y="589.73" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="26.73px" lengthAdjust="spacingAndGlyphs">0.12</text>
#>       <polyline points="276.92,585.36 314.98,585.36 " style="stroke-width: 0.75;"/>
#>       <circle cx="294.74" cy="585.36" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="589.73" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="124.95px" lengthAdjust="spacingAndGlyphs">-0.980 (-1.99, 0.163)</text>
#>       <text x="47.61" y="604.13" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="48.75px" lengthAdjust="spacingAndGlyphs">network</text>
#>       <polyline points="287.94,599.76 318.02,599.76 " style="stroke-width: 0.75;"/>
#>       <circle cx="304.16" cy="599.76" r="2.88" style="stroke-width: 0.75; fill: #FFFFFF;"/>
#>       <text x="391.47" y="604.13" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="124.95px" lengthAdjust="spacingAndGlyphs">-0.448 (-1.36, 0.335)</text>
#>       <polyline points="312.10,614.16 312.10,88.56 " style="stroke-width: 0.75;"/>
#>       <polyline points="241.23,606.96 382.96,606.96 " style="stroke-width: 0.75;"/>
#>       <polyline points="241.23,614.16 241.23,606.96 " style="stroke-width: 0.75;"/>
#>       <polyline points="382.96,614.16 382.96,606.96 " style="stroke-width: 0.75;"/>
#>       <text x="312.10" y="625.73" text-anchor="middle" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="7.64px" lengthAdjust="spacingAndGlyphs">0</text>
#>       <text x="241.23" y="625.73" text-anchor="middle" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="11.97px" lengthAdjust="spacingAndGlyphs">-4</text>
#>       <text x="382.96" y="625.73" text-anchor="middle" style="font-size: 12.00px; font-family: &quot;DejaVu Sans&quot;;" textLength="7.64px" lengthAdjust="spacingAndGlyphs">4</text>
#>       <text x="302.40" y="26.13" text-anchor="middle" style="font-size: 14.40px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="306.81px" lengthAdjust="spacingAndGlyphs">Inconsistency test with nodesplitting </text>
#>       <text x="302.40" y="43.41" text-anchor="middle" style="font-size: 14.40px; font-weight: bold; font-family: &quot;DejaVu Sans&quot;;" textLength="167.02px" lengthAdjust="spacingAndGlyphs">model for all studies</text>
#>     </g>
#>   </g>
#> </svg>
#> 
# }
```
