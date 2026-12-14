Geog6300: Lab 6
================

## Regression

``` r
library(sf)
library(tidyverse)
library(tmap)
```

**Overview:** This lab focuses on regression techniques. You’ll be
analyzing the association of various land cover, vegetation, climate,
and terrain characteristics with summer land surface temperature (LST)
in tracts across California, Oregon, and Washington. The goal is to
understand which characteristics of places are associated with urban
heat, and how well a linear regression model can explain it.

### Data and research questions

Let’s import the dataset.

``` r
lab6_data<-st_read("data/lab6_gee_lstdata.gpkg") 
```

    ## Reading layer `lab6_gee_lstdata' from data source 
    ##   `C:\Users\dj98x\Documents\GitHub\David-Lab2-Repo\data\lab6_gee_lstdata.gpkg' 
    ##   using driver `GPKG'
    ## Simple feature collection with 11837 features and 20 fields
    ## Geometry type: MULTIPOLYGON
    ## Dimension:     XY
    ## Bounding box:  xmin: -2356114 ymin: -364417.2 xmax: -1545551 ymax: 1565791
    ## Projected CRS: USA_Contiguous_Albers_Equal_Area_Conic

The variables in the dataset are:

- GISJOIN: Unique tract identifier from NHGIS (2024)
- lst_c: Land surface temperature (C), the median of clear-sky Landsat
  8/9 observations from June-August 2021. This is the thermal “skin”
  temperature of the surface at the satellite overpass (late morning),
  not air temperature.
- ndvi: Normalized difference vegetation index from Landsat (June-August
  2021 median). Values range from -1 to 1, with higher values indicating
  more vegetation.
- ndbi: Normalized difference built-up index from Landsat (June-August
  2021 median). Higher values indicate more built-up or bare surfaces.
- ndwi: Normalized difference water index from Landsat (June-August 2021
  median). Higher values indicate more water or moisture.
- impervious_pct: Percent of the 30 m pixel covered by impervious
  surface (data from the 2021 National Land Cover Database)
- tree_cover_pct: Percent tree canopy cover (data from MODIS Vegetation
  Continuous Fields, 250 m resolution)
- prism_tmean_c: Mean air temperature (C) from June-August 2021 (data
  from PRISM, 4 km resolution)
- prism_ppt_mm: Total precipitation (mm) from June-August 2021 (data
  from PRISM, 4 km resolution)
- elevation: Elevation in meters (data from the Shuttle Radar Topography
  Mission/NASA)
- slope: Terrain slope in degrees, derived from the elevation data
- nlcd_class/nlcd_label: Land cover class code and label (data from the
  2021 National Land Cover Database)
- developed: 1 if the land cover class at the centroid is one of the
  NLCD developed classes (21-24), 0 otherwise

Our primary research question is how the vegetation, land cover,
climate, and terrain variables in our dataset are predictive of land
surface temperature. Note that the variables come from different sources
at different spatial resolutions, and that the sample is dominated by
developed areas (a large majority of tracts are in developed land cover
classes), so our results speak most directly to urban and suburban heat.

### Part 1: Analysis of summer 2021 data

We will start by exploring the distribution of our variables.

**Question 1** *Create histograms for LST, NDVI, impervious surface,
tree cover, precipitation, slope, and elevation. Based on these graphs,
assess the normality of these variables.*

``` r
# Select the variables for the histograms
hist_data <- lab6_data %>%
  st_drop_geometry() %>%
  select(lst_c, ndvi, impervious_pct, tree_cover_pct,
         prism_ppt_mm, slope, elevation) %>%
  pivot_longer(
    cols = everything(),
    names_to = "variable",
    values_to = "value"
  )

# Create histograms
ggplot(hist_data, aes(x = value)) +
  geom_histogram(bins = 30, fill = "steelblue",
                 color = "black", na.rm = TRUE) +
  facet_wrap(~variable, scales = "free", ncol = 2) +
  labs(
    title = "Distributions of Summer 2021 Environmental Variables",
    x = "Value",
    y = "Frequency"
  ) +
  theme_minimal()
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

{Elevation, total precipitation, tree coverage, and slope are all very
obvious non-normal distributions. Impervious surfaces are also not
normal, but if the dataset had been filtered for only 30 m pixel counts
which contained an impervious surface to begin with, it would likely
appear normal with a slight right skew. Land surface temperature is
mostly normal with a very slight right skew. Normalized difference in
vegetation is somewhere between abormal and normal, definitely more
abnormal than land surface temperature, and has a fairly strong left
skew.}

**Question 2** *Use tmap to map these same variables using “fisher” as
the classification method/style. For an extra challenge, use
`tmap_arrange` to plot all maps in a single figure.*

``` r
# Set tmap to plotting mode
tmap_mode("plot")
```

    ## ℹ tmap modes "plot" - "view"
    ## ℹ toggle with `tmap::ttm()`

``` r
# Create individual maps for each variable

map_lst <- tm_shape(lab6_data) +
  tm_polygons("lst_c",
              style = "fisher",
              title = "LST (°C)") +
  tm_layout(main.title = "Summer Land Surface Temperature")
```

    ## 
    ## ── tmap v3 code detected ───────────────────────────────────────────────────────
    ## [v3->v4] `tm_polygons()`: instead of `style = "fisher"`, use fill.scale =
    ## `tm_scale_intervals()`.
    ## ℹ Migrate the argument(s) 'style' to 'tm_scale_intervals(<HERE>)'[v3->v4] `tm_polygons()`: migrate the argument(s) related to the legend of the
    ## map variable `fill` namely 'title' to 'fill.legend = tm_legend(<HERE>)'[v3->v4] `tm_layout()`: use `tm_title()` instead of `tm_layout(main.title = )`

``` r
map_ndvi <- tm_shape(lab6_data) +
  tm_polygons("ndvi",
              style = "fisher",
              title = "NDVI") +
  tm_layout(main.title = "Vegetation Index")
```

    ## [v3->v4] `tm_polygons()`: migrate the argument(s) related to the legend of the
    ## map variable `fill` namely 'title' to 'fill.legend = tm_legend(<HERE>)'
    ## [v3->v4] `tm_layout()`: use `tm_title()` instead of `tm_layout(main.title = )`

``` r
map_impervious <- tm_shape(lab6_data) +
  tm_polygons("impervious_pct",
              style = "fisher",
              title = "Impervious Surface (%)") +
  tm_layout(main.title = "Impervious Surface")
```

    ## [v3->v4] `tm_polygons()`: migrate the argument(s) related to the legend of the
    ## map variable `fill` namely 'title' to 'fill.legend = tm_legend(<HERE>)'
    ## [v3->v4] `tm_layout()`: use `tm_title()` instead of `tm_layout(main.title = )`

``` r
map_tree <- tm_shape(lab6_data) +
  tm_polygons("tree_cover_pct",
              style = "fisher",
              title = "Tree Cover (%)") +
  tm_layout(main.title = "Tree Cover")
```

    ## [v3->v4] `tm_polygons()`: migrate the argument(s) related to the legend of the
    ## map variable `fill` namely 'title' to 'fill.legend = tm_legend(<HERE>)'
    ## [v3->v4] `tm_layout()`: use `tm_title()` instead of `tm_layout(main.title = )`

``` r
map_ppt <- tm_shape(lab6_data) +
  tm_polygons("prism_ppt_mm",
              style = "fisher",
              title = "Precipitation (mm)") +
  tm_layout(main.title = "Summer Precipitation")
```

    ## [v3->v4] `tm_polygons()`: migrate the argument(s) related to the legend of the
    ## map variable `fill` namely 'title' to 'fill.legend = tm_legend(<HERE>)'
    ## [v3->v4] `tm_layout()`: use `tm_title()` instead of `tm_layout(main.title = )`

``` r
map_slope <- tm_shape(lab6_data) +
  tm_polygons("slope",
              style = "fisher",
              title = "Slope (degrees)") +
  tm_layout(main.title = "Terrain Slope")
```

    ## [v3->v4] `tm_polygons()`: migrate the argument(s) related to the legend of the
    ## map variable `fill` namely 'title' to 'fill.legend = tm_legend(<HERE>)'
    ## [v3->v4] `tm_layout()`: use `tm_title()` instead of `tm_layout(main.title = )`

``` r
map_elevation <- tm_shape(lab6_data) +
  tm_polygons("elevation",
              style = "fisher",
              title = "Elevation (meters)") +
  tm_layout(main.title = "Elevation")
```

    ## [v3->v4] `tm_polygons()`: migrate the argument(s) related to the legend of the
    ## map variable `fill` namely 'title' to 'fill.legend = tm_legend(<HERE>)'
    ## [v3->v4] `tm_layout()`: use `tm_title()` instead of `tm_layout(main.title = )`

``` r
# Arrange all seven maps into one figure
map<-tmap_arrange(
  map_lst,
  map_ndvi,
  map_impervious,
  map_tree,
  map_ppt,
  map_slope,
  map_elevation,
  ncol = 4,
  nrow = 2
)

png(filename="tmap_arranged.png", width = 32, height = 20, units = "in", res = 300)
print(map)
```

    ## [`tm_scale_intervals()`] Variable(s) "fill" contains positive and negative
    ## values, so midpoint is set to 0. Set midpoint = NA to show the full range of
    ## visual values.
    ## This message is displayed once per session.

``` r
dev.off()
```

    ## png 
    ##   2

**Question 3** *Based on the maps from question 2, summarise major
patterns you see in the spatial distribution of these data from any of
your variables of interest. How do they appear to be associated with the
LST variable?*

{LST is very strongly inversely correlated with precipitation. It is
less inversely correlated with vegetation, but that pattern still
remains. Impervious surfaces do not seem to be a notable indicator for
anything relative to land surface temperature. There is a general degree
of positive correlation between LST and elevation. Terrain slope seems
to have a fairly inverse relationship with LST, as well.}

**Question 4** *Create univariate models for each of the variables
listed in question 1, with LST as the dependent variable. Print the
summary of each model. Write a summary of those results that indicates
the direction, magnitude, and significance for each model coefficient.*

``` r
# Model 1: LST and NDVI
model_ndvi <- lm(lst_c ~ ndvi, data = lab6_data)
summary(model_ndvi)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ ndvi, data = lab6_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -27.058  -2.685  -0.034   2.657  19.114 
    ## 
    ## Coefficients:
    ##              Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)  51.58466    0.09442   546.3   <2e-16 ***
    ## ndvi        -25.01029    0.24042  -104.0   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 4.56 on 11835 degrees of freedom
    ## Multiple R-squared:  0.4776, Adjusted R-squared:  0.4776 
    ## F-statistic: 1.082e+04 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
# Model 2: LST and Impervious Surface
model_impervious <- lm(lst_c ~ impervious_pct, data = lab6_data)
summary(model_impervious)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ impervious_pct, data = lab6_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -30.4223  -3.6406   0.1517   3.1178  25.4533 
    ## 
    ## Coefficients:
    ##                 Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)    40.371928   0.113320  356.27   <2e-16 ***
    ## impervious_pct  0.053475   0.002178   24.55   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 6.155 on 11835 degrees of freedom
    ## Multiple R-squared:  0.04848,    Adjusted R-squared:  0.0484 
    ## F-statistic:   603 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
# Model 3: LST and Tree Cover
model_tree <- lm(lst_c ~ tree_cover_pct, data = lab6_data)
summary(model_tree)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ tree_cover_pct, data = lab6_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -31.750  -2.396  -0.131   2.266  20.641 
    ## 
    ## Coefficients:
    ##                 Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)    47.444158   0.051786   916.2   <2e-16 ***
    ## tree_cover_pct -0.376627   0.002905  -129.7   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 4.056 on 11835 degrees of freedom
    ## Multiple R-squared:  0.5869, Adjusted R-squared:  0.5868 
    ## F-statistic: 1.681e+04 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
# Model 4: LST and Precipitation
model_ppt <- lm(lst_c ~ prism_ppt_mm, data = lab6_data)
summary(model_ppt)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ prism_ppt_mm, data = lab6_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -29.0867  -3.0951   0.0335   2.8056  21.8801 
    ## 
    ## Coefficients:
    ##               Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)  44.809290   0.056561   792.2   <2e-16 ***
    ## prism_ppt_mm -0.149021   0.002117   -70.4   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 5.297 on 11835 degrees of freedom
    ## Multiple R-squared:  0.2952, Adjusted R-squared:  0.2951 
    ## F-statistic:  4956 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
# Model 5: LST and Slope
model_slope <- lm(lst_c ~ slope, data = lab6_data)
summary(model_slope)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ slope, data = lab6_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -32.499  -3.349   0.062   3.197  27.387 
    ## 
    ## Coefficients:
    ##             Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept) 45.30398    0.08062  561.96   <2e-16 ***
    ## slope       -0.56538    0.01341  -42.16   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 5.883 on 11835 degrees of freedom
    ## Multiple R-squared:  0.1306, Adjusted R-squared:  0.1305 
    ## F-statistic:  1778 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
# Model 6: LST and Elevation
model_elevation <- lm(lst_c ~ elevation, data = lab6_data)
summary(model_elevation)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ elevation, data = lab6_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -32.063  -3.293   0.674   3.685  21.434 
    ## 
    ## Coefficients:
    ##              Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept) 4.222e+01  6.933e-02  608.94   <2e-16 ***
    ## elevation   3.035e-03  2.074e-04   14.63   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 6.253 on 11835 degrees of freedom
    ## Multiple R-squared:  0.01777,    Adjusted R-squared:  0.01769 
    ## F-statistic: 214.1 on 1 and 11835 DF,  p-value: < 2.2e-16

``` r
# Model 7: LST and Air Temperature
model_tmean <- lm(lst_c ~ prism_tmean_c, data = lab6_data)
summary(model_tmean)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ prism_tmean_c, data = lab6_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -25.2969  -2.2184   0.7416   2.8753  17.6386 
    ## 
    ## Coefficients:
    ##               Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)   13.26435    0.25667   51.68   <2e-16 ***
    ## prism_tmean_c  1.34020    0.01151  116.40   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 4.308 on 11835 degrees of freedom
    ## Multiple R-squared:  0.5338, Adjusted R-squared:  0.5337 
    ## F-statistic: 1.355e+04 on 1 and 11835 DF,  p-value: < 2.2e-16

{1. NDVI: Had a negative relationship with LST (coefficient = -25.010),
meaning a one-unit increase in NDVI was associated with a 25.01°C
decrease in LST. This relationship was statistically significant (p \<
0.001).

2.  Impervious Surface: Had a positive relationship with LST
    (coefficient = 0.0535), meaning each percentage-point increase in
    impervious surface was associated with a 0.0535°C increase in LST.
    This was statistically significant (p \< 0.001).

3.  Tree Cover: Had a negative relationship with LST (coefficient =
    -0.3766), meaning each percentage-point increase in tree cover was
    associated with a 0.3766°C decrease in LST. This was statistically
    significant (p \< 0.001).

4.  Precipitation: Had a negative relationship with LST (coefficient =
    -0.1490), meaning each additional millimeter of precipitation was
    associated with a 0.149°C decrease in LST. This was statistically
    significant (p \< 0.001).

5.  Slope: Had a negative relationship with LST (coefficient = -0.5654),
    meaning each additional degree of slope was associated with a
    0.5654°C decrease in LST. This was statistically significant (p \<
    0.001).

6.  Elevation: Had a positive relationship with LST (coefficient =
    0.003035), meaning each additional meter of elevation was associated
    with a 0.003035°C increase in LST. This was statistically
    significant (p \< 0.001).

7.  Mean Air Temperature: Had a positive relationship with LST
    (coefficient = 1.3402), meaning each 1°C increase in mean air
    temperature was associated with a 1.3402°C increase in LST. This was
    statistically significant (p \< 0.001).}

**Question 5** *Create a multivariate regression model with the
variables of interest, choosing EITHER NDVI or tree cover (but not
both), since both measure vegetation. You may also choose to leave out
any variables that were insignificant in Q4. Use the univariate models
as your guide. Print the summary of the model.*

``` r
# Create multivariate regression model
model_multi <- lm(lst_c ~ ndvi + impervious_pct +
                    prism_ppt_mm + slope +
                    elevation + prism_tmean_c,
                  data = lab6_data)

# Print model summary
summary(model_multi)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ ndvi + impervious_pct + prism_ppt_mm + slope + 
    ##     elevation + prism_tmean_c, data = lab6_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -23.7767  -1.5897   0.0907   1.6952  14.5059 
    ## 
    ## Coefficients:
    ##                  Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)     3.008e+01  2.628e-01 114.456   <2e-16 ***
    ## ndvi           -1.986e+01  2.399e-01 -82.793   <2e-16 ***
    ## impervious_pct -1.993e-02  1.453e-03 -13.717   <2e-16 ***
    ## prism_ppt_mm   -1.542e-03  1.462e-03  -1.054    0.292    
    ## slope          -2.297e-01  7.311e-03 -31.416   <2e-16 ***
    ## elevation       2.724e-03  1.052e-04  25.898   <2e-16 ***
    ## prism_tmean_c   9.591e-01  8.365e-03 114.659   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 2.713 on 11830 degrees of freedom
    ## Multiple R-squared:  0.8152, Adjusted R-squared:  0.8151 
    ## F-statistic:  8700 on 6 and 11830 DF,  p-value: < 2.2e-16

**Question 6** *Summarize the results of the multivariate model. What
are the direction, magnitude, and significance of each coefficient? How
did it change from the univariate models you created in Q4 (if at all)?
What do the R2 and F-statistic values tell you about overall model fit?*

{Using NDVI, and not tree cover, with all other variables kept due to
their shown significance:

NDVI: Negative and significant (-19.86, p \< 0.001).

Impervious surface: Negative and significant (-0.01993, p \< 0.001).

Precipitation: Negative but not significant (-0.001542, p = 0.292).

Slope: Negative and significant (-0.2297, p \< 0.001).

Elevation: Positive and significant (0.002724, p \< 0.001).

Mean air temperature: Positive and significant (0.9591, p \< 0.001).

Precipitation, which was significant in the previous assessment, is not
using this combination of variables. Impervious surface direction
changed from positive to negative under these conditions. Magnitude
decreased among all variables.

The R2 value of 0.8152 indicates that the model explains about 81.52% of
variation in LST, the F-statistic of 8700 indicates that the model
showed statistical significance. It is therefore possible for the
predictors to explain differences in LST.}

**Question 7** *Use a histogram and a map to assess the normality of
residuals and any spatial autocorrelation. Summarise any notable
patterns that you see.*

``` r
# Calculate residuals from the multivariate regression model
lab6_data$residuals <- residuals(model_multi)

# Create histogram of residuals
ggplot(lab6_data, aes(x = residuals)) +
  geom_histogram(bins = 30,
                 fill = "steelblue",
                 color = "black",
                 na.rm = TRUE) +
  labs(
    title = "Histogram of Multivariate Regression\nResiduals",
    x = "Residuals",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 10, face = "bold")
  )
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

``` r
# Map the regression residuals
tmap_mode("plot")
```

    ## ℹ tmap modes "plot" - "view"

``` r
map_residuals <- tm_shape(lab6_data) +
  tm_polygons(
    "residuals",
    style = "fisher",
    palette = "RdBu",
    title = "Residuals"
  ) +
  tm_layout(
    main.title = "Spatial Distribution of Regression Residuals"
  )
```

    ## 
    ## ── tmap v3 code detected ───────────────────────────────────────────────────────
    ## [v3->v4] `tm_polygons()`: instead of `style = "fisher"`, use fill.scale =
    ## `tm_scale_intervals()`.
    ## ℹ Migrate the argument(s) 'style', 'palette' (rename to 'values') to
    ##   'tm_scale_intervals(<HERE>)'[v3->v4] `tm_polygons()`: migrate the argument(s) related to the legend of the
    ## map variable `fill` namely 'title' to 'fill.legend = tm_legend(<HERE>)'[v3->v4] `tm_layout()`: use `tm_title()` instead of `tm_layout(main.title = )`

``` r
map_residuals
```

    ## [cols4all] color palettes: use palettes from the R package cols4all. Run
    ## `cols4all::c4a_gui()` to explore them. The old palette name "RdBu" is named
    ## "brewer.rd_bu"
    ## Multiple palettes called "rd_bu" found: "brewer.rd_bu", "matplotlib.rd_bu". The first one, "brewer.rd_bu", is returned.
    ## 
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-2.png)<!-- -->

{The histogram of the multivariate regression residuals is centered
around 0, normally distributed, and sharply bell-shaped. The tracts
which overestimated LST seem to be occurring most notably in highly
urban areas (such as the LA area) and very rural parts of central and
eastern Washington and Oregon. There may be spatial autorrelation in
these areas, as well as parts of the western regions of California
especially, but the map does not seem to have egregious autocorrelation.
The regions which show similar LST residual levels to their neighbors
are, from my estimations, also similar in biome. It may be that there
are variables which have not been considered that could improve the
model, or if I had chosen tree cover it would have been different, but I
imagine the difference would provide even less clarity given that much
of California and some of Oregon is desert.}

**Question 8** *Assess any issues with multicollinearity or
heteroskedastity in this model using the techniques shown in class. Run
the appropriate tests and explain what their results show you.*

``` r
# Install and load car package
library(car)
```

    ## Warning: package 'car' was built under R version 4.6.2

    ## Loading required package: carData

    ## Warning: package 'carData' was built under R version 4.6.2

    ## 
    ## Attaching package: 'car'

    ## The following object is masked from 'package:dplyr':
    ## 
    ##     recode

    ## The following object is masked from 'package:purrr':
    ## 
    ##     some

``` r
# 1. Test for multicollinearity using VIF
vif(model_multi)
```

    ##           ndvi impervious_pct   prism_ppt_mm          slope      elevation 
    ##       2.813351       2.290241       1.819941       1.398317       1.366740 
    ##  prism_tmean_c 
    ##       1.331263

``` r
# 2. Test for heteroskedasticity using Breusch-Pagan test
library(lmtest)
```

    ## Warning: package 'lmtest' was built under R version 4.6.2

    ## Loading required package: zoo

    ## Warning: package 'zoo' was built under R version 4.6.2

    ## 
    ## Attaching package: 'zoo'

    ## The following objects are masked from 'package:base':
    ## 
    ##     as.Date, as.Date.numeric

``` r
bptest(model_multi)
```

    ## 
    ##  studentized Breusch-Pagan test
    ## 
    ## data:  model_multi
    ## BP = 497.6, df = 6, p-value < 2.2e-16

``` r
# 3. Create residuals vs fitted values plot
plot(model_multi, which = 1)
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

{All independent variables showed values under 5 for the VIF test for
multicollinearity, indicating that it is not an issue in the model. The
Breusch-Pagan test gave a P-value smaller than 0.001, indicating that
heteroskedasticity is present in my model.

The model appears to have produced decent results to explain LST across
the region, but the presence of heteroskedasticity, seen towards the
smaller fitted values especially, indicates an imperfection that leads
me to believe a different combination, or likely additional variables,
are possibly needed to accurately explain LST in the tracts, since the
model does not meet all regression assumptions.}

**Question 9** *How would you summarise the results of this model in a
sentence or two? In addition, looking at the full model and your
diagnostics, do you feel this is a model that provides meaningful
results? Explain your answer. As part of your answer, consider that NDVI
(or tree cover), impervious surface, and LST are all derived from
satellite data, and that neighboring tracts tend to have similar values.
How might each of these affect how you interpret the model?*

{The model finds that 81.52% of variation in land surface temperature
can be explained by taking into account NDVI, impervious surface, slope,
elevation, and mean air temperature across tracts of land in Washington,
Oregon, and California.

I feel as though the model produces tentatively meaningful results.
81.52% seems like a decent level of explanation by using just a few
variables, but there is an obvious level of limitation in this number,
and I would prefer something a bit higher, maybe hovering around 90% in
order for me to really feel as though the model is excellent.
Heteroskedasticity is a problem in the model, with LST predictions being
off in particularly urban and rural areas.

Satellite data may be a major factor in the autocorrelation seen across
some tracts. The quality of data might have been better from a
collection in a more localized vantage point, but I think that a more
meaningful reason for autocorrelation lies in the similarity between
geographical features between tracts. I noticed that there are similar
levels and direction of residual variance in deserts, valleys, coasts,
and mountains, and large urban areas.

I think that I would be more confident in labeling LST as correlative
with the model tested rather than causative.}

**Disclosure of assistance:** *Besides class materials, what other
sources of assistance did you use while completing this lab? These can
include input from classmates, relevant material identified through web
searches (e.g., Stack Overflow), or assistance from ChatGPT or other AI
tools. How did these sources support your own learning in completing
this lab?*

{I used ChatGPT, a classmate, and an instructor, to help with the
coding, and I used ChatGPT to condense data so as to Question 4 given
that it was an objective reporting of the data output from the lines of
code above it.

These sources helped me when I had questions about the importance and
purpose of each step in the lab. With ChatGPT I was able to check my
interpretation of the data produced and it was able to confirm my
thoughts. Writing for statistics is also something that is very
particular in regards to the phrasing, so when I was less than confident
with my wording I checked with it to make sure I was phrasing my
statistical analysis properly. Given that I had the right idea
(apparently) this practice should help future assignments/tasks relating
to statistics. }

**Lab reflection:** *How do you feel about the work you did on this lab?
Was it easy, moderate, or hard? What were the biggest things you learned
by completing it?*

{This work was fairly easy! The biggest thing I learned was caution, I
think. I am very hesitant to label the findings of my work as anything
more than correlative, and even the autocorrelative issues which came up
I am not completely confident are the fault of the variables I chose.
Perhaps it is because they were collected from satellite data. But I
would guess that the biggest improvement to the model would come from
assigning higher weights to each variable depending on how they
correlate with each other. For example, I think elevation matters more
for LST when it is particularly high elevation, and I don’t think that
the model properly adresses this, though evidence for this thought
exists in the residual difference from 0 seen in the associated Plot.}

**Challenge question**

So far we have treated land cover only through continuous variables.

Add the land cover class (`nlcd_label`) to your multivariate model from
Question 5 as a categorical variable. Use `relevel()` or `fct_relevel()`
to choose a meaningful reference category (for example, Developed,
medium).

Interpret the coefficients for the land cover categories relative to
your reference category, and explain how the coefficients for the
continuous variables changed after adding land cover.

Also chart and map the residuals of the new model to assess whether it
improves on the model from Question 5. Finally, write a short section
that summarises what, if anything, this model tells you.

``` r
# Check available land cover categories
levels(as.factor(lab6_data$nlcd_label))
```

    ##  [1] "Barren"                "Cultivated crops"      "Deciduous forest"     
    ##  [4] "Developed, high"       "Developed, low"        "Developed, medium"    
    ##  [7] "Developed, open space" "Evergreen forest"      "Grassland"            
    ## [10] "Herbaceous wetlands"   "Mixed forest"          "Open water"           
    ## [13] "Pasture/hay"           "Shrub/scrub"           "Woody wetlands"

``` r
# Save the original Question 5 model
model_q5 <- model_multi

# Convert land cover label to a categorical variable
lab6_data$nlcd_label <- as.factor(lab6_data$nlcd_label)

# Set reference category
lab6_data$nlcd_label <- forcats::fct_relevel(
  lab6_data$nlcd_label,
  "Developed, medium"
)

# Create new multivariate regression model
model_landcover <- lm(
  lst_c ~ ndvi + impervious_pct +
    prism_ppt_mm + slope + elevation +
    prism_tmean_c + nlcd_label,
  data = lab6_data
)

# Print model summary
summary(model_landcover)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ ndvi + impervious_pct + prism_ppt_mm + slope + 
    ##     elevation + prism_tmean_c + nlcd_label, data = lab6_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -24.2198  -1.5224   0.0745   1.6292  12.6007 
    ## 
    ## Coefficients:
    ##                                   Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)                      3.004e+01  2.754e-01 109.098  < 2e-16 ***
    ## ndvi                            -1.855e+01  2.528e-01 -73.388  < 2e-16 ***
    ## impervious_pct                  -1.883e-02  2.074e-03  -9.079  < 2e-16 ***
    ## prism_ppt_mm                    -7.395e-04  1.419e-03  -0.521 0.602349    
    ## slope                           -2.035e-01  7.373e-03 -27.602  < 2e-16 ***
    ## elevation                        3.014e-03  1.047e-04  28.790  < 2e-16 ***
    ## prism_tmean_c                    9.442e-01  7.988e-03 118.212  < 2e-16 ***
    ## nlcd_labelBarren                -1.486e+00  4.883e-01  -3.043 0.002345 ** 
    ## nlcd_labelCultivated crops      -1.585e+00  1.889e-01  -8.392  < 2e-16 ***
    ## nlcd_labelDeciduous forest      -3.410e+00  4.449e-01  -7.664 1.95e-14 ***
    ## nlcd_labelDeveloped, high       -1.332e+00  1.055e-01 -12.629  < 2e-16 ***
    ## nlcd_labelDeveloped, low        -4.622e-02  6.947e-02  -0.665 0.505828    
    ## nlcd_labelDeveloped, open space -2.411e-01  1.016e-01  -2.373 0.017668 *  
    ## nlcd_labelEvergreen forest      -3.407e+00  1.728e-01 -19.721  < 2e-16 ***
    ## nlcd_labelGrassland              1.658e+00  2.180e-01   7.608 2.99e-14 ***
    ## nlcd_labelHerbaceous wetlands   -4.027e+00  7.823e-01  -5.148 2.67e-07 ***
    ## nlcd_labelMixed forest          -1.371e+00  3.047e-01  -4.498 6.91e-06 ***
    ## nlcd_labelOpen water            -5.717e+00  3.484e-01 -16.411  < 2e-16 ***
    ## nlcd_labelPasture/hay           -1.119e+00  3.178e-01  -3.522 0.000429 ***
    ## nlcd_labelShrub/scrub            6.019e-01  1.776e-01   3.390 0.000702 ***
    ## nlcd_labelWoody wetlands        -6.553e+00  8.648e-01  -7.578 3.78e-14 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 2.569 on 11816 degrees of freedom
    ## Multiple R-squared:  0.8345, Adjusted R-squared:  0.8343 
    ## F-statistic:  2980 on 20 and 11816 DF,  p-value: < 2.2e-16

``` r
# Compare R-squared values
summary(model_q5)$r.squared
```

    ## [1] 0.8152406

``` r
summary(model_landcover)$r.squared
```

    ## [1] 0.8345362

``` r
# Compare adjusted R-squared values
summary(model_q5)$adj.r.squared
```

    ## [1] 0.8151468

``` r
summary(model_landcover)$adj.r.squared
```

    ## [1] 0.8342561

``` r
# Compare residual standard errors
summary(model_q5)$sigma
```

    ## [1] 2.712706

``` r
summary(model_landcover)$sigma
```

    ## [1] 2.568668

``` r
# Compare overall model fit
AIC(model_q5, model_landcover)
```

    ##                 df      AIC
    ## model_q5         8 57226.34
    ## model_landcover 22 55948.69

``` r
# Test whether adding land cover improves the model
anova(model_q5, model_landcover)
```

    ## Analysis of Variance Table
    ## 
    ## Model 1: lst_c ~ ndvi + impervious_pct + prism_ppt_mm + slope + elevation + 
    ##     prism_tmean_c
    ## Model 2: lst_c ~ ndvi + impervious_pct + prism_ppt_mm + slope + elevation + 
    ##     prism_tmean_c + nlcd_label
    ##   Res.Df   RSS Df Sum of Sq      F    Pr(>F)    
    ## 1  11830 87054                                  
    ## 2  11816 77963 14    9091.7 98.423 < 2.2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
# Calculate residuals
lab6_data$residuals_lc <- residuals(model_landcover)

# Create histogram
ggplot(lab6_data, aes(x = residuals_lc)) +
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "black",
    na.rm = TRUE
  ) +
  labs(
    title = "Histogram of Residuals with Land Cover",
    x = "Residuals",
    y = "Frequency"
  ) +
  theme_minimal()
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

``` r
# Create residual map
map_residuals_lc <- tm_shape(lab6_data) +
  tm_polygons(
    "residuals_lc",
    style = "fisher",
    palette = "-RdBu",
    title = "Residuals"
  ) +
  tm_layout(
    main.title = "Residuals with Land Cover Included"
  )
```

    ## 

    ## ── tmap v3 code detected ───────────────────────────────────────────────────────

    ## [v3->v4] `tm_polygons()`: instead of `style = "fisher"`, use fill.scale =
    ## `tm_scale_intervals()`.
    ## ℹ Migrate the argument(s) 'style', 'palette' (rename to 'values') to
    ##   'tm_scale_intervals(<HERE>)'
    ## [v3->v4] `tm_polygons()`: migrate the argument(s) related to the legend of the
    ## map variable `fill` namely 'title' to 'fill.legend = tm_legend(<HERE>)'
    ## [v3->v4] `tm_layout()`: use `tm_title()` instead of `tm_layout(main.title = )`

``` r
# Display map
map_residuals_lc
```

    ## Multiple palettes called "rd_bu" found: "brewer.rd_bu", "matplotlib.rd_bu". The first one, "brewer.rd_bu", is returned.
    ## [cols4all] color palettes: use palettes from the R package cols4all. Run
    ## `cols4all::c4a_gui()` to explore them. The old palette name "-RdBu" is named
    ## "rd_bu" (in long format "brewer.rd_bu")[plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-9-2.png)<!-- -->

{It appears as though adding land cover significantly improved the
regression model.

The reference category is “Developed, medium”, and predicted LST showed
statistically significant differences in every land cover category
except for “Developed, low” following the change to using the reference
category.

Magnitude of the continuous variables all decreased (!) with the
addition of the reference category, with directions across all variables
remianing the same. This suggests that land cover accounts for a degree
of variation in LST.

The R2 increased from 81.52% to 83.45%, and the ANOVA comparison showed
a statistically significant improvement.

The histogram was already centered around 0, but now the bell curve is
even sharper.

The map of Residuals with Land Cover Included shows a map with
noticeably less residual variation, particularly in the relatively high
residual numbers, compared to the previous map.

This model tells me that land cover could serve as an important
explanation when creating a model that explains LST across this region
of the US. I think that 83.45% is a noticeable improvement, but I do not
believe that this is enough to accurately predict LST across these
tracts, and my previous comment about weighing the variables differently
is still something I think would improve the results. It is possible
that more anthropocentric variables should be included, if possible,
given the leap that the inclusion of land cover to the model had on the
result. }
