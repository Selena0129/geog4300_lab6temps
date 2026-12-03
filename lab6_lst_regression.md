Geog6300: Lab 6
================

## Regression

``` r
library(sf)
library(tidyverse)
library(tmap)
#I'll write in my comments to keep track per usual! :)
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
    ##   `C:\Users\selen\Downloads\geog4300_lab6temps\data\lab6_gee_lstdata.gpkg' 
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
#Making the histograms for all the variables. 
lab6_data %>%
  st_drop_geometry() %>%
  select(lst_c, ndvi, impervious_pct, tree_cover_pct, prism_ppt_mm, slope, elevation) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "value") %>%
  ggplot(aes(x = value)) +
  geom_histogram(bins = 30, fill = "lightpink", color = "black") +
  facet_wrap(~ variable, scales = "free") +
  labs(title = "Distributions of Variabls Affecting Land Surface Temps in Summer 2021", x = "Value", y = "Number of Tracts")
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

``` r
#was brain dumping here...
#ggplot(lab6_data, aes(x = elevation)) +
#  geom_histogram(bins=30, fill = "orange", #color = "black") +
#  labs(title = "distribution of elevation",
#       x="elevation",
#       y="number of tracts")
#------------------------------------------------------------------------------------------------------
#This may be excessive, but I am going to save each histogram as a .png for legibility for my own case. Idk how to do that when they're already all grouped together so I'll just run them individually and save that way:

lst_hist <- ggplot(lab6_data, aes(x = lst_c)) +
  geom_histogram(bins = 30, fill = "lightpink", color = "black") +
  labs(title = "Distribution of lst_c",
       x = "LST_C",
       y = "Number of Tracts")
lst_hist
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-2.png)<!-- -->

``` r
ggsave("lst_hist.png", plot = lst_hist,
       path = "C:/Users/selen/Downloads",
       width = 7, height = 5, dpi = 300)


ndvi_hist <- ggplot(lab6_data, aes(x = ndvi)) +
  geom_histogram(bins = 30, fill = "lightpink", color = "black") +
  labs(title = "Distribution of ndvi",
       x = "NDVI",
       y = "Number of Tracts")
ndvi_hist
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-3.png)<!-- -->

``` r
ggsave("ndvi_hist.png", plot = ndvi_hist,
       path = "C:/Users/selen/Downloads",
       width = 7, height = 5, dpi = 300)


impervious_hist <- ggplot(lab6_data, aes(x = impervious_pct)) +
  geom_histogram(bins = 30, fill = "lightpink", color = "black") +
  labs(title = "Distribution of impervious_pct",
       x = "impervious_pct",
       y = "Number of Tracts")
impervious_hist
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-4.png)<!-- -->

``` r
ggsave("impervious_hist.png", plot = impervious_hist,
       path = "C:/Users/selen/Downloads",
       width = 7, height = 5, dpi = 300)


tree_cover_hist <- ggplot(lab6_data, aes(x = tree_cover_pct)) +
  geom_histogram(bins = 30, fill = "lightpink", color = "black") +
  labs(title = "Distribution of tree_cover_pct",
       x = "tree_cover_pct",
       y = "Number of Tracts")
tree_cover_hist
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-5.png)<!-- -->

``` r
ggsave("tree_cover_hist.png", plot = tree_cover_hist,
       path = "C:/Users/selen/Downloads",
       width = 7, height = 5, dpi = 300)


prism_ppt_hist <- ggplot(lab6_data, aes(x = prism_ppt_mm)) +
  geom_histogram(bins = 30, fill = "lightpink", color = "black") +
  labs(title = "Distribution of prism_ppt_mm",
       x = "prism_ppt_mm",
       y = "Number of Tracts")
prism_ppt_hist
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-6.png)<!-- -->

``` r
ggsave("prism_ppt_hist.png", plot = prism_ppt_hist,
       path = "C:/Users/selen/Downloads",
       width = 7, height = 5, dpi = 300)


slope_hist <- ggplot(lab6_data, aes(x = slope)) +
  geom_histogram(bins = 30, fill = "lightpink", color = "black") +
  labs(title = "Distribution of slope",
       x = "slope",
       y = "Number of Tracts")
slope_hist
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-7.png)<!-- -->

``` r
ggsave("slope_hist.png", plot = slope_hist,
       path = "C:/Users/selen/Downloads",
       width = 7, height = 5, dpi = 300)


elevation_hist <- ggplot(lab6_data, aes(x = elevation)) +
  geom_histogram(bins = 30, fill = "lightpink", color = "black") +
  labs(title = "Distribution of evelation",
       x = "elevation",
       y = "Number of Tracts")
elevation_hist
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-3-8.png)<!-- -->

``` r
ggsave("elevation_hist.png", plot = elevation_hist,
       path = "C:/Users/selen/Downloads",
       width = 7, height = 5, dpi = 300)
```

The distributions of elevation, slope, prism_ppt_mm, and tree_cover_pct
are very right skewed. The impervious_pct distribution is mostly normal,
except for the outstanding percentages of zeros with tracts (less
impervious surfaces than there are not impervious). Both the
distributions of ndvi and lst_c are more or less normal.

**Question 2** *Use tmap to map these same variables using “fisher” as
the classification method/style. For an extra challenge, use
`tmap_arrange` to plot all maps in a single figure.*

``` r
#Making the individual maps & saving them all as .pngs individually:
lst_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "lst_c", fill.scale = tm_scale_intervals(style = "fisher"), fill.legend = tm_legend(title = "lst_c")) +
  tm_title("Summer 2021 LST_C")
lst_map
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

``` r
tmap_save(lst_map,
          filename = "C:/Users/selen/Downloads/lst_map.png",
          width = 7, height = 5, units = "in", dpi = 300)
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## Map saved to C:\Users\selen\Downloads\lst_map.png
    ## 
    ## Resolution: 2100 by 1500 pixels
    ## 
    ## Size: 7 by 5 inches (300 dpi)

``` r
ndvi_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "ndvi", fill.scale = tm_scale_intervals(style = "fisher"), fill.legend = tm_legend(title = "NDVI")) +
  tm_title("Summer 2021 NDVI")
ndvi_map
```

    ## [`tm_scale_intervals()`] Variable(s) "fill" contains positive and negative
    ## values, so midpoint is set to 0. Set midpoint = NA to show the full range of
    ## visual values.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## This message is displayed once per session.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-4-2.png)<!-- -->

``` r
tmap_save(ndvi_map,
          filename = "C:/Users/selen/Downloads/ndvi_map.png",
          width = 7, height = 5, units = "in", dpi = 300)
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## Map saved to C:\Users\selen\Downloads\ndvi_map.png
    ## 
    ## Resolution: 2100 by 1500 pixels
    ## 
    ## Size: 7 by 5 inches (300 dpi)

``` r
impervious_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "impervious_pct", fill.scale = tm_scale_intervals(style = "fisher"), fill.legend = tm_legend(title = "Impervious_pct")) +
  tm_title("Summer 2021 Impervious Surface Percentage")
impervious_map
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-4-3.png)<!-- -->

``` r
tmap_save(impervious_map,
          filename = "C:/Users/selen/Downloads/impervious_map.png",
          width = 7, height = 5, units = "in", dpi = 300)
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## Map saved to C:\Users\selen\Downloads\impervious_map.png
    ## 
    ## Resolution: 2100 by 1500 pixels
    ## 
    ## Size: 7 by 5 inches (300 dpi)

``` r
tree_cover_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "tree_cover_pct", fill.scale = tm_scale_intervals(style = "fisher"), fill.legend = tm_legend(title = "tree_cover_pct")) +
  tm_title("Summer 2021 Tree Cover Percentage")
tree_cover_map
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-4-4.png)<!-- -->

``` r
tmap_save(tree_cover_map,
          filename = "C:/Users/selen/Downloads/tree_cover_map.png",
          width =7, height =5, units = "in", dpi = 300)
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## Map saved to C:\Users\selen\Downloads\tree_cover_map.png
    ## 
    ## Resolution: 2100 by 1500 pixels
    ## 
    ## Size: 7 by 5 inches (300 dpi)

``` r
precip_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "prism_ppt_mm", fill.scale = tm_scale_intervals(style = "fisher"), fill.legend = tm_legend(title = "prism_ppt_mm")) +
  tm_title("Summer 2021 Precipitation (mm)")
precip_map
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-4-5.png)<!-- -->

``` r
tmap_save(precip_map,
          filename = "C:/Users/selen/Downloads/precip_map.png",
          width = 7, height =5, units = "in", dpi = 300)
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## Map saved to C:\Users\selen\Downloads\precip_map.png
    ## 
    ## Resolution: 2100 by 1500 pixels
    ## 
    ## Size: 7 by 5 inches (300 dpi)

``` r
slope_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "slope", fill.scale = tm_scale_intervals(style = "fisher"), fill.legend = tm_legend(title = "slope")) +
  tm_title("Summer 2021 Slope (degrees)")
slope_map
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-4-6.png)<!-- -->

``` r
tmap_save(slope_map,
          filename = "C:/Users/selen/Downloads/slope_map.png",
          width = 7, height =5, units = "in", dpi = 300)
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## Map saved to C:\Users\selen\Downloads\slope_map.png
    ## 
    ## Resolution: 2100 by 1500 pixels
    ## 
    ## Size: 7 by 5 inches (300 dpi)

``` r
elevation_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "elevation", fill.scale = tm_scale_intervals(style = "fisher"), fill.legend = tm_legend(title = "elevation")) +
  tm_title("Summer 2021 Elevation (m)")
elevation_map
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-4-7.png)<!-- -->

``` r
tmap_save(elevation_map,
          filename = "C:/Users/selen/Downloads/elevation_map.png",
          width = 7, height =5, units = "in", dpi = 300)
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## Map saved to C:\Users\selen\Downloads\elevation_map.png
    ## 
    ## Resolution: 2100 by 1500 pixels
    ## 
    ## Size: 7 by 5 inches (300 dpi)

``` r
#Now all the maps on one figure:
all_maps <-tmap_arrange(
  lst_map,
  ndvi_map,
  impervious_map,
  tree_cover_map,
  precip_map,
  slope_map,
  elevation_map,
  ncol = 3)
all_maps
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-4-8.png)<!-- -->

``` r
tmap_save(all_maps,
          filename = "C:/Users/selen/Downloads/all_maps.png", width = 15, height = 12, units = "in", dpi = 300)
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.
    ## Map saved to C:\Users\selen\Downloads\all_maps.png
    ## 
    ## Resolution: 4500 by 3600 pixels
    ## 
    ## Size: 15 by 12 inches (300 dpi)

**Question 3** *Based on the maps from question 2, summarise major
patterns you see in the spatial distribution of these data from any of
your variables of interest. How do they appear to be associated with the
LST variable?*

I noticed the spatial distribution of the summer precipitations. The
west coast has plenty of mountain ranges like the Sierra Nevada, Olympic
range, and the Cascades, which provide that area with orographic
lifting, hence producing more precipitation on the windward side of the
mountain ranges. Also noticed the higher degrees of slope’s surrounding
the mountain ranges. With more precipitation in the northern cascade
area, there are lower land surface temperatures, this would we due to
evaporative cooling near the surface. There is also much more tree cover
on the windward side of the mountain ranges which provide canopy, also
consistent with the lower land surface temperatures in those areas.

**Question 4** *Create univariate models for each of the variables
listed in question 1, with LST as the dependent variable. Print the
summary of each model. Write a summary of those results that indicates
the direction, magnitude, and significance for each model coefficient.*

``` r
#Note that the dependent variable is land surface temperature and the independent variables are ndvi, impervious, tree cover, precip, slope, and elevation. 
#Creating models for each variable:
ndvi_model <- lm(lst_c ~ ndvi, data = lab6_data)
summary(ndvi_model)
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
impervious_model <- lm(lst_c ~ impervious_pct, data = lab6_data)
summary(impervious_model)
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
tree_cover_model <- lm(lst_c ~ tree_cover_pct, data = lab6_data)
summary(tree_cover_model)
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
precip_model <- lm(lst_c ~ prism_ppt_mm, data = lab6_data)
summary(precip_model)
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
slope_model <- lm(lst_c ~ slope, data = lab6_data)
summary(slope_model)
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
elevation_model <- lm(lst_c ~ elevation, data = lab6_data)
summary(elevation_model)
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
#remember direction, magnitude, significance when writing the discussion part. 
```

For NDVI: The direction is negative, which means that for every one unit
increase in NDVI, land surface temperature would decrease by 25.01029
degrees C. This would make sense because vegetation helps cool the
surface, but the magnitude of 25 seems like a higher number in this
case. For impervious surface: The direction is positive, which means
that every one percent increase in impervious surface coverage, land
surface temperatures would increase by 0.053475 degrees C. Impervious
surfaces do absorb more heat, so this makes sense that LST would
increase some. For tree cover: The direction is negative, which means
that for every one percent increase in tree coverage, land surface
temperatures would decrease by 0.376627 degrees C. The more tree
cover,the cooler the land surface so that checks out. For precipitation:
The direction is negative, which means that for every one additional mm
of summer precipitation, land surface temperatures would decrease by
0.149021 degrees C. The more it rains, the more evaporative cool would
happen, hence not as hot LSTs. For slope: The direction is negative,
which means that for every one degree increase in slope, the land
surface temperatures would decrease by 0.56538 degrees C. This may have
something to do with less urban developments, so less impervious
surfaces, and/or vegetation being able to survive at certain slopes
would also help decrease the LSTs. For elevation: The direction is
positive, which means that for every one meter increase in elevation,
the land surface temperature would increase by 0.003035 degrees C. This
may have something to do with slopes? According to the maps, there is a
trend of the higher elevated areas corresponding with higher LSTs. There
is alos less precip in these areas, which makes me think they are
generally dryer, hence the positive relation after running the model.
All the models showed a p-value of \<2e-16, which means all of the
predictors are significant, but that doesn’t mean that they all have
really strong relationships. I looked at the R-squared of all these, and
tree cover is 0.5869, which is the strongest predictor. This would
explain 58.69% of the variation in land surface temps. On the other side
of the spectrum, elevation has the lowest R-squared value, 0.01777,
which means it is the weakest predictor in land surface temp changes and
only explain around 1.78% of variation in LSTs.

**Question 5** *Create a multivariate regression model with the
variables of interest, choosing EITHER NDVI or tree cover (but not
both), since both measure vegetation. You may also choose to leave out
any variables that were insignificant in Q4. Use the univariate models
as your guide. Print the summary of the model.*

``` r
#I'll go with tree cover:
multivariate_model <- lm(lst_c ~ tree_cover_pct + impervious_pct + prism_ppt_mm + slope + elevation, data = lab6_data)
summary(multivariate_model)
```

    ## 
    ## Call:
    ## lm(formula = lst_c ~ tree_cover_pct + impervious_pct + prism_ppt_mm + 
    ##     slope + elevation, data = lab6_data)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -31.2911  -2.0494   0.0531   2.0254  17.7059 
    ## 
    ## Coefficients:
    ##                  Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)    48.2184271  0.1186240 406.481   <2e-16 ***
    ## tree_cover_pct -0.3714310  0.0043268 -85.845   <2e-16 ***
    ## impervious_pct -0.0181026  0.0016392 -11.044   <2e-16 ***
    ## prism_ppt_mm   -0.0035077  0.0021240  -1.651   0.0987 .  
    ## slope          -0.2232057  0.0102784 -21.716   <2e-16 ***
    ## elevation       0.0054605  0.0001398  39.067   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 3.718 on 11831 degrees of freedom
    ## Multiple R-squared:  0.6528, Adjusted R-squared:  0.6527 
    ## F-statistic:  4450 on 5 and 11831 DF,  p-value: < 2.2e-16

**Question 6** *Summarize the results of the multivariate model. What
are the direction, magnitude, and significance of each coefficient? How
did it change from the univariate models you created in Q4 (if at all)?
What do the R2 and F-statistic values tell you about overall model fit?*
After running the model, here are the results I got: Tree cover:
negative relationship, one percent increase in tree cover, LST decreases
by 0.3714310 degrees C. Impervious surface: negative relationship, one
percent increase in impervious surface coverage, LST decreases by
0.0181026 degrees C. Precipitation: negative relationship, every one
additional mm, LST decreases by 0.0035077 degrees C. Slope: negative
relationship, for every one degree increase in slope, LST decreases by
0.2232057 degrees C. Elevation: positive relationship, for every one
meter increase in elevation, LST increases by 0.0054605 degrees C. The
impervious surface had a positive relationship when I ran the univariate
model, then it switched to a negative relationship when I ran the
multivariate model. I think this because other factors are accounted for
in the multivariate model versus the univarite where there is one
independent variable that gives the supposed outcome. With multiple
independent variables having an impact on a single model, this switches
things up, but I would not go out on a limb and say that impervious
surface causes cooling just because the multivariate says so.
Precipitation had a big decrease in magnitude and lost its statistical
significance in the multivariate model. This may be because this
predictor overlaps with others, like tree cover or NDVI (if I were to
use that instead); the p-value was 0.0987! The R-squared value of 0.6528
tells me that 65.28% of the LST is explained by the 5 predictors
collectively, the rest would be unexplained variations. The F-statistic
is 4,450 and its associated p-value is 2.2e-16, which tells me the
multivariate model,overall, is statistically significant. I say
“overall,” even though the preciptation variable says otherwise on its
own.

**Question 7** *Use a histogram and a map to assess the normality of
residuals and any spatial autocorrelation. Summarise any notable
patterns that you see.*

``` r
#find the residuals first and add it to the original dataset:
lab6_data$residuals <- residuals(multivariate_model)

#making the histogram
residual_hist <- ggplot(lab6_data, aes(x = residuals)) +
  geom_histogram(bins = 30, fill = "lightgreen", color = "black") +
  labs(title = "Distribution of Residuals",
       x = "Residuals (deg C)", y = "Number of Tracts")
residual_hist
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

``` r
ggsave("residual_hist.png", plot = residual_hist,
       path = "C:/Users/selen/Downloads",
       width = 7, height = 5, dpi = 300)


#making the map:
residual_map <- tm_shape(lab6_data) +
  tm_polygons(fill = "residuals", fill.scale = tm_scale_intervals(style = "fisher"), fill.legend = tm_legend(title = "Residuals (deg C)")) +
  tm_title("Spatial Distribution of Residuals")
residual_map
```

    ## [plot mode] fit legend/component: Some legend items or map compoments do not
    ## fit well, and are therefore rescaled.
    ## ℹ Set the tmap option `component.autoscale = FALSE` to disable rescaling.

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-7-2.png)<!-- -->

``` r
tmap_save(residual_map, filename = "C:/Users/selen/Downloads/residuals_map.png")
```

    ## Map saved to C:\Users\selen\Downloads\residuals_map.png
    ## Resolution: 1360.851 by 3240.62 pixels
    ## Size: 4.536169 by 10.80207 inches (300 dpi)

Looking at the histogram, the residuals are pretty normally distributed
as they are generally centered around 0 and most of them fall within -5
and +5 degrees, which I believe would mean small prediction errors
regarding LSTs. Looking at the map, there are clusters in southern and
northern CA of positive residuals, which I think would mean that the
models underestimates LSTs in those regions. The opposite would be true
in the negative residual regions regions across the 3 states.

**Question 8** *Assess any issues with multicollinearity or
heteroskedastity in this model using the techniques shown in class. Run
the appropriate tests and explain what their results show you.*

``` r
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
#Multicollinearity -- look for values less than 4:
vif(multivariate_model)
```

    ## tree_cover_pct impervious_pct   prism_ppt_mm          slope      elevation 
    ##       2.639726       1.552308       2.043566       1.470900       1.284603

``` r
#Heteroskedasticity:
bptest(multivariate_model)
```

    ## 
    ##  studentized Breusch-Pagan test
    ## 
    ## data:  multivariate_model
    ## BP = 644.36, df = 5, p-value < 2.2e-16

``` r
plot(multivariate_model, which = 1)
```

![](lab6_lst_regression_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

All independent values have a VIF values way less than 4, which means
there is not much multicollinearity. As in the variables are not
interaction much with each other. The highest value is from tree cover
(2.639726) and the lowest value is from elevation (1.284603). So based
on these results, there is no need to remove any variables from the
equation! When I plotted the heteroskedasticity, there is a inconsistent
spread of prediction errors, hence the cone shape. I got a BP value of
644.36 with an associated p-value of 2.2e-16, so we should reject the
null hypotheses in this case. That’s also the other way we know there is
heteroskedasticity in the model. the model predicts LSTs more
consistently for some observations over others, which is not really want
in the ideal case. This would overall affect the model’s reliability.

**Question 9** *How would you summarise the results of this model in a
sentence or two? In addition, looking at the full model and your
diagnostics, do you feel this is a model that provides meaningful
results? Explain your answer. As part of your answer, consider that NDVI
(or tree cover), impervious surface, and LST are all derived from
satellite data, and that neighboring tracts tend to have similar values.
How might each of these affect how you interpret the model?*

The multivariate model that I ran explains 65.28% of the variations in
land surface temperatures, with each independent variable being
statistically significant except for precipitation (prism_ppt_mm). Tree
coverage keeps a consistently negative relationship between both the
univariate and multivariate models which would suggest that areas with
more tree coverage experience cooler LSTs. Although the model is not
perfect, I did find some meaningful results from it! Doesn’t have to be
perfect to get something out of it. The model was useful for explaining
various variations in LSTs through its relationships with the
predictors. But, with the presence of heteroskedasticity, I would be
cautious saying some definite conclusions about certain relationships.
Knowing that tree cover, impervious surface, and LST are derived from
satellite data, their relationships could have great uncertainty in
resolutions or measurements. Plus, since neighboring census tracts have
similar values, their observations could have that chance of not being
independent from one another. While the model isn’t perfect, I was able
to get something out of it, just use some caution when trying to
interpret results.

**Disclosure of assistance:** *Besides class materials, what other
sources of assistance did you use while completing this lab? These can
include input from classmates, relevant material identified through web
searches (e.g., Stack Overflow), or assistance from ChatGPT or other AI
tools. How did these sources support your own learning in completing
this lab?*

I did have some AI help with some errors I was getting at the very start
of the lab. For some reason, when I tried to load in tmap and sf, they
were “blocked.” Never had that issue before, but it happened when I was
on school wifi, so I was trying to figure it out and it seemed very
complicated on what was happening. Then I get home and I can load in
packages just fine. I also used AI to help explain the
heteroskedasticity part of this lab. I did not understand it when it was
brought up in class and admittedly did not look back at it over the
break. Even after the AI lookup I am still kind f=of confused on how it
works but that’s my own fault as I should probably know this piece of
information going forward.

**Lab reflection:** *How do you feel about the work you did on this lab?
Was it easy, moderate, or hard? What were the biggest things you learned
by completing it?*

On a scale of 1-10 I’d say this was a 9/10 difficulty. It was not the
code that was hard, but figuring out how to explain
results/interpretations is what took the longest. This is the longest a
lab has took me this semester, and it’s not even from the code! Was this
lab useful? yes, however, it was pretty evident when working through
this that I have a lot for studying to do to get these topics down pat
in my head!

**Challenge question**

So far we have treated land cover only through continuous variables. Add
the land cover class (`nlcd_label`) to your multivariate model from
Question 5 as a categorical variable. Use `relevel()` or `fct_relevel()`
to choose a meaningful reference category (for example, Developed,
medium). Interpret the coefficients for the land cover categories
relative to your reference category, and explain how the coefficients
for the continuous variables changed after adding land cover. Also chart
and map the residuals of the new model to assess whether it improves on
the model from Question 5. Finally, write a short section that
summarises what, if anything, this model tells you.
