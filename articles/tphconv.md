# Convert Transport Poverty Hub data

The [Transport Poverty Hub
Dashboard](https://jeodpp.jrc.ec.europa.eu/eu/vaas/voila/render/mobitrans/transportpoverty/TransportPovertyHub.ipynb)
publishes public transport accessibility data as CSV files on a 1 km
grid. **tphconv** turns these files into rasters, polygon grids or
tables that line up with the GISCO grids and carry their cell IDs.

The package includes one example file for Luxembourg. It contains the
number of people reachable within 10 to 20 minutes by public transport.

``` r

library(tphconv)

tph_file <- system.file(
  "extdata",
  "ver1_0_LU_1km_pt_ppl_within_10-20_min.csv.gz",
  package = "tphconv"
)
```

## Raster

[`tph_to_raster()`](http://www.ekotov.pro/tphconv/reference/tph_to_raster.md)
returns a `SpatRaster`. By default its second layer holds the GISCO cell
IDs.

``` r

raster_layer <- tph_to_raster(input_file = tph_file)
raster_layer
#> class       : SpatRaster
#> size        : 81, 56, 2  (nrow, ncol, nlyr)
#> resolution  : 1000, 1000  (x, y)
#> extent      : 4015000, 4071000, 2934000, 3015000  (xmin, xmax, ymin, ymax)
#> coord. ref. : ETRS89-extended / LAEA Europe (EPSG:3035)
#> source(s)   : memory
#> names       : opportunities_people,                        gisco_id
#> min values  :                    0, CRS3035RES1000mN3014000E4036000
#> max values  :                61065, CRS3035RES1000mN2934000E4057000

terra::plot(raster_layer[[1]], main = "People reachable within 10-20 minutes")
```

![](tphconv_files/figure-html/unnamed-chunk-3-1.png)

## Polygon grid

[`tph_to_vector()`](http://www.ekotov.pro/tphconv/reference/tph_to_vector.md)
returns one polygon for each grid cell.

``` r

vector_grid <- tph_to_vector(input_file = tph_file)
vector_grid
#> Simple feature collection with 1600 features and 2 fields
#> Geometry type: POLYGON
#> Dimension:     XY
#> Bounding box:  xmin: 4015000 ymin: 2934000 xmax: 4071000 ymax: 3015000
#> Projected CRS: ETRS89-extended / LAEA Europe
#> # A tibble: 1,600 × 3
#>    opportunities_people                                        geometry gisco_id
#>  *                <dbl>                                   <POLYGON [m]> <chr>   
#>  1                 2625 ((4033000 2934000, 4034000 2934000, 4034000 29… CRS3035…
#>  2                  375 ((4057000 2934000, 4058000 2934000, 4058000 29… CRS3035…
#>  3                 7463 ((4032000 2935000, 4033000 2935000, 4033000 29… CRS3035…
#>  4                10955 ((4033000 2935000, 4034000 2935000, 4034000 29… CRS3035…
#>  5                 4087 ((4034000 2935000, 4035000 2935000, 4035000 29… CRS3035…
#>  6                 4804 ((4037000 2935000, 4038000 2935000, 4038000 29… CRS3035…
#>  7                  518 ((4056000 2935000, 4057000 2935000, 4057000 29… CRS3035…
#>  8                  112 ((4057000 2935000, 4058000 2935000, 4058000 29… CRS3035…
#>  9                 3515 ((4032000 2936000, 4033000 2936000, 4033000 29… CRS3035…
#> 10                 7236 ((4033000 2936000, 4034000 2936000, 4034000 29… CRS3035…
#> # ℹ 1,590 more rows
```

## Table

[`tph_to_table()`](http://www.ekotov.pro/tphconv/reference/tph_to_table.md)
creates no geometries, so it is the fastest option. Use it to join the
data to other datasets by cell ID.

``` r

gisco_table <- tph_to_table(
  input_file = tph_file,
  add_centroid_coords = TRUE,
  add_gisco_corner_coords = TRUE
)
head(gisco_table)
#>                          gisco_id opportunities_people      lon      lat
#> 1 CRS3035RES1000mN2934000E4033000                 2625 6.033336 49.45356
#> 2 CRS3035RES1000mN2934000E4057000                  375 6.363958 49.46471
#> 3 CRS3035RES1000mN2935000E4032000                 7463 6.018829 49.46205
#> 4 CRS3035RES1000mN2935000E4033000                10955 6.032604 49.46254
#> 5 CRS3035RES1000mN2935000E4034000                 4087 6.046380 49.46302
#> 6 CRS3035RES1000mN2935000E4037000                 4804 6.087708 49.46447
#>   x_centroid y_centroid    x_ll    y_ll
#> 1    4033500    2934500 4033000 2934000
#> 2    4057500    2934500 4057000 2934000
#> 3    4032500    2935500 4032000 2935000
#> 4    4033500    2935500 4033000 2935000
#> 5    4034500    2935500 4034000 2935000
#> 6    4037500    2935500 4037000 2935000
```
