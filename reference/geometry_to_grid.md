# Converting sfc geometries to grid square codes

Converting sfc geometries to grid square codes

## Usage

``` r
geometry_to_grid(geometry, grid_size, options = "ALL_TOUCHED=TRUE", ...)
```

## Arguments

- geometry:

  A `sfc` vector.

- grid_size:

  A grid size.

- options:

  Options vector for GDALRasterize passed on to
  [`stars::st_rasterize()`](https://r-spatial.github.io/stars/reference/st_rasterize.html).

- ...:

  Passed on to
  [`stars::st_rasterize()`](https://r-spatial.github.io/stars/reference/st_rasterize.html).

## Value

A list of `grid` vectors.
