# Changelog

## jpgrid (development version)

- Updated the maintainer email address to <dev@uchidamizuki.com>.

## jpgrid 0.4.0

CRAN release: 2024-05-26

- Add
  [`grid_neighborhood()`](https://uchidamizuki.github.io/jpgrid/reference/grid_neighborhood.md)
  and deprecate
  [`grid_neighbor()`](https://uchidamizuki.github.io/jpgrid/reference/grid_neighbor.md).
  - [`grid_neighborhood()`](https://uchidamizuki.github.io/jpgrid/reference/grid_neighborhood.md)
    has `type` argument to specify the type of neighborhood and by
    default `type = "von_neumann"`.
- Add
  [`grid_components()`](https://uchidamizuki.github.io/jpgrid/reference/grid_components.md)
  to get the connected components of grid square codes.
- Rename `grid_city` to `grid_city_2020`.
- Delete deprecated functions.

## jpgrid 0.3.1

CRAN release: 2023-03-26

- Fix bug in `st_as_sfc.grid()`.
- Fix `vec_ptype_abbr()` methods.

## jpgrid 0.3.0

CRAN release: 2023-02-11

- Add
  [`parse_grid()`](https://uchidamizuki.github.io/jpgrid/reference/parse_grid.md)
  and
  [`grid_convert()`](https://uchidamizuki.github.io/jpgrid/reference/grid_convert.md),
  and deprecate `grid_80km()`, `grid_10km()` and so on.
- Add
  [`grid_to_coords()`](https://uchidamizuki.github.io/jpgrid/reference/coords.md)
  and
  [`coords_to_grid()`](https://uchidamizuki.github.io/jpgrid/reference/coords.md),
  and deprecate `grid_to_XY()` and `XY_to_grid()`.
- Remove deprecations for
  [`grid_as_sf()`](https://uchidamizuki.github.io/jpgrid/reference/grid_as_sf.md)
  and
  [`grid_as_stars()`](https://uchidamizuki.github.io/jpgrid/reference/grid_as_stars.md),
  and deprecated `as_tbl_grid()`.
- Remove `grid_bbox()` and `grid_circle()`.
- Rename `grid_city2015` to `grid_city`.

## jpgrid 0.2.1

CRAN release: 2023-01-14

- Add `as_tbl_grid()`.
- Add `st_as_sf()`, `st_bbox()`, `st_as_stars()` and
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) for
  `tbl_grid`.
- Add `grid_circle()`.
- Rename `grid_rectangle()` to `grid_bbox()`.

## jpgrid 0.2.0

CRAN release: 2022-05-03

- Change package name from `japanmesh` to `jpgrid` to match the English
  name, “Grid Square Codes”.
- Replace `mesh` with `grid` in the function names.
- Remove `mesh_to_polygon()` and `mesh_to_point()` and add
  [`sf::st_as_sfc()`](https://r-spatial.github.io/sf/reference/st_as_sfc.html)
  method.

## jpgrid 0.1.1

### New Features

- `mesh_zoomin()` is soft-deprecated and replaced by `mesh_subdivide()`.
- `mesh_zoomout()` is soft-deprecated and replaced by `mesh_80km()`,
  `mesh_10km()`, etc.
- New `point_to_mesh()`, `geometry_to_mesh()`, `mesh_grid()` and
  `bbox_to_mesh()`. \## Others
- Fix the package versions of `utils` and other imports.
- Update DESCRIPTION and README, and add an explanation of
  `regional mesh codes` in Japan.

## jpgrid 0.1.0

Initial version.
