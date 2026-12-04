# Add Simple Features to a Plot

Add an 'sf' object (simple features, such as geographic areas, lines or
points) as a new layer to an existing `plot2`/`ggplot` plot, for example
to draw borders or locations on top of a map. This requires the `sf`
package.

## Usage

``` r
add_sf(
  plot,
  sf_data,
  colour = getOption("plot2.colour_sf", "grey50"),
  colour_fill = getOption("plot2.colour_sf_fill", getOption("plot2.colour", "ggplot2")),
  size = 2,
  linewidth = 0.1,
  datalabels = NULL,
  datalabels.colour = "black",
  datalabels.size = 3,
  datalabels.angle = 0,
  datalabels.font = getOption("plot2.font"),
  datalabels.nudge_y = 0,
  ...,
  inherit.aes = FALSE
)
```

## Arguments

- plot:

  A `ggplot2` plot.

- sf_data:

  an 'sf' [data.frame](https://rdrr.io/r/base/data.frame.html)

- colour, colour_fill:

  colour of the line or column, will be evaluated with
  [`get_colour()`](https://msberends.github.io/plot2/reference/colour.md).
  If `colour_fill` is missing but `colour` is given, `colour_fill` will
  inherit the colour set with `colour`.

- size:

  Size of point geometries.

- linewidth:

  Width of the lines and borders.

- datalabels:

  a column of `sf_data` to add as label below the points

- datalabels.colour, datalabels.size, datalabels.angle, datalabels.font:

  properties of `datalabels`

- datalabels.nudge_y:

  if `datalabels` is not `NULL`, the amount of vertical adjustment of
  the datalabels in the units of the coordinate reference system
  (positive value: more to the North, negative value: more to the
  South), e.g. metres for EPSG:28992 and degrees for EPSG:4326. The
  default is `0`.

- ...:

  Arguments passed on to
  [`ggplot2::geom_sf()`](https://ggplot2.tidyverse.org/reference/ggsf.html),
  such as `linetype`.

- inherit.aes:

  A [logical](https://rdrr.io/r/base/logical.html) to indicate whether
  the default aesthetics should be inherited, rather than combining with
  them.

## Value

A [`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html)
object.

## See also

[`add_type()`](https://msberends.github.io/plot2/reference/add_type.md)
for the other `add_*()` functions.

## Examples

``` r
if (requireNamespace("sf", quietly = TRUE)) {
  netherlands |> 
    plot2(colour_fill = "viridis", colour_transparency = 0.75) |>
    # add the same sf object, but now with empty fill and other options
    add_sf(netherlands,
           colour = "black",
           colour_fill = NA,
           linetype = 2,
           linewidth = 0.5)
}
#> Using category = area_km2
#> Using datalabels = province
#> Assuming datalabels.centroid = TRUE. Set to FALSE for a point-on-surface placing of datalabels.
```
