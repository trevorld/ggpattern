#-----------------------------------------------------------------------------
#' Scales for pattern shapes
#'
#' The default discrete palette provides six shapes for the "pch" pattern.
#' Use [scale_pattern_shape_manual()] to supply shapes for additional levels.
#' Ordered palettes can represent ordinal or numeric values. For example,
#' `c("convex3", "convex4", "convex5")` represents an increasing number of sides
#' for the "regular_polygon" pattern.
#'
#' @param solid Should the shapes be solid, `TRUE`, or hollow,
#'   `FALSE`?  If `NULL` (and `palette` is `NULL`) uses the `palette.pattern_shape.discrete`
#'   theme element (see [pattern_palettes]) else solid shapes.
#' @param palette A palette function. Discrete and ordinal scales also accept
#'   a character vector of shapes (see [scales::pal_manual()]).
#'   For numeric (`pch`) shapes on a discrete scale, use
#'   `palette = scales::pal_manual(c(1, 2, 3))` or [scale_pattern_shape_manual()].
#'   Takes precedence over `solid` or `choices`.
#' @param choices An ordered vector of shapes for a continuous or binned scale.
#'   The continuous scale divides its limits into equal-width intervals,
#'   one per shape. The binned scale assigns shapes to the intervals defined by
#'   its breaks. Both scales can also use a function supplied through
#'   `palette` or the `palette.pattern_shape.continuous` theme element
#'   (see [pattern_palettes]).
#' @param guide A guide name or object for the continuous scale.
#' @param ... Other arguments passed to [ggplot2::discrete_scale()],
#'   [ggplot2::continuous_scale()] or [ggplot2::binned_scale()].
#' @return A [ggplot2::Scale] object.
#' @examples
#'   if (require("ggplot2")) {
#'     # 'pch' pattern example
#'     gg <- ggplot(mtcars, aes(as.factor(cyl), mpg)) +
#'       geom_violin_pattern(aes(fill = as.factor(cyl),
#'                               pattern_shape = as.factor(cyl)),
#'         pattern = 'pch',
#'         pattern_density = 0.3,
#'         pattern_angle = 0,
#'         colour  = 'black'
#'       ) +
#'       theme_bw(18) +
#'       theme(legend.position = 'none') +
#'       scale_pattern_shape() +
#'       labs(
#'         title    = "ggpattern::geom_violin_pattern()",
#'         subtitle = "pattern = 'pch'"
#'       )
#'     plot(gg)
#'
#'     # Map increasing values to polygons with more sides
#'     polygons <- data.frame(x = 1:3, y = 1, sides = 3:5)
#'     gg <- ggplot(polygons, aes(x, y, pattern_shape = sides)) +
#'       geom_col_pattern(pattern = "regular_polygon") +
#'       scale_pattern_shape_continuous(choices = paste0("convex", 3:5))
#'     plot(gg)
#'   }
#'
#' @export
#-----------------------------------------------------------------------------
scale_pattern_shape <- function(..., solid = NULL, palette = NULL) {
  discrete_scale("pattern_shape",
                 palette = as_scale_palette(palette, solid, shape_pal, "discrete", "pattern_shape"),
                 fallback.palette = shape_pal(),
                 ...)
}

#-----------------------------------------------------------------------------
#' @rdname scale_pattern_shape
#' @export
#-----------------------------------------------------------------------------
scale_pattern_shape_discrete <- scale_pattern_shape

#-----------------------------------------------------------------------------
#' @rdname scale_pattern_shape
#' @export
#-----------------------------------------------------------------------------
scale_pattern_shape_ordinal <- scale_pattern_shape

#-----------------------------------------------------------------------------
#' @rdname scale_pattern_shape
#' @export
#-----------------------------------------------------------------------------
scale_pattern_shape_continuous <- function(..., choices = NULL, palette = NULL, guide = "legend") {
  ggplot2::continuous_scale(
    "pattern_shape",
    palette = as_scale_palette(palette, choices, pal_choices_continuous, "continuous", "pattern_shape", "choices"),
    fallback.palette = pal_required("pattern_shape", "continuous", "choices"),
    guide = guide,
    ...
  )
}

#-----------------------------------------------------------------------------
#' @rdname scale_pattern_shape
#' @export
#-----------------------------------------------------------------------------
scale_pattern_shape_binned <- function(..., choices = NULL, palette = NULL) {
  pal_choices <- function(choices) {
    discrete_palette <- scales::pal_manual(choices)
    function(x) discrete_palette(length(x))
  }
  ggplot2::binned_scale(
    "pattern_shape",
    palette = as_scale_palette(palette, choices, pal_choices, "continuous", "pattern_shape", "choices"),
    fallback.palette = pal_required("pattern_shape", "continuous", "choices", scale_type = "binned"),
    ...
  )
}
