#' Split column geom (diagonal)
#'
#' Draws columns split into two triangles using fill1 and fill2.
#' Inherits stacking and dodging behaviour from geom_bar().
#'
#' @inheritParams ggplot2::geom_col
#' @param stat The statistical transformation to use on the data.
#'
#' @section Aesthetics:
#' `geom_split_col()` understands the following aesthetics (required aesthetics
#' are in bold):
#'
#' - **x**
#' - **y**
#' - **fill1**: fill colour for the first triangle
#' - **fill2**: fill colour for the second triangle
#' - colour
#' - linewidth
#' - linetype
#' - alpha
#' - width
#'
#' @examples
#' df <- data.frame(
#'   x = c("A", "B", "C"),
#'   y = c(3, 5, 4),
#'   fill1 = c("white", "grey80", "grey60"),
#'   fill2 = c("grey60", "white", "grey30")
#' )
#'
#' library(ggplot2)
#' ggplot(df, aes(x, y, fill1 = fill1, fill2 = fill2)) +
#'   geom_split_col(colour = "black") +
#'   scale_fill_identity()
#' @export
geom_split_col <- function(mapping = NULL, data = NULL,
                           stat = "identity",
                           position = "stack",
                           ...,
                           just = 0.5,
                           na.rm = FALSE,
                           show.legend = NA,
                           inherit.aes = TRUE) {

  layer(
    data = data,
    mapping = mapping,
    stat = stat,
    geom = GeomSplitCol,
    position = position,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    params = rlang::list2(
      just = just,
      na.rm = na.rm,
      ...
    )
  )
}

GeomSplitCol <- ggproto(
  "GeomSplitCol", GeomBar,

  required_aes = c("x", "y", "fill1", "fill2"),

  default_aes = aes(
    fill1 = "white",
    fill2 = "grey70",
    colour = NA,
    linewidth = 0.5,
    linetype = 1,
    alpha = NA,
    width = 0.9
  ),

  draw_panel = function(self, data, panel_params, coord) {

    # data already contains xmin/xmax/ymin/ymax (stacked if needed)

    n <- nrow(data)

    poly_data <- do.call(
      rbind,
      lapply(seq_len(n), function(i) {

        d <- data[i, ]

        tri1 <- data.frame(
          x = c(d$xmin, d$xmax, d$xmin),
          y = c(d$ymin, d$ymax, d$ymax),
          group = 2L * i - 1L,
          fill = as.character(d$fill1),
          colour = d$colour,
          linewidth = d$linewidth,
          linetype = d$linetype,
          alpha = d$alpha
        )

        tri2 <- data.frame(
          x = c(d$xmin, d$xmax, d$xmax),
          y = c(d$ymin, d$ymin, d$ymax),
          group = 2L * i,
          fill = as.character(d$fill2),
          colour = d$colour,
          linewidth = d$linewidth,
          linetype = d$linetype,
          alpha = d$alpha
        )

        rbind(tri1, tri2)
      })
    )

    GeomPolygon$draw_panel(poly_data, panel_params, coord)
  }
)
