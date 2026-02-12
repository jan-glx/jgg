#' Stack position with fixed gaps
#'
#' Like position_stack(), but inserts a fixed vertical gap between stacked segments.
#'
#' @param gap numeric; gap size in data units
#' @export
position_stack_gap <- function(gap = 0.05) {
  ggplot2::ggproto(NULL, PositionStackGap, gap = gap)
}

PositionStackGap <- ggplot2::ggproto(
  "PositionStackGap", ggplot2::Position,

  required_aes = c("x", "y"),

  setup_params = function(self, data) {
    list(gap = self$gap)
  },

  compute_panel = function(data, params, scales) {
    gap <- params$gap

    data <- data[order(data$x, data$group), ]
    data$y[is.na(data$y)] <- 0

    do.call(
      rbind,
      lapply(split(data, data$x), function(df) {
        y0 <- cumsum(c(0, head(df$y, -1)))
        gap_offset <- gap * seq_along(df$y)

        df$ymin <- y0 + gap_offset
        df$ymax <- df$ymin + df$y
        df
      })
    )
  }
)
