test_that("geom_split_col draws without polygon coercion warnings", {
  df <- data.frame(
    x = c("A", "B", "C"),
    y = c(3, 5, 4),
    fill1 = c("white", "grey80", "grey60"),
    fill2 = c("grey60", "white", "grey30")
  )

  p <- ggplot2::ggplot(df, ggplot2::aes(x, y, fill1 = fill1, fill2 = fill2)) +
    geom_split_col(colour = "black") +
    ggplot2::scale_fill_identity()

  tmp <- tempfile(fileext = ".pdf")
  grDevices::pdf(tmp)
  on.exit(grDevices::dev.off(), add = TRUE)

  expect_no_warning(ggplot2::ggplotGrob(p))
})
