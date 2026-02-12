context("position_stack_gap")

test_that("position_stack_gap computes ymin/ymax with gaps", {
  df <- data.frame(
    x = c(1, 1),
    y = c(1, 1),
    group = c(1, 2)
  )

  p <- ggplot2::ggplot(df, ggplot2::aes(x, y, fill = group)) +
    ggplot2::geom_col(position = position_stack_gap(gap = 0.1))

  gb <- ggplot2::ggplot_build(p)
  d <- gb$data[[1]]

  expect_true(all(c("ymin", "ymax") %in% names(d)))
  expect_true(diff(d$ymin) > 0)
})
