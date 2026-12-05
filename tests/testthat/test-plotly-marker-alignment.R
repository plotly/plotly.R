test_that("marker arrays follow retained point coordinates", {
  colorscale <- list(list(0, "blue"), list(0.5, "purple"), list(1, "green"))
  p <- plot_ly() %>% add_trace(
    type = "scatter", mode = "markers",
    x = c(NA, 2, 3, 4, 5), y = 0,
    marker = list(
      color = c(0, 0, 0.5, 1, 1),
      size = 5:9,
      cmin = 0, cmax = 1, colorscale = colorscale,
      line = list(color = c("red", "blue", "green", "black", "purple"), width = 2)
    )
  )

  expect_warning(built <- plotly_build(p), "Ignoring 1 observations")
  trace <- built$x$data[[1]]
  expect_equal(as.numeric(trace$x), 2:5)
  expect_equal(as.numeric(trace$marker$color), c(0, 0.5, 1, 1))
  expect_equal(as.numeric(trace$marker$size), 6:9)
  expect_equal(as.character(trace$marker$line$color), c("blue", "green", "black", "purple"))
  expect_equal(trace$marker$line$width, 2)
  expect_equal(trace$marker$colorscale, colorscale)
})

test_that("marker arrays stay aligned when observations are split into traces", {
  p <- plot_ly(
    x = c(10, 20, NA, 40, 50), y = 0, split = c("b", "a", "b", "a", "b"),
    type = "scattergl", mode = "markers", marker = list(size = c(1, 2, 3, 4, 5))
  )

  expect_warning(built <- plotly_build(p), "Ignoring 1 observations")
  traces <- setNames(built$x$data, vapply(built$x$data, `[[`, "", "name"))
  expect_equal(as.numeric(traces$a$x), c(20, 40))
  expect_equal(as.numeric(traces$a$marker$size), c(2, 4))
  expect_equal(as.numeric(traces$b$x), c(10, 50))
  expect_equal(as.numeric(traces$b$marker$size), c(1, 5))
})
