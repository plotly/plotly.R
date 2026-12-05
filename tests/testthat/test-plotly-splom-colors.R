test_that("Categorical splom colors keep their dimension rows", {
  x <- 1:6
  y <- 11:16
  colors <- c("a", "b", "c", "a", "b", "c")
  plot <- plot_ly(
    type = "splom", color = colors, marker = list(size = y),
    dimensions = list(list(label = "X", values = x), list(label = "Y", values = y))
  )

  traces <- plotly_build(plot)$x$data
  expect_identical(vapply(traces, `[[`, character(1), "name"), c("a", "b", "c"))
  for (trace in traces) {
    rows <- colors == trace$name
    expect_identical(as.integer(trace$dimensions[[1]]$values), x[rows])
    expect_identical(as.integer(trace$dimensions[[2]]$values), y[rows])
    labels <- vapply(trace$dimensions, `[[`, character(1), "label")
    expect_identical(labels, c("X", "Y"))
    expect_identical(as.integer(trace$marker$size), y[rows])
  }
})

test_that("Splom dimensions stay arrays when a color group has one row", {
  data <- data.frame(x = 1:5, y = 11:15, group = c("a", "b", "a", "c", "b"))
  plot <- plot_ly(
    data, type = "splom", color = ~group,
    dimensions = list(list(label = "X", values = ~x), list(label = "Y", values = ~y))
  )

  json <- jsonlite::fromJSON(
    plotly_json(plot, jsonedit = FALSE), simplifyVector = FALSE
  )
  traces <- setNames(json$data, vapply(json$data, `[[`, character(1), "name"))
  expect_equal(traces$c$dimensions[[1]]$values, list(4))
  expect_equal(traces$c$dimensions[[2]]$values, list(14))
})

test_that("Splom grouping preserves axis and marker metadata", {
  colorscale <- list(list(0, "red"), list(1, "blue"))
  plot <- plot_ly(
    type = "splom", color = c("b", "a"),
    dimensions = list(
      list(label = "X", values = c(2, 8), axis = list(range = c(0, 10))),
      list(label = "Y", values = c(12, 18), axis = list(range = c(10, 20)))
    ),
    marker = list(
      size = c(11, 21), line = list(width = c(1, 2)), colorscale = colorscale,
      colorbar = list(tickvals = c(0, 10), ticktext = c("low", "high"))
    )
  )

  traces <- plotly_build(plot)$x$data
  expect_identical(vapply(traces, `[[`, character(1), "name"), c("a", "b"))
  sizes <- vapply(traces, function(trace) trace$marker$size, numeric(1))
  widths <- vapply(traces, function(trace) trace$marker$line$width, numeric(1))
  expect_equal(sizes, c(21, 11))
  expect_equal(widths, c(2, 1))
  for (trace in traces) {
    expect_equal(trace$dimensions[[1]]$axis$range, c(0, 10))
    expect_equal(trace$dimensions[[2]]$axis$range, c(10, 20))
    expect_identical(trace$marker$colorscale, colorscale)
    expect_equal(as.numeric(trace$marker$colorbar$tickvals), c(0, 10))
    expect_identical(as.character(trace$marker$colorbar$ticktext), c("low", "high"))
  }
})
