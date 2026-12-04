test_that("varying tooltips do not break a line into single points", {
  data <- data.frame(x = c(3, 1, 4, 2), y = 1:4, label = letters[1:4])
  p <- ggplot(data, aes(x, y, text = label)) + geom_line()
  traces <- ggplotly(p, tooltip = "text")$x$data
  ordered <- data[order(data$x), ]

  expect_length(traces, 1)
  expect_equal(traces[[1]]$x, ordered$x)
  expect_equal(traces[[1]]$y, ordered$y)
  expect_equal(traces[[1]]$text, ordered$label)
})

test_that("path tooltips preserve colour-based and explicit grouping", {
  data <- data.frame(
    x = rep(1:3, times = 2), y = 1:6,
    series = rep(c("a", "b"), each = 3), label = letters[1:6]
  )
  coords <- function(p) {
    lapply(ggplotly(p)$x$data, function(trace) trace[c("x", "y")])
  }

  colour <- ggplot(data, aes(x, y, colour = series))
  line_with_text <- suppressWarnings(geom_line(aes(text = label)))
  expect_equal(
    coords(colour + line_with_text),
    coords(colour + geom_line())
  )

  grouped <- ggplot(data, aes(x, y, group = series))
  path_with_text <- suppressWarnings(geom_path(aes(text = label)))
  expect_equal(
    coords(grouped + path_with_text),
    coords(grouped + geom_path())
  )
})

test_that("a non-inheriting path ignores the plot's group mapping", {
  data <- data.frame(x = c(3, 1, 4, 2), y = 1:4, label = letters[1:4])
  path <- suppressWarnings(
    geom_path(aes(x, y, text = label), inherit.aes = FALSE)
  )
  p <- ggplot(data, aes(group = label)) + path
  traces <- ggplotly(p, tooltip = "text")$x$data

  expect_length(traces, 1)
  expect_equal(traces[[1]]$x, data$x)
  expect_equal(traces[[1]]$text, data$label)
})
