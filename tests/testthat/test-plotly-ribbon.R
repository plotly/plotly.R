test_that("add_ribbons() splits missing bounds within each group", {
  df <- data.frame(
    group = c(rep("a", 6), rep("b", 2)),
    x = c(1:6, 3:4),
    ymin = c(1, 2, NA, 4, 5, 6, 0, 0),
    ymax = c(11, 12, 13, NA, 15, 16, 1, 1)
  )
  df <- dplyr::group_by(df[c(5, 4, 1, 7, 6, 2, 3, 8), ], group)
  p <- add_ribbons(plot_ly(df), x = ~x, ymin = ~ymin, ymax = ~ymax)
  trace <- plotly_build(p)$x$data[[1]]

  expect_equal(trace$fill, "toself")
  expect_equal(
    as.numeric(trace$x),
    c(1, 2, 2, 2, 1, NA, 5, 6, 6, 6, 5, NA, 3, 4, 4, 4, 3)
  )
  expect_equal(
    as.numeric(trace$y),
    c(1, 2, 2, 12, 11, NA, 5, 6, 6, 16, 15, NA, 0, 0, 0, 1, 1)
  )
})

test_that("add_ribbons() connects gaps along each ribbon edge", {
  df <- data.frame(
    x = 1:5,
    ymin = c(0, 0, NA, 0, 0),
    ymax = c(1, 1, NA, 1, 1)
  )
  p <- add_ribbons(plot_ly(df), x = ~x, ymin = ~ymin, ymax = ~ymax,
                   connectgaps = TRUE)
  trace <- plotly_build(p)$x$data[[1]]
  valid <- !is.na(trace$y)

  expect_true(trace$connectgaps)
  expect_equal(as.numeric(trace$x[valid]), c(1, 2, 4, 5, 5, 5, 4, 2, 1))
  expect_equal(as.numeric(trace$y[valid]), c(0, 0, 0, 0, 0, 1, 1, 1, 1))
})

test_that("add_ribbons() clears the ribbon in a frame with missing bounds", {
  df <- data.frame(
    x = rep(1:3, 2),
    ymin = c(1:3, rep(NA_real_, 3)),
    ymax = c(4:6, rep(NA_real_, 3)),
    stage = rep(c("complete", "missing"), each = 3)
  )
  p <- add_ribbons(plot_ly(df), x = ~x, ymin = ~ymin, ymax = ~ymax,
                   frame = ~stage)
  frames <- as.list(plotly_build(p)$x$frames)
  names(frames) <- vapply(frames, function(frame) frame$name, character(1))

  expect_identical(names(frames), c("complete", "missing"))
  expect_true(any(!is.na(frames[["complete"]]$data[[1]][["y"]])))
  expect_identical(as.integer(frames[["missing"]]$traces), 0L)
  y <- frames[["missing"]]$data[[1]][["y"]]
  expect_true(length(y) > 0L && all(is.na(y)))
})

test_that("add_ribbons() keeps the trace order when a bound is missing", {
  df <- data.frame(
    x = c(2:5, 1:4),
    ymin = 1:8,
    ymax = 11:18,
    series = rep(c("a", "b"), each = 4)
  )
  trace_names <- function(data) {
    p <- add_ribbons(plot_ly(data), x = ~x, ymin = ~ymin, ymax = ~ymax,
                     color = ~series)
    vapply(plotly_build(p)$x$data, function(trace) trace$name, character(1))
  }

  expect_identical(trace_names(df), c("b", "a"))
  df$ymin[3] <- NA_integer_
  expect_identical(trace_names(df), c("b", "a"))
})
