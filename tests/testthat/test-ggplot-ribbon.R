

expect_traces <- function(gg, n.traces, name){
  stopifnot(is.numeric(n.traces))
  L <- expect_doppelganger_built(gg, paste0("ribbon-", name))
  all.traces <- L$data
  no.data <- sapply(all.traces, function(tr) {
    is.null(tr[["x"]]) && is.null(tr[["y"]])
  })
  has.data <- all.traces[!no.data]
  expect_equivalent(length(has.data), n.traces)
  list(traces=has.data, layout=L$layout)
}

huron <- data.frame(year = 1875:1972, level = as.vector(LakeHuron))
huron$decade <- with(huron, round(year/10) * 10)
huron$diff <- huron$year - huron$decade

p1 <- ggplot(data = huron) + 
  geom_ribbon(aes(x = year, ymin = level-1, ymax = level+1), 
              alpha = 0.1)

test_that("geom_ribbon() creates 1 trace & respects alpha transparency", {
  info <- expect_traces(p1, 1, "alpha")
  tr <- info$traces[[1]]
  expect_match(tr$fillcolor, "0.1)", fixed=TRUE)
})

p2 <- ggplot(data = huron, aes(group = factor(decade))) + 
  geom_ribbon(aes(x = diff, ymin = level-0.1, ymax = level+0.1))

test_that("geom_ribbon() with group aesthetic produces 1 trace", {
  info <- expect_traces(p2, 1, "group")
})

p3 <- ggplot(data = huron, aes(colour = factor(decade))) + 
  geom_ribbon(aes(x = diff, ymin = level-0.1, ymax = level+0.1))

test_that("geom_ribbon() with colour aesthetic produces multiple traces", {
  # 10 traces -- one for each decade
  info <- expect_traces(p3, 10, "colour")
})

p4 <- ggplot(data = huron, aes(fill = factor(decade))) + 
  geom_ribbon(aes(x = diff, ymin = level-0.1, ymax = level+0.1))

test_that("geom_ribbon() with fill aesthetic produces multiple traces", {
  # 10 traces -- one for each decade
  info <- expect_traces(p4, 10, "fill")
})

test_that("geom_ribbon() starts a new polygon after missing bounds", {
  df <- data.frame(
    x = 1:6,
    ymin = c(1, 2, NA, 4, 5, 6),
    ymax = c(11, 12, 13, NA, 15, 16)
  )
  p <- ggplot(df, aes(x, ymin = ymin, ymax = ymax)) + geom_ribbon()
  trace <- plotly_build(p)$x$data[[1]]

  expect_equal(as.numeric(trace$x), c(1, 2, 2, 2, 1, 1, NA, 5, 6, 6, 6, 5, 5))
  expect_equal(as.numeric(trace$y), c(1, 2, 2, 12, 11, 1, NA, 5, 6, 6, 16, 15, 5))
})

test_that("geom_ribbon() clears the ribbon in a frame with missing bounds", {
  df <- data.frame(
    x = rep(1:3, 2),
    ymin = c(1:3, rep(NA_real_, 3)),
    ymax = c(4:6, rep(NA_real_, 3)),
    stage = rep(c("complete", "missing"), each = 3)
  )
  p <- ggplot(df, aes(x, ymin = ymin, ymax = ymax, frame = stage)) +
    geom_ribbon()
  frames <- as.list(plotly_build(p)$x$frames)
  names(frames) <- vapply(frames, function(frame) frame$name, character(1))

  expect_identical(names(frames), c("complete", "missing"))
  expect_true(any(!is.na(frames[["complete"]]$data[[1]][["y"]])))
  expect_identical(as.integer(frames[["missing"]]$traces), 0L)
  y <- frames[["missing"]]$data[[1]][["y"]]
  expect_true(length(y) > 0L && all(is.na(y)))
})
