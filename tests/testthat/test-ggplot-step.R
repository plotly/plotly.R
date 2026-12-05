

# Dataset for test
oranges <- subset(Orange, Tree %in% c(1, 2))
# Line shapes available in plotly: "linear", "spline", "hv", "vh", "hvh", "vhv"

gg <- ggplot(oranges, aes(x=age, y=circumference,
                          group=Tree, colour=factor(Tree)))

test_that("direction hv is translated to shape=hv", {
  gg.hv <- gg + geom_step()
  L <- expect_doppelganger_built(gg.hv, "step-gg.hv")
  expect_equivalent(length(L$data), 2)
  expect_identical(L$data[[1]]$line$shape, "hv")
})

test_that("direction vh is translated to shape=vh", {
  gg.vh <- gg + geom_step(direction = "vh")
  L <- expect_doppelganger_built(gg.vh, "step-gg.vh")
  expect_equivalent(length(L$data), 2)
  expect_identical(L$data[[1]]$line$shape, "vh")
})

test_that("direction hvh is translated to shape=hvh", {
  gg.hvh <- gg + geom_step(direction="hvh")
  L <- expect_doppelganger_built(gg.hvh, "step-gg.hvh")
  expect_equivalent(length(L$data), 2)
  expect_identical(L$data[[1]]$line$shape, "hvh")
})

test_that("direction vhv is translated to shape=vhv", {
  gg.vhv <- gg + geom_step(direction="vhv")
  L <- expect_doppelganger_built(gg.vhv, "step-gg.vhv")
  expect_equivalent(length(L$data), 2)
  expect_identical(L$data[[1]]$line$shape, "vhv")
})


test_that("`stat_ecdf` renders correctly", {
  df <- data.frame(
    x = c(rnorm(100, 0, 3), rnorm(100, 0, 10)),
    g = gl(2, 100)
  )
  
  p <- ggplot(df, aes(x)) + stat_ecdf(geom = "step")
  expect_doppelganger(ggplotly(p), "step-ecdf")
  
  p <- ggplot(df, aes(x, colour = g)) + stat_ecdf()
  expect_doppelganger(ggplotly(p), "step-ecdf-multiple")
})

test_that("step traces reach the edge of a missing observation", {
  d <- data.frame(x = 1:5, y = c(1, 2, NA, 1, 1))
  p <- ggplot(d, aes(x, y))

  hv <- plotly_build(ggplotly(p + geom_step()))$x$data[[1]]
  expect_identical(hv$line$shape, "hv")
  expect_equal(as.numeric(hv$x), c(1, 2, 3, 3, 4, 5))
  expect_equal(as.numeric(hv$y), c(1, 2, 2, NA, 1, 1))
  expect_identical(as.character(hv$hoverinfo), c("text", "text", "skip", rep("text", 3)))

  vh <- plotly_build(ggplotly(p + geom_step(direction = "vh")))$x$data[[1]]
  expect_identical(vh$line$shape, "vh")
  expect_equal(vh$x, hv$x)
  expect_equal(as.numeric(vh$y), c(1, 2, NA, 1, 1, 1))
  expect_identical(as.character(vh$hoverinfo), c(rep("text", 3), "skip", rep("text", 2)))
})

test_that("step corners at missing values stay within their groups", {
  d <- data.frame(
    x = c(1:7, 1:4),
    y = c(NA, 2, NA, NA, 3, 4, NA, 8, NA, 9, 10),
    group = rep(c("a", "b"), c(7, 4)),
    id = letters[1:11]
  )
  p <- ggplot(d, aes(x, y, group = group, key = id)) + geom_step()
  trace <- plotly_build(ggplotly(p))$x$data[[1]]
  corners <- which(trace$hoverinfo == "skip")

  expect_equal(trace$x[corners], c(3, 2))
  expect_equal(trace$y[corners], c(2, 8))
  expect_true(all(is.na(trace$key[corners])))
  expect_length(trace$key, length(trace$x))
})
