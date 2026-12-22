# note: test-ggplot-lines.R has some tests for date dynamicTicks

test_that("Discrete axis maps to categorical type", {
  g <- ggplot(mpg, aes(class, color = class)) + geom_bar()
  p <- ggplotly(g, dynamicTicks = "x")
  
  classes <- getLevels(mpg[["class"]])
  
  axisActual <- with(
    p$x$layout$xaxis, list(type, tickmode, categoryorder, categoryarray)
  )
  axisExpect <- list("category", "auto", "array", classes)
  expect_equivalent(axisActual, axisExpect)
  # trace data reflects the "domain" values
  expect_equivalent(
    sort(sapply(p$x$data, "[[", "x")), classes
  )
  
  # y-axis is left as expected
  axisActual <- with(
    p$x$layout$yaxis, list(type, tickmode)
  )
  axisExpect <- list("linear", "array")
  expect_equivalent(axisActual, axisExpect)
})

test_that("Categorical axis reflects custom scale mapping", {
  
  lims <- c("2seater", "suv")
  
  g <- ggplot(mpg, aes(class, color = class)) + 
    geom_bar() +
    scale_x_discrete(limits = lims)
  
  expect_warning(p <- ggplotly(g, dynamicTicks = "x"), 
                 regexp = "non-finite")
  
  axisActual <- with(
    p$x$layout$xaxis, list(type, tickmode, categoryorder, categoryarray)
  )
  axisExpect <- list("category", "auto", "array", lims)
  expect_equivalent(axisActual, axisExpect)
  expect_equivalent(
    sort(sapply(p$x$data, "[[", "x")), sort(lims)
  )
  
  labs <- c("small", "large")
  g <- ggplot(mpg, aes(class, color = class)) + 
    geom_bar() +
    scale_x_discrete(limits = lims, labels = labs)
  expect_warning(p <- ggplotly(g, dynamicTicks = "x"), 
                 regexp = "non-finite")
  
  axisActual <- with(
    p$x$layout$xaxis, list(type, tickmode, categoryorder, categoryarray)
  )
  axisExpect <- list("category", "auto", "array", labs)
  expect_equivalent(axisActual, axisExpect)
  expect_equivalent(
    sort(sapply(p$x$data, "[[", "x")), sort(labs)
  )
  
})

test_that("Time axis inverse transforms correctly", {
  
  d <- data.frame(
    x = seq(Sys.Date(), Sys.Date() + 9, length.out = 10), 
    y = rnorm(10)
  )
  
  l <- ggplotly(ggplot(d, aes(x, y)) + geom_line(), dynamicTicks = TRUE)$x
  
  expect_length(l$data, 1)
  expect_equivalent(l$layout$xaxis$type, "date")
  expect_equivalent(l$layout$xaxis$tickmode, "auto")
  expect_is(l$layout$xaxis$range, "Date")
  expect_equivalent(l$data[[1]][["x"]], d$x)
  
  d2 <- data.frame(
    x = seq(Sys.time(), Sys.time() + 9000, length.out = 10), 
    y = rnorm(10)
  )
  
  l2 <- ggplotly(ggplot(d2, aes(x, y)) + geom_line(), dynamicTicks = TRUE)$x
  
  expect_length(l2$data, 1)
  expect_equivalent(l2$layout$xaxis$type, "date")
  expect_equivalent(l2$layout$xaxis$tickmode, "auto")
  expect_is(l2$layout$xaxis$range, "POSIXt")
  expect_equivalent(l2$data[[1]][["x"]], d2$x)
  
})


test_that("Inverse maps colorbar data", {
  
  p <- ggplot(mpg, aes(hwy, manufacturer)) + 
    stat_bin2d(aes(fill = after_stat(density)), binwidth = c(3,1))
  
  l <- ggplotly(p, dynamicTicks = TRUE)$x
  
  expect_length(l$data, 2)
  expect_true(l$data[[2]]$y %in% unique(mpg$manufacturer))
  
})

test_that("Faceted discrete axes inverse transform per axis with dynamicTicks (#1416)", {
  db <- data.frame(
    x = c("a1", "b", "c1", "a2", "b", "c2"),
    Var = c("a", "a", "a", "b", "b", "b"),
    n = c(70, 50, 30, 30, 50, 70)
  )

  p_free <- ggplot(db, aes(x = reorder(x, n), y = n)) +
    geom_col() +
    coord_flip() +
    facet_wrap(~Var, scales = "free")

  l_free <- plotly_build(ggplotly(p_free, dynamicTicks = TRUE))$x
  expect_length(l_free$data, 2)
  expect_equivalent(l_free$data[[1]]$x, c(70, 50, 30))
  expect_equivalent(l_free$data[[1]]$y, c("a1", "b", "c1"))
  expect_equivalent(l_free$data[[2]]$x, c(30, 50, 70))
  expect_equivalent(l_free$data[[2]]$y, c("a2", "b", "c2"))
  expect_equivalent(l_free$layout$yaxis$categoryarray, c("c1", "b", "a1"))
  expect_equivalent(l_free$layout$yaxis2$categoryarray, c("a2", "b", "c2"))

  p_fixed <- ggplot(db, aes(x = reorder(x, n), y = n)) +
    geom_col() +
    coord_flip() +
    facet_wrap(~Var)

  l_fixed <- plotly_build(ggplotly(p_fixed, dynamicTicks = TRUE))$x
  expect_length(l_fixed$data, 2)
  expect_equivalent(l_fixed$data[[1]]$y, c("a1", "b", "c1"))
  expect_equivalent(l_fixed$data[[2]]$y, c("a2", "b", "c2"))

  p_unflipped <- ggplot(db, aes(x = reorder(x, n), y = n)) +
    geom_col() +
    facet_wrap(~Var, scales = "free")

  l_unflipped <- plotly_build(ggplotly(p_unflipped, dynamicTicks = TRUE))$x
  expect_length(l_unflipped$data, 2)
  expect_equivalent(l_unflipped$data[[1]]$x, c("a1", "b", "c1"))
  expect_equivalent(l_unflipped$data[[2]]$x, c("a2", "b", "c2"))
})

test_that("CoordFlip non-bar traces inverse transform discrete axis with dynamicTicks", {
  db <- data.frame(
    x = c("a1", "b", "c1", "a2", "b", "c2"),
    Var = c("a", "a", "a", "b", "b", "b"),
    n = c(70, 50, 30, 30, 50, 70)
  )

  p <- ggplot(db, aes(x = reorder(x, n), y = n)) +
    geom_point() +
    coord_flip() +
    facet_wrap(~Var, scales = "free")

  l <- plotly_build(ggplotly(p, dynamicTicks = TRUE))$x
  expect_length(l$data, 2)
  expect_equivalent(l$data[[1]]$x, c(70, 50, 30))
  expect_equivalent(l$data[[1]]$y, c("a1", "b", "c1"))
  expect_equivalent(l$data[[2]]$x, c(30, 50, 70))
  expect_equivalent(l$data[[2]]$y, c("a2", "b", "c2"))
})
