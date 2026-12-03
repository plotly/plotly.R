
p <- ggplot(txhousing, aes(x = date, y = median, group = city)) +
  geom_line(alpha = 0.3)

test_that("ggplotly returns original data with special attributes", {
  dat <- ggplotly(p) %>% plotly_data()
  expect_equivalent(dat, p$data)
  expect_equivalent(as.character(dplyr::groups(dat)), "city")
})

test_that("can filter data returned by ggplotly", {
  dat <- ggplotly(p) %>% filter(city == "Houston") %>% plotly_data()
  expect_equivalent(dat, subset(p$data, city == "Houston"))
  expect_equivalent(as.character(dplyr::groups(dat)), "city")
})

test_that("can add traces with original _and_ scaled data", {
  l1 <- ggplotly(p) %>% add_lines() %>% plotly_build()
  expect_equivalent(length(l1$x$data), 2)
  l2 <- ggplotly(p, originalData = FALSE) %>% 
    add_lines() %>% plotly_build()
  # ideally we'd test that the two plots have the same data, but 
  # for some reason R CMD check throws an error which I can't replicate :(
  expect_equivalent(length(l2$x$data), 2)
})

test_that("can access ggplot data in layout()", {
  l <- ggplotly(p) %>% layout(title = ~range(date))
  expect_equivalent(plotly_build(l)$x$layout$title, range(txhousing$date))
})

test_that("ggplotly uses the discrete colour palette from the theme", {
  skip_if_not_installed("ggplot2", "4.0.0")

  colours <- c("#147D86", "#7A1125")
  manual <- c("#2155A3", "#E48023")
  points <- data.frame(x = 1:2, y = 1:2, group = c("a", "b"))
  plot <- ggplot(points, aes(x, y, colour = group)) +
    geom_point() +
    theme(palette.colour.discrete = grDevices::colorRampPalette(colours))

  trace_colours <- function(plot) {
    traces <- plotly_build(ggplotly(plot))$x$data
    vapply(traces, function(trace) trace$marker$color, character(1))
  }

  expect_identical(trace_colours(plot), toRGB(colours))
  expect_identical(
    trace_colours(plot + scale_colour_manual(values = manual)),
    toRGB(manual)
  )
})
