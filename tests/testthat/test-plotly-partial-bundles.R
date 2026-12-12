
test_that("Can reduce saved file size with an basic (auto) partial bundle by half", {
  skip_on_cran()
  skip_if_not(Sys.which("pandoc") != "", "pandoc needed for this test")
  
  p1 <- plot_ly(x = 1:10, y = 1:10) %>% add_markers()
  p2 <- partial_bundle(p1)
  expect_match(plotlyjsBundle(p2)$name, "basic")
  
  f1 <- tempfile(fileext = ".html")
  f2 <- tempfile(fileext = ".html")
  file_size <- function(p, f) {
    owd <- setwd(dirname(f))
    on.exit(setwd(owd))
    htmlwidgets::saveWidget(p, f)
    file.info(f)$size / 1e6
  }
  expect_true(file_size(p1, f1) / 2 > file_size(p2, f2))
})

test_that("Can find the right bundle", {
  skip_on_cran()
  
  p1 <- plot_ly(z = ~volcano) %>% add_heatmap()
  p2 <- partial_bundle(p1)
  expect_match(plotlyjsBundle(p2)$name, "cartesian")
  
  p3 <- plot_ly(z = ~volcano) %>% add_surface()
  p4 <- partial_bundle(p3)
  expect_match(plotlyjsBundle(p4)$name, "gl3d")
  
  # At least right now, we don't support multiple partial bundles
  expect_warning(
    subplot(p1, p3) %>% partial_bundle(),
    "Using the main (full) bundle", 
    fixed = TRUE
  )
})

test_that("Throws an informative error if wrong bundle is specified", {
  p1 <- plot_ly(z = ~volcano) %>% add_heatmap()
  
  expect_error(
    partial_bundle(p1, type = "basic"),
    "The 'basic' bundle supports the following trace types: 'scatter', 'bar', 'pie'"
  )
})

test_that("Can select the unminified full bundle", {
  p <- add_markers(plot_ly(x = 1:2, y = 1:2))
  default <- plotlyjsBundle(plotly_build(p))
  expect_identical(default$script, "plotly-latest.min.js")

  full <- partial_bundle(p, type = "main", local = FALSE, minified = FALSE)
  dep <- plotlyjsBundle(full)
  expect_identical(dep$name, "plotly-main")
  expect_identical(dep$script, paste0("plotly-", default$version, ".js"))
  expect_identical(dep$src, list(href = "https://cdn.plot.ly"))
})

test_that("An automatic fallback honors the unminified full bundle", {
  p <- subplot(add_heatmap(plot_ly(z = ~volcano)), add_surface(plot_ly(z = ~volcano)))
  expect_warning(
    full <- partial_bundle(p, local = FALSE, minified = FALSE),
    "Using the main (full) bundle",
    fixed = TRUE
  )
  expect_silent(resolved <- verify_partial_bundle(full))
  dep <- plotlyjsBundle(resolved)
  expect_identical(dep$script, paste0("plotly-", dep$version, ".js"))
  expect_identical(dep$src, list(href = "https://cdn.plot.ly"))
})

test_that("Can specify the partial bundle", {
  skip_on_cran()
  
  p1 <- plot_ly(x = 1:10, y = 1:10) %>% add_markers()
  p2 <- partial_bundle(p1, type = "basic")
  p3 <- partial_bundle(p1, type = "cartesian")
  
  expect_match(plotlyjsBundle(p2)$name, "basic")
  expect_match(plotlyjsBundle(p3)$name, "cartesian")
  
})
