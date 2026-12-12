test_that("Dutch date labels use mrt for March", {
  p <- plot_ly(x = as.Date("2026-03-01"), y = 1, type = "scatter", mode = "markers")
  p <- plotly_build(config(p, locale = "nl"))
  dep <- Filter(function(x) identical(x$name, "plotly-locale-nl"), p$dependencies)[[1]]
  path <- system_file(dep$src$file, dep$script, package = dep$package)
  script <- paste(readLines(path, warn = FALSE), collapse = "")
  script <- gsub("'", '"', gsub("[[:space:]]+", "", script), fixed = TRUE)
  months <- regmatches(script, regexpr("shortMonths:\\[[^]]+\\]", script))
  expect_match(months, 'shortMonths:["jan","feb","mrt","apr"', fixed = TRUE)
})
