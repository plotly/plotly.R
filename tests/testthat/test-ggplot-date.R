

test_that("datetimes are converted to e.g. 2013-01-02 05:00:00", {
  withr::local_locale(c("LC_TIME" = "en_US"))
  in.str <- c("17 Mar 1983 06:33:44 AM",
              "17 Mar 1984 01:59:55 PM")
  time.obj <- strptime(in.str, "%d %b %Y %I:%M:%S %p")
  out.str <- strftime(time.obj, "%Y-%m-%d %H:%M:%S")
  df <- rbind(data.frame(who = "me", time.obj, dollars = c(1.1, 5.6)),
              data.frame(who = "you", time.obj, dollars = c(10.2, 0)))
  gg <- ggplot(aes(time.obj, dollars, color = who), data = df) + geom_line()
  info <- expect_doppelganger_built(gg, "date-strings")
  expect_equivalent(length(info$data), 2)
  for(trace in info$data[1:2]){
    expect_equivalent(as.numeric(time.obj), trace$x)
  }
})

test_that("class Date is supported", {
  df <- data.frame(
    x = c("2013-01-01", "2013-01-02", "2013-01-03"),
    y = c(2, 3, 2.5)
  )
  df$x <- as.Date(df$x)
  gg <- ggplot(df) + geom_line(aes(x = x, y = y))
  info <- expect_doppelganger_built(gg, "date-class-Date")
  expect_equivalent(length(info$data), 1)
})

test_that("scale_x_date and irregular time series work", {
  df <- data.frame(
    date = seq(as.Date("2121-12-12"), len = 100, by = "1 day")[sample(100, 50)],
    price = runif(50)
  )
  df <- df[order(df$date), ]
  dt <- qplot(date, price, data = df, geom = "line") + theme(aspect.ratio = 1/4)
  
  info <- expect_warning(expect_doppelganger_built(dt, "date-irregular-time-series"), 
                         regexp = "Aspect ratios aren't yet implemented")
})

test_that("smooth tooltips display dates", {
  dates <- seq(as.Date("1967-07-01"), by = "day", length.out = 10)
  df <- data.frame(date = dates, value = (1:10)^2)
  gg <- ggplot(df, aes(date, value)) +
    geom_point() +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE)

  traces <- plotly_build(ggplotly(gg, tooltip = "x"))$x$data

  expect_identical(as.character(traces[[1]]$text), paste0("date: ", dates))
  expect_identical(
    as.character(traces[[2]]$text[c(1, length(traces[[2]]$text))]),
    paste0("date: ", dates[c(1, 10)])
  )
  expect_equal(range(traces[[2]]$x), range(as.numeric(dates)))
})

test_that("smooth tooltips display datetimes in the scale timezone", {
  times <- as.POSIXct("2024-08-05 13:20:00", tz = "America/New_York") +
    3600 * (0:9)
  df <- data.frame(time = times, value = (1:10)^2)
  gg <- ggplot(df, aes(time, value)) +
    geom_smooth(method = "lm", formula = y ~ x, se = FALSE) +
    scale_x_datetime(timezone = "America/New_York")

  traces <- plotly_build(ggplotly(gg, tooltip = "x"))$x$data

  expect_identical(
    as.character(traces[[1]]$text[c(1, length(traces[[1]]$text))]),
    paste0("time: ", format(times[c(1, 10)]))
  )
  expect_equal(range(traces[[1]]$x), range(as.numeric(times)))
})
