test_that("the time of forecasts follows the last observation", {
  data <- data.frame(id = 1, year = c(2001:2008, 2012:2020),
                     y = sin(1:17) + 1:17)
  fit  <- function(series) stats::arima(series, order = c(1L, 0L, 0L))
  expect_warning(result <- rpanelauto::panelauto(data, "y", c("id", "year"),
                                                 estimate = fit), "spaced")
  expect_equal(rpanelauto::panelauto_forecast(result, h = 2)$time,
               c(2021, 2022))
  result <- rpanelauto::panelauto(data, "y", c("id", "year"), estimate = fit,
                                  gaps = "fill")
  expect_equal(rpanelauto::panelauto_forecast(result, h = 2)$time,
               c(2021, 2022))
  data$year <- 2000 + c(1:8, 11:19) / 4
  expect_warning(result <- rpanelauto::panelauto(data, "y", c("id", "year"),
                                                 estimate = fit,
                                                 frequency = 4), "spaced")
  expect_equal(rpanelauto::panelauto_forecast(result, h = 1)$time, 2005)
  # integer periods: counted from the first observation, with or without gaps
  data$year <- c(1:8, 11:19)
  expect_warning(result <- rpanelauto::panelauto(data, "y", c("id", "year"),
                                                 estimate = fit,
                                                 frequency = 4), "spaced")
  filled <- rpanelauto::panelauto(data, "y", c("id", "year"), estimate = fit,
                                  frequency = 4, gaps = "fill")
  expect_equal(rpanelauto::panelauto_forecast(result, h = 2)$time,
               rpanelauto::panelauto_forecast(filled, h = 2)$time)
})
