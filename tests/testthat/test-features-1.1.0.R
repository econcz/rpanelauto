make_ar_data <- function(groups=c("A", "B"), n=24L) {
  set.seed(20261129)
  data.frame(
    country = rep(groups, each=n),
    year    = rep(seq(2001L, length.out=n), length(groups)),
    y       = as.numeric(replicate(length(groups),
                                   stats::arima.sim(list(ar=0.5), n)))
  )
}

ar1 <- function(series) stats::arima(series, order=c(1L, 0L, 0L))

test_that("as.data.frame and summary give the best model of every series", {
  result <- panelauto(make_ar_data(), "y", c("country", "year"),
                      estimate=ar1)
  table  <- as.data.frame(result)

  expect_s3_class(result, "panelauto")
  expect_equal(nrow(table), 2L)
  expect_equal(table$country, c("A", "B"))
  expect_equal(table$p, c(1, 1))
  expect_equal(table$d, c(0, 0))
  expect_equal(table$q, c(0, 0))
  expect_true(all(table$constant))
  expect_equal(table$aic, vapply(result$models, function(record)
    stats::AIC(record$model), numeric(1L)), ignore_attr=TRUE)
  expect_equal(table$nobs, c(24, 24))

  summary <- summary(result)
  expect_s3_class(summary, "summary.panelauto")
  expect_output(print(summary), "Best models for each time series")
  expect_output(print(result), "2 model\\(s\\) in 2 group\\(s\\)")

  # non-ARIMA models: orders NA, generic statistics where available
  table  <- as.data.frame(panelauto(make_ar_data(), "y",
                                    c("country", "year"),
                                    estimate=function(series)
                                      list(mean=mean(series))))
  expect_true(all(is.na(table$p)))
  expect_equal(table$class, c("list", "list"))
})

test_that("panelauto_heterogeneity describes the dispersion of the orders", {
  data   <- make_ar_data(c("A", "B", "C"))
  order  <- c(A=1L, B=2L, C=1L)
  result <- panelauto(data, "y", c("country", "year"),
                      estimate=function(series, ...) series,
                      postestimation=function(data, model) {
                        list(data=data,
                             model=stats::arima(model, order=c(
                               order[[data$country[1L]]], 0L, 0L)))
                      })
  het    <- panelauto_heterogeneity(result)
  p      <- het[het$order == "p", ]

  expect_equal(p$series, 3L)
  expect_equal(p$distinct, 2L)
  expect_equal(p$mode, 1)
  expect_equal(p$modal_share, 2 / 3)
  expect_equal(p$sd, stats::sd(c(1, 2, 1)))
  expect_equal(het[het$order == "d", "distinct"], 1L)
  expect_error(panelauto_heterogeneity(list()), "result of panelauto")
})

test_that("the default estimator is forecast::auto.arima", {
  skip_if_not_installed("forecast")
  result <- panelauto(make_ar_data(), "y", c("country", "year"),
                      seasonal=FALSE)
  expect_s3_class(result$models[[1L]]$model, "forecast_ARIMA")
  expect_false(anyNA(as.data.frame(result)$p))
})

test_that("the ts starts at the first time value", {
  start_of <- function(data, frequency=1, ...)
    panelauto(data, "y", c("country", "year"), frequency=frequency, ...,
              estimate=function(series) stats::start(series))$models[[1L]]$model

  data   <- make_ar_data()
  expect_equal(start_of(data), c(2001, 1))

  quarterly <- data
  quarterly$year <- rep(2001 + (0:23) / 4, 2L)
  expect_equal(start_of(quarterly, 4), c(2001, 1))
  quarterly$year <- rep(2001.5 + (0:23) / 4, 2L)
  expect_equal(start_of(quarterly, 4), c(2001, 3))

  monthly <- data
  monthly$year <- rep(seq(as.Date("2001-03-01"), by="month",
                          length.out=24L), 2L)
  expect_equal(start_of(monthly, 12), c(2001, 3))

  # whole numbers are years: an index 10, 20, ... has gaps unless its step
  # is given, and then starts at 1
  index  <- data
  index$year <- rep(seq_len(24L) * 10L, 2L)
  warnings <- testthat::capture_warnings(start_of(index))
  expect_length(warnings, 2L)
  expect_match(warnings, "Unequally spaced", all=TRUE)
  expect_equal(start_of(index, time_step=10), c(1, 1))
  expect_error(start_of(index, time_step=0), "time_step")
})

test_that("gaps in the time dimension warn, stop or are filled with NA", {
  data   <- make_ar_data()
  data   <- data[!(data$country == "A" & data$year == 2005L), ]
  length_of <- function(...)
    lapply(panelauto(data, "y", c("country", "year"), ...,
                     estimate=function(series)
                       c(length(series), sum(is.na(series))))$models,
           `[[`, "model")

  expect_warning(lengths <- length_of(), "Unequally spaced.*country=A")
  expect_equal(lengths[[1L]], c(23, 0))
  expect_error(length_of(gaps="stop"), "Unequally spaced.*country=A")
  expect_no_warning(lengths <- length_of(gaps="fill"))
  expect_equal(lengths[[1L]], c(24, 1))
  expect_equal(lengths[[2L]], c(24, 0))

  # the missing period is in its place
  filled <- panelauto(data, "y", c("country", "year"), gaps="fill",
                      estimate=function(series) as.numeric(series))
  expect_true(is.na(filled$models[[1L]]$model[5L]))
})

test_that("on_error stops, warns or skips a failing series", {
  data   <- make_ar_data()
  fails  <- function(series)
    if (series[1L] == data$y[1L]) stop("no convergence") else mean(series)

  expect_error(panelauto(data, "y", c("country", "year"), estimate=fails),
               "no convergence")
  expect_warning(
    result <- panelauto(data, "y", c("country", "year"), estimate=fails,
                        on_error="warn"),
    "Estimation failed for variable=y;country=A: no convergence")
  expect_length(result$models, 2L)
  expect_null(result$models[[1L]]$model)
  expect_equal(result$models[[1L]]$error, "no convergence")
  expect_null(result$models[[2L]]$error)
  expect_equal(as.data.frame(result)$error, c("no convergence", NA))

  expect_no_warning(
    result <- panelauto(data, "y", c("country", "year"), estimate=fails,
                        on_error="skip"))
  expect_named(result$models, "variable=y;country=B")
})

test_that("keep_models = FALSE keeps the summaries and save writes an rds", {
  data   <- make_ar_data()
  file   <- tempfile(fileext=".rds")
  result <- panelauto(data, "y", c("country", "year"), estimate=ar1,
                      keep_models=FALSE, save=file)

  expect_null(result$models[[1L]]$model)
  expect_equal(as.data.frame(result)$p, c(1, 1))
  expect_error(panelauto_forecast(result), "keep_models = FALSE")
  expect_equal(readRDS(file), result)
  expect_error(panelauto(data, "y", c("country", "year"), estimate=ar1,
                         save=1), "save.*file path")
})

test_that("panelauto_forecast returns one long data frame", {
  data   <- make_ar_data()
  result <- panelauto(data, "y", c("country", "year"), estimate=ar1)
  fc     <- panelauto_forecast(result, h=3, level=90)

  expect_equal(nrow(fc), 6L)
  expect_named(fc, c("variable", "country", "step", "time", "mean",
                     "lower", "upper"))
  expect_equal(fc$time, rep(2025:2027, 2L))
  expect_equal(fc$country, rep(c("A", "B"), each=3L))
  prediction <- stats::predict(result$models[[1L]]$model, n.ahead=3L)
  expect_equal(fc$mean[1:3], as.numeric(prediction$pred))
  expect_true(all(fc$lower < fc$mean & fc$mean < fc$upper))
  expect_error(panelauto_forecast(result, h=0), "h.*positive whole")
  expect_error(panelauto_forecast(result, level=100), "level")
})

test_that("reverse estimates every series in reverse time order", {
  data   <- make_ar_data()
  result <- panelauto(data, "y", c("country", "year"), reverse=TRUE,
                      estimate=function(series) as.numeric(series),
                      postestimation=function(data, model) {
                        data$position <- seq_len(nrow(data))
                        list(data=data, model=model)
                      })

  expect_equal(result$models[[1L]]$model, rev(data$y[1:24]))
  # the data keep the original row order; positions count backwards in time
  expect_equal(result$data$y, data$y)
  expect_equal(result$data$position[1:24], 24:1)

  backcast <- panelauto_forecast(
    panelauto(data, "y", c("country", "year"), reverse=TRUE,
              estimate=ar1), h=2)
  expect_true(all(is.na(backcast$time)))
  expect_output(print(panelauto(data, "y", c("country", "year"),
                                reverse=TRUE, estimate=ar1)),
                "in reverse time order")
})

test_that("parallel_panels and progress give the same result", {
  data     <- make_ar_data(c("A", "B", "C"))
  serial   <- panelauto(data, "y", c("country", "year"), estimate=ar1)
  expect_output(
    shown  <- panelauto(data, "y", c("country", "year"), estimate=ar1,
                        progress=TRUE), "100%")
  expect_equal(as.data.frame(shown), as.data.frame(serial))

  skip_if_not_installed("future.apply")
  future::plan(future::sequential)
  parallel <- panelauto(data, "y", c("country", "year"), estimate=ar1,
                        parallel_panels=TRUE)
  expect_equal(as.data.frame(parallel), as.data.frame(serial))
})

test_that("new arguments are validated", {
  data   <- make_ar_data()
  expect_error(panelauto(data, "y", c("country", "year"), estimate=ar1,
                         gaps="ignore"), "gaps")
  expect_error(panelauto(data, "y", c("country", "year"), estimate=ar1,
                         on_error="retry"), "on_error")
  expect_error(panelauto(data, "y", c("country", "year"), estimate=ar1,
                         reverse=NA), "reverse.*TRUE or FALSE")
  expect_error(panelauto(data, "y", c("country", "year"), estimate=ar1,
                         keep_models="no"), "keep_models.*TRUE or FALSE")
})
