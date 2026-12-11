test_that("summaries have an aicc column and ETS components (1.1.0)", {
  skip_if_not_installed("forecast")
  set.seed(1L)
  data <- data.frame(
    country = rep(c("A", "B"), each = 30L),
    year    = rep(1991:2020, 2L),
    y       = c(100 + cumsum(stats::rnorm(30L)), 50 + cumsum(stats::rnorm(30L)))
  )
  arima <- rpanelauto::panelauto(data, "y", c("country", "year"),
                                 seasonal = FALSE)
  table <- as.data.frame(arima)
  expect_true("aicc" %in% names(table))
  expect_false("error_type" %in% names(table))
  expect_equal(table$aicc[1L], arima$models[[1L]]$model$aicc)

  ets   <- rpanelauto::panelauto(data, "y", c("country", "year"),
                                 estimate = forecast::ets)
  table <- as.data.frame(ets)
  fit   <- ets$models[[1L]]$model
  expect_identical(table$error_type[1L], fit$components[1L])
  expect_identical(table$trend[1L], fit$components[2L])
  expect_identical(table$season[1L], fit$components[3L])
  expect_identical(table$damped[1L], as.logical(fit$components[4L]))
  expect_equal(table$alpha[1L], unname(fit$par["alpha"]))
  expect_equal(table$aicc[1L], fit$aicc)
  expect_equal(table$sigma2[1L], fit$sigma2)
  hetero <- rpanelauto::panelauto_heterogeneity(ets)
  expect_setequal(hetero$order, c("error_type", "trend", "damped", "season"))
  expect_true(all(hetero$series == 2L))
})

test_that("arguments of estimate are not partially matched (d of auto.arima)", {
  skip_if_not_installed("forecast")
  d  <- read.csv(system.file("extdata", "grunfeld.csv", package = "rpanelauto"))
  d3 <- d[d$company <= 3, ]
  r1 <- panelauto(d3, "invest", c("company", "year"),
                  estimate = forecast::auto.arima, d = 1)
  r2 <- panelauto(data = d3, "invest", c("company", "year"),
                  estimate = forecast::auto.arima, d = 1)
  r3 <- panelauto(d3, "invest", c("company", "year"), forecast::auto.arima,
                  1, d = 1)
  for (r in list(r1, r2, r3)) expect_equal(as.data.frame(r)$d, c(1, 1, 1))
  expect_error(panelauto(vars = "invest"), "'data' must be a data frame")
  expect_error(panelauto(d3), "'vars' must be")
})
