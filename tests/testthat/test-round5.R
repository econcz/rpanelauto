# Regressions of the external release review, round 5 (A9, A10)

test_that("A9 an integer64 grid crossing 2^53 keeps all observations", {
  skip_if_not_installed("bit64")
  d   <- data.frame(y=1:8)
  d$t <- bit64::as.integer64("9007199254740988") + bit64::as.integer64(0:7)
  fit <- function(s) c(n=length(s), mean=mean(s))
  for (g in c("warn", "stop", "fill")) {
    x <- rpanelauto::panelauto(d, "y", "t", fit, time_step=1, gaps=g)
    expect_equal(x$models[[1]]$model, c(n=8, mean=4.5))
  }
  x <- rpanelauto::panelauto(d, "y", "t", fit)
  expect_equal(x$models[[1]]$model, c(n=8, mean=4.5))
})

test_that("A10 integer64 offsets do not overflow across signs", {
  skip_if_not_installed("bit64")
  d   <- data.frame(y=c(1, 3))
  d$t <- bit64::as.integer64(c("-4611686018427387904", "4611686018427387904"))
  fit <- function(s) c(n=length(s), mean=mean(s))
  for (g in c("stop", "fill")) {
    x <- rpanelauto::panelauto(d, "y", "t", fit, time_step=2^63, gaps=g)
    expect_equal(x$models[[1]]$model, c(n=2, mean=2))
  }
  d$t <- bit64::as.integer64(c("-9223372036854775807", "9223372036854775807"))
  expect_error(rpanelauto::panelauto(d, "y", "t", fit, time_step=1,
                                     gaps="stop"), "Unequally")
})
