# Regressions of the external release review, round 2 (B2, A7)

test_that("B2 close numeric groups retain their rows", {
  keys <- c(1, 1 + .Machine$double.eps)
  d <- data.frame(g=rep(keys, each=2), t=rep(1:2, 2), y=1:4)
  expect_identical(length(rpanelauto::panelauto(d,"y",c("g","t"),mean)$models), 2L)
})

test_that("B2 subsecond groups retain their rows", {
  keys <- as.POSIXct("2020-01-01", tz="UTC") + c(0, 0.1)
  d <- data.frame(g=rep(keys, each=2), t=rep(1:2, 2), y=1:4)
  expect_identical(length(rpanelauto::panelauto(d,"y",c("g","t"),mean)$models), 2L)
})

test_that("A7 output names remain unique when the proposed prefix is occupied", {
  d <- data.frame(p=2,group_p=7,t=1:8,y=sin(1:8))
  x <- rpanelauto::panelauto(d,"y",c("p","group_p","t"),mean)
  z <- as.data.frame(x)
  expect_identical(anyDuplicated(names(z)),0L)
  expect_equal(z$group_p,7)
  expect_equal(z$group_group_p,2)
})

test_that("A7 forecast group columns remain individually addressable", {
  d <- data.frame(step=2,group_step=7,t=1:8,y=sin(1:8))
  fit <- function(s) stats::arima(s,order=c(0,0,0))
  for (estimator in list(fit,function(s) stop("skip"))) {
    x <- rpanelauto::panelauto(d,"y",c("step","group_step","t"),estimator,on_error="skip")
    expect_identical(anyDuplicated(names(rpanelauto::panelauto_forecast(x,2))),0L)
  }
})
