# Regressions of the external release review, round 8 (A18, A19, A20)

fit_n <- function(s) length(s)
origin <- as.POSIXct("2026-01-01", tz="UTC")

test_that("A18 a 10 microsecond shift on a 1 ms POSIXct grid is off-grid", {
  d <- data.frame(t=origin + (0:7) / 1000, y=sin(1:8))
  expect_identical(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=0.001,
                                         gaps="stop")$models[[1]]$model, 8L)
  d$t[5] <- d$t[5] + 1e-5
  expect_error(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=0.001,
                                     gaps="stop"), "Unequally")
  expect_error(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=0.001,
                                     gaps="fill"), "cannot place")
  expect_warning(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=0.001),
                 "Unequally")
})

test_that("A19 1,000 times 1 ms apart are regular with an inferred step", {
  d <- data.frame(t=origin + (0:999) / 1000, y=sin(1:1000))
  expect_identical(rpanelauto::panelauto(d, "y", "t", fit_n,
                                         gaps="stop")$models[[1]]$model, 1000L)
  d <- d[-500, ]
  expect_error(rpanelauto::panelauto(d, "y", "t", fit_n, gaps="stop"),
               "Unequally")
  # filling decimal times needs an explicit step (round 12)
  expect_error(rpanelauto::panelauto(d, "y", "t", fit_n, gaps="fill"),
               "needs 'time_step'")
  expect_identical(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=0.001,
                                         gaps="fill")$models[[1]]$model, 1000L)
})

test_that("A20 whole doubles -1 and 2^53 are off a 2^53 grid", {
  d <- data.frame(t=c(-1, 2^53), y=1:2)
  expect_error(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=2^53,
                                     gaps="stop"), "Unequally")
  expect_error(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=2^53,
                                     gaps="fill"), "cannot place")
  d$t <- c(0, 2^53)
  expect_identical(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=2^53,
                                         gaps="stop")$models[[1]]$model, 2L)
})

test_that("grids accumulated in doubles still pass", {
  d <- data.frame(t=cumsum(rep(0.1, 1000)), y=sin(1:1000))
  expect_identical(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=0.1,
                                         gaps="stop")$models[[1]]$model, 1000L)
})
