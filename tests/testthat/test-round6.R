# Regressions of the external release review, round 6 (A11, A12, A13)

test_that("A11 forecast times stay distinct for numeric times near 2^53", {
  d   <- data.frame(t=2^53 - 7:0, y=sin(1:8))
  x   <- rpanelauto::panelauto(d, "y", "t",
                               function(s) stats::arima(s, order=c(0,0,0)))
  f   <- rpanelauto::panelauto_forecast(x, 3)
  expect_identical(anyDuplicated(f$time), 0L)
  expect_equal(f$time, 9:11)
  d$t <- 2000:2007
  x   <- rpanelauto::panelauto(d, "y", "t",
                               function(s) stats::arima(s, order=c(0,0,0)))
  expect_equal(rpanelauto::panelauto_forecast(x, 2)$time, c(2008, 2009))
})

test_that("A13 an off-grid observation is unequally spaced", {
  fit <- function(s) length(s)
  d   <- data.frame(t=c(0, 1e9, 2000000001), y=1:3)
  expect_error(rpanelauto::panelauto(d, "y", "t", fit, time_step=1e9,
                                     gaps="stop"), "Unequally")
  expect_error(rpanelauto::panelauto(d, "y", "t", fit, time_step=1e9,
                                     gaps="fill"), "cannot place")
  d$t <- c(0, 1e9, 2e9)
  expect_identical(rpanelauto::panelauto(d, "y", "t", fit, time_step=1e9,
                                         gaps="stop")$models[[1]]$model, 3L)
  d$t <- c(0, 0.1, 0.2, 0.3)[1:3]
  expect_identical(rpanelauto::panelauto(d, "y", "t", fit, time_step=0.1,
                                         gaps="stop")$models[[1]]$model, 3L)
  skip_if_not_installed("bit64")
  d$t <- bit64::as.integer64(c("0", "1000000000", "2000000001"))
  expect_error(rpanelauto::panelauto(d, "y", "t", fit, time_step=1e9,
                                     gaps="stop"), "Unequally")
  expect_error(rpanelauto::panelauto(d, "y", "t", fit, time_step=1e9,
                                     gaps="fill"), "cannot place")
})

test_that("A12 help states the cutoff for calendar times", {
  skip_if_not("rpanelauto" %in% rownames(utils::installed.packages()),
              "the Rd database needs the installed package")
  rd   <- tools::Rd_db("rpanelauto")[["panelauto.Rd"]]
  help <- gsub("[[:space:]]+", " ",
               paste(capture.output(tools::Rd2txt(rd)), collapse=" "))
  expect_true(grepl("integer64", help, fixed=TRUE))
  expect_true(grepl("counts periods from the first observation", help,
                    fixed=TRUE))
})
