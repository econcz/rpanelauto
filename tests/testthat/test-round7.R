# Regressions of the external release review, round 7 (A14, A15, A16, A17)

fit_n <- function(s) length(s)
arima0 <- function(s) stats::arima(s, order=c(0, 0, 0))

test_that("A14 POSIXct times 0.1 s apart are equally spaced", {
  d <- data.frame(t=as.POSIXct("2026-01-01", tz="UTC") + (0:7) / 10,
                  y=sin(1:8))
  for (g in c("stop", "fill"))
    expect_identical(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=0.1,
                                           gaps=g)$models[[1]]$model, 8L)
  expect_no_warning(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=0.1))
  d$t[8] <- d$t[8] + 0.05
  expect_error(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=0.1,
                                     gaps="stop"), "Unequally")
})

test_that("A15 integer64 times one tick off a 2^53 grid are off-grid", {
  skip_if_not_installed("bit64")
  d   <- data.frame(y=1:2)
  d$t <- bit64::as.integer64(c("0", "9007199254740993"))
  expect_error(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=2^53,
                                     gaps="stop"), "Unequally")
  expect_error(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=2^53,
                                     gaps="fill"), "cannot place")
  d$t <- bit64::as.integer64(c("0", "9007199254740992"))
  expect_identical(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=2^53,
                                         gaps="stop")$models[[1]]$model, 2L)
  d$t <- bit64::as.integer64(c("-4611686018427387904", "4611686018427387905"))
  expect_error(rpanelauto::panelauto(d, "y", "t", fit_n, time_step=2^63,
                                     gaps="stop"), "Unequally")
})

test_that("A16 quarterly forecast times stay distinct near 2^51", {
  d <- data.frame(t=2^51 - (7:0) / 4, y=sin(1:8))
  f <- rpanelauto::panelauto_forecast(
    rpanelauto::panelauto(d, "y", "t", arima0, frequency=4), 3)
  expect_identical(anyDuplicated(f$time), 0L)
  d$t <- 2001 + (0:7) / 4
  f <- rpanelauto::panelauto_forecast(
    rpanelauto::panelauto(d, "y", "t", arima0, frequency=4), 2)
  expect_equal(f$time, c(2003, 2003.25))
})

test_that("A17 help calls 2^31 a conservative cutoff", {
  skip_if_not("rpanelauto" %in% rownames(utils::installed.packages()),
              "the Rd database needs the installed package")
  rd   <- tools::Rd_db("rpanelauto")[["panelauto.Rd"]]
  help <- gsub("[[:space:]]+", " ",
               paste(capture.output(tools::Rd2txt(rd)), collapse=" "))
  expect_true(grepl("conservative cutoff of the package", help, fixed=TRUE))
})
