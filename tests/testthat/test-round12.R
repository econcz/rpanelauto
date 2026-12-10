# Regressions of the external release review, round 12 (A29, A30, A31, A32)
# From round 12, gaps = "fill" on decimal times needs an explicit time_step:
# the inferred-step cases (A29, A31, A32) now expect that error, and the
# correct fill with the explicit step.

test_that("A29 a gap of 23,333 periods fills with an explicit step", {
  o <- as.POSIXct("2026-01-01",tz="UTC")
  d <- data.frame(t=o+c(0,(23333+0:7)*.0010001),y=1:9)
  expect_error(rpanelauto::panelauto(d,"y","t",identity,gaps="fill"),
               "needs 'time_step'")
  x <- rpanelauto::panelauto(d,"y","t",identity,time_step=.0010001,
                             gaps="fill")$models[[1]]$model
  expect_equal(which(x==2),23334L)
})

test_that("A30 a displacement several timestamp ULPs wide is rejected", {
  o <- as.POSIXct("2026-01-01",tz="UTC")
  step <- 2^-16
  d <- data.frame(t=o+0:31*step,y=1:32)
  expect_identical(rpanelauto::panelauto(d,"y","t",length,time_step=step,
                                         gaps="stop")$models[[1]]$model, 32L)
  d$t[16] <- d$t[16]+2^-20
  for(mode in c("stop","fill"))
    expect_error(rpanelauto::panelauto(d,"y","t",length,time_step=step,gaps=mode),"spaced|between periods")
})

test_that("A31 a 17 Hz stream after a one-hour interruption fills with time_step", {
  o <- as.POSIXct("2026-01-01",tz="UTC")
  d <- data.frame(t=o+c(0,(61200+0:99)/17),y=1:101)
  get <- function(step=NULL) as.numeric(rpanelauto::panelauto(d,"y","t",identity,time_step=step,gaps="fill")$models[[1]]$model)
  ref <- get(1/17)
  expect_equal(which(ref==2),61201L)
  expect_error(get(), "needs 'time_step'")
})

test_that("A32 identical timestamps of two cadences do not determine a fill count", {
  o <- as.POSIXct("2026-01-01",tz="UTC")
  t <- o+c(0,(59999+0:1)*.00100001)
  alternative <- o+c(0,(59987+0:1)*.0010002100424955965)
  expect_identical(as.numeric(t),as.numeric(alternative))
  d <- data.frame(t=t,y=1:3)
  expect_error(rpanelauto::panelauto(d,"y","t",length,gaps="fill"),"cannot be inferred")
})

test_that("whole-number times still infer their step for filling", {
  d <- data.frame(t=c(1, 2, 3, 6, 7), y=1:5)
  x <- rpanelauto::panelauto(d,"y","t",identity,frequency=4,
                             gaps="fill")$models[[1]]$model
  expect_equal(as.numeric(x), c(1, 2, 3, NA, NA, 4, 5))
  o <- as.POSIXct("2026-01-01",tz="UTC")
  d <- data.frame(t=o+c(0, 1, 2, 5), y=1:4)
  x <- rpanelauto::panelauto(d,"y","t",identity,gaps="fill")$models[[1]]$model
  expect_equal(as.numeric(x), c(1, 2, 3, NA, NA, 4))
})
