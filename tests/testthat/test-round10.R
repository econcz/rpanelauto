# Regressions of the external release review, round 10 (A24, A25)

test_that("A24 a resolvable local displacement is rejected in a long timestamp series", {
  t <- as.POSIXct("2026-01-01",tz="UTC")+(0:9999)*.001
  t[5000] <- t[5000]+.0004
  d <- data.frame(t=t,y=seq_along(t))
  for(mode in c("stop","fill"))
    expect_error(rpanelauto::panelauto(d,"y","t",length,time_step=.001,gaps=mode),"spaced|between periods")
  expect_warning(rpanelauto::panelauto(d,"y","t",length,time_step=.001,gaps="warn"),"spaced")
})

test_that("A25 step inference preserves the gap count for a 1.0001 ms stream", {
  o <- as.POSIXct("2026-01-01",tz="UTC")
  d <- data.frame(t=o+c(0,(10000+0:7)*.0010001),y=1:9)
  series <- function(step=NULL) as.numeric(rpanelauto::panelauto(d,"y","t",identity,
                                 time_step=step,gaps="fill")$models[[1]]$model)
  ref <- series(.0010001)
  expect_equal(which(ref==2),10001L)
  # filling decimal times needs an explicit step (round 12)
  expect_error(series(), "needs 'time_step'")
})

test_that("A25 a long contiguous run with an explicit step fills correctly", {
  o <- as.POSIXct("2026-01-01",tz="UTC")
  d <- data.frame(t=o+c(0,(10000+0:1999)*.0010001),y=1:2001)
  x <- rpanelauto::panelauto(d,"y","t",identity,time_step=.0010001,
                             gaps="fill")$models[[1]]$model
  expect_equal(which(x==2),10001L)
  expect_length(x,12000L)
})
