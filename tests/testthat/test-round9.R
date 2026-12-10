# Regressions of the external release review, round 9 (A21, A22, A23)

test_that("A21 a 10,000-point accumulated regular grid survives strict checking", {
  for(step in c(.01,.1,1/3)){
    d <- data.frame(t=cumsum(rep(step,10000)),y=seq_len(10000))
    x <- rpanelauto::panelauto(d,"y","t",length,time_step=step,gaps="stop")
    expect_equal(x$models[[1]]$model,10000L)
  }
})

test_that("A22 fill places a resumed millisecond stream at its observed period", {
  origin <- as.POSIXct("2026-01-01",tz="UTC")
  d <- data.frame(t=origin+c(0,10+(0:7)*.001),y=1:9)
  get_series <- function(step=NULL) as.numeric(rpanelauto::panelauto(
    d,"y","t",identity,time_step=step,gaps="fill")$models[[1]]$model)
  ref <- get_series(.001)
  expect_equal(length(ref),10008L)
  expect_equal(which(ref==2),10001L)
  # filling decimal times needs an explicit step (round 12)
  expect_error(get_series(), "needs 'time_step'")
})

test_that("A23 integer divisibility survives rounding of period times step", {
  skip_if_not_installed("bit64")
  step <- 3002399751580331
  d <- data.frame(t=c(0,step,2*step,2^53),y=1:4)
  for(mode in c("stop","fill"))
    expect_error(rpanelauto::panelauto(d,"y","t",identity,time_step=step,gaps=mode),"spaced|between periods")
})
