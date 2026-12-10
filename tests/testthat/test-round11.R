# Regressions of the external release review, round 11 (A26, A27, A28)

test_that("A26 a resolvable 10 microsecond POSIXct grid passes strict validation", {
  o <- as.POSIXct("2026-01-01",tz="UTC")
  d <- data.frame(t=o+(0:999)*1e-5,y=1:1000)
  expect_length(unique(d$t),1000L)
  for(step in list(1e-5,NULL)) for(mode in c("stop","fill","warn")){
    # filling decimal times needs an explicit step (round 12)
    if (is.null(step) && mode == "fill") next
    expect_no_warning(x <- rpanelauto::panelauto(d,"y","t",length,time_step=step,gaps=mode))
    expect_equal(x$models[[1]]$model,1000L)
  }
})

test_that("A27 one-hour interruption on a three-Hz grid retains the observations", {
  o <- as.POSIXct("2026-01-01",tz="UTC")
  d <- data.frame(t=o+c(0,(10800+0:7)/3),y=1:9)
  get <- function(step=NULL) as.numeric(rpanelauto::panelauto(d,"y","t",identity,
                                      time_step=step,gaps="fill")$models[[1]]$model)
  ref <- get(1/3)
  expect_equal(which(ref==2),10801L)
  # filling decimal times needs an explicit step (round 12)
  expect_error(get(), "needs 'time_step'")
})

test_that("A28 ambiguous timestamp resolutions do not silently determine fill count", {
  o <- as.POSIXct("2026-01-01",tz="UTC")
  t <- o+c(0,(9999+0:1)*.0010001)
  expect_equal(as.numeric(t)-as.numeric(o+c(0,10000:10001*.001)),rep(0,3),tolerance=0)
  d <- data.frame(t=t,y=1:3)
  expect_error(rpanelauto::panelauto(d,"y","t",identity,gaps="fill"),
               "cannot be inferred")
})
