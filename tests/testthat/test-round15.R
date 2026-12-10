# Regressions of the external release review, round 15 (A37)

test_that("A37 calendar times of year -1 fill, inferred or with time_step", {
  for (f in c(52, 365)) {
    d <- data.frame(t=-1 + c(f - 2, f - 1)/f, y=1:2)
    for (step in list(NULL, 1/f)) {
      x <- rpanelauto::panelauto(d,"y","t",identity,frequency=f,
                                 time_step=step,gaps="fill")$models[[1]]$model
      expect_equal(as.numeric(x), 1:2)
    }
  }
  # every week and day of the years -1 to 1 lies on its calendar
  for (f in c(4, 12, 52, 365)) {
    t <- rep(-1:1, each=f) + (0:(f - 1))/f
    expect_no_error(rpanelauto::panelauto(data.frame(t=t, y=seq_along(t)),
                                          "y","t",length,frequency=f,
                                          gaps="fill"))
  }
  # A35 still asks for time_step
  d <- data.frame(t=c(0, 2, 4) + 2^-22, y=1:3)
  expect_error(rpanelauto::panelauto(d,"y","t",identity,frequency=2,
                                     gaps="fill"), "needs 'time_step'")
})
