# Regressions of the external release review, round 16 (A38)

test_that("A38 a quarter-period displacement is flagged at any scale", {
  for (s in c(2^-50, 2^-30, 1e-12, 1, 2^20)) {
    d <- data.frame(t=c(0, 1.25, 2, 3) * s, y=1:4)
    expect_error(rpanelauto::panelauto(d,"y","t",length,time_step=s,
                                       gaps="stop"), "spaced")
    expect_error(rpanelauto::panelauto(d,"y","t",length,time_step=s,
                                       gaps="fill"), "between periods")
    expect_warning(rpanelauto::panelauto(d,"y","t",length,time_step=s),
                   "spaced")
    d <- data.frame(t=c(0, 1, 2, 3) * s, y=1:4)
    expect_no_warning(x <- rpanelauto::panelauto(d,"y","t",length,
                                                 time_step=s,gaps="fill"))
    expect_equal(x$models[[1]]$model, 4L)
  }
  # A37 still fills with an explicit step
  d <- data.frame(t=-1 + c(50, 51)/52, y=1:2)
  x <- rpanelauto::panelauto(d,"y","t",identity,frequency=52,time_step=1/52,
                             gaps="fill")$models[[1]]$model
  expect_equal(as.numeric(x), 1:2)
})
