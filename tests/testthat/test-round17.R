# Regressions of the external release review, round 17 (A39)

test_that("A39 a displacement of 1/128 period is flagged at any scale", {
  for (s in c(2^-50, 2^-30, 1e-12, 1, 2^20)) {
    d <- data.frame(t=c(0, 1 + 1/128, 2, 3) * s, y=1:4)
    expect_error(rpanelauto::panelauto(d,"y","t",length,time_step=s,
                                       gaps="stop"), "spaced")
    expect_error(rpanelauto::panelauto(d,"y","t",length,time_step=s,
                                       gaps="fill"), "between periods")
    expect_warning(rpanelauto::panelauto(d,"y","t",length,time_step=s),
                   "spaced")
  }
  # weeks and days of year -1, in years at a calendar frequency, still fill
  for (f in c(52, 365)) {
    d <- data.frame(t=-1 + c(f - 2, f - 1)/f, y=1:2)
    x <- rpanelauto::panelauto(d,"y","t",identity,frequency=f,time_step=1/f,
                               gaps="fill")$models[[1]]$model
    expect_equal(as.numeric(x), 1:2)
  }
})
