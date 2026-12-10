# Regressions of the external release review, round 4 (A8)

test_that("A8 integer64 times beyond 2^53 keep their spacing", {
  skip_if_not_installed("bit64")
  d <- data.frame(y=c(1, 2, 4))
  d$t <- bit64::as.integer64(c("9007199254740992", "9007199254740993",
                               "9007199254740994"))
  for (g in c("stop", "fill")) {
    x <- rpanelauto::panelauto(d, "y", "t", function(s) length(s),
                               time_step=1, gaps=g)
    expect_identical(x$models[[1]]$model, 3L)
  }
  d$t[3] <- bit64::as.integer64("9007199254740995")
  expect_error(rpanelauto::panelauto(d, "y", "t", length, time_step=1,
                                     gaps="stop"))
})
