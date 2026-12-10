# Regressions of the external release review, round 13 (A33, A34)

test_that("A33 near-whole decimal times are not filled as whole years", {
  d <- data.frame(t=c(0, 2, 4) + 2^-30, y=1:3)
  expect_error(rpanelauto::panelauto(d,"y","t",identity,gaps="fill"),
               "needs 'time_step'")
  x <- rpanelauto::panelauto(d,"y","t",identity,time_step=2,
                             gaps="fill")$models[[1]]$model
  expect_equal(as.numeric(x), 1:3)
})

test_that("A34 the spacing message names time_step for decimal times", {
  d <- data.frame(t=c(.1, .2, .4), y=1:3)
  expect_warning(rpanelauto::panelauto(d,"y","t",length),
                 "gaps = \"fill\" with 'time_step'", fixed=TRUE)
  expect_error(rpanelauto::panelauto(d,"y","t",length,gaps="stop"),
               "gaps = \"fill\" with 'time_step'", fixed=TRUE)
  x <- rpanelauto::panelauto(d,"y","t",identity,time_step=.1,
                             gaps="fill")$models[[1]]$model
  expect_equal(as.numeric(x), c(1, 2, NA, 3))
  d <- data.frame(t=c(1, 2, 4), y=1:3)
  expect_warning(rpanelauto::panelauto(d,"y","t",length),
                 "gaps = \"fill\" to insert", fixed=TRUE)
})
