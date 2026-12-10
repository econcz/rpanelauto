# Regressions of the external release review, round 14 (A35, A36)

test_that("A35 near-calendar decimal times at frequency 2 are not filled", {
  d <- data.frame(t=c(0, 2, 4) + 2^-22, y=1:3)
  expect_error(rpanelauto::panelauto(d,"y","t",identity,frequency=2,
                                     gaps="fill"), "needs 'time_step'")
  x <- rpanelauto::panelauto(d,"y","t",identity,frequency=2,time_step=2,
                             gaps="fill")$models[[1]]$model
  expect_equal(as.numeric(x), 1:3)
  # times on the calendar of the frequency still fill
  d <- data.frame(t=2001 + c(0, 1, 3)/12, y=1:3)
  x <- rpanelauto::panelauto(d,"y","t",identity,frequency=12,
                             gaps="fill")$models[[1]]$model
  expect_equal(as.numeric(x), c(1, 2, NA, 3))
  d <- data.frame(t=2001 + c(0, 1, 3)/10, y=1:3)
  x <- rpanelauto::panelauto(d,"y","t",identity,frequency=10,
                             gaps="fill")$models[[1]]$model
  expect_equal(as.numeric(x), c(1, 2, NA, 3))
})

test_that("A36 times between periods are not told to use fill", {
  d <- data.frame(t=c(0, 1, 2.25), y=1:3)
  w <- tryCatch(rpanelauto::panelauto(d,"y","t",length,time_step=1),
                warning=conditionMessage)
  expect_match(w, "between periods", fixed=TRUE)
  expect_false(grepl("fill", w))
  e <- tryCatch(rpanelauto::panelauto(d,"y","t",length,time_step=1,
                                      gaps="stop"), error=conditionMessage)
  expect_match(e, "between periods", fixed=TRUE)
  expect_false(grepl("fill", e))
  expect_error(rpanelauto::panelauto(d,"y","t",length,time_step=1,
                                     gaps="fill"), "between periods")
})
