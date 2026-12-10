# Regressions of the external release review, round 3 (B3)

test_that("B3 integer64 panel keys are matched exactly and sorted by value", {
  skip_if_not_installed("bit64")
  d <- data.frame(t=rep(1:2, 2), y=c(1, 2, 10, 20))
  d$g <- bit64::as.integer64(rep(c(-1, -2), each=2))
  x <- rpanelauto::panelauto(d,"y",c("g","t"),mean)
  expect_identical(length(x$models), 2L)
  expect_identical(as.character(as.data.frame(x)$g), c("-2", "-1"))
  d$g <- bit64::as.integer64(rep(c("9007199254740993", "9007199254740992"), each=2))
  x <- rpanelauto::panelauto(d,"y",c("g","t"),mean)
  expect_identical(as.character(as.data.frame(x)$g),
                   c("9007199254740992", "9007199254740993"))
})
