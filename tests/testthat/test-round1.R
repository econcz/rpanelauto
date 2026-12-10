# Regressions of the external release review, round 1 (A1-A6, B1)

test_that("B1 grouping keys retain tuple identity", {
  d <- data.frame(a=c("a.b","a"),b=c("c","b.c"),t=1:2,y=1:2)
  expect_length(panelauto(d,"y",c("a","b","t"),identity)$models,2)
})
test_that("A1 fill refuses dates mapping to the same month", {
  d <- data.frame(t=as.Date(c("2020-01-01","2020-01-15")),y=1:2)
  expect_error(suppressWarnings(
                 panelauto(d,"y","t",identity,frequency=12,gaps="fill")),
               "period|grid|duplicat|month")
})
test_that("A2 annual gap fill preserves the year grid", {
  d <- data.frame(t=c(2000,2002,2004),y=1:3)
  s <- panelauto(d,"y","t",identity,gaps="fill")$models[[1]]$model
  expect_equal(as.numeric(s),c(1,NA,2,NA,3))
  expect_equal(as.numeric(start(s)),c(2000,1))
})
test_that("A3 group names cannot corrupt order dispersion", {
  d <- data.frame(p=rep(c(10,20),each=12),t=rep(1:12,2),y=sin(1:24))
  x <- panelauto(d,"y",c("p","t"),function(s) stats::arima(s,order=c(0,0,0)))
  h <- panelauto_heterogeneity(x)
  expect_equal(h$mean[h$order=="p"],0)
  expect_equal(as.data.frame(x)$group_p, c(10, 20))
})
test_that("A4 1.0.0 positional estimator arguments keep their meaning", {
  d <- data.frame(t=1:2,y=1:2)
  x <- panelauto(d,"y","t",function(s,k) k,1,NULL,NULL,42)
  expect_equal(x$models[[1]]$model,42)
})
test_that("A5 empty forecast retains its documented columns", {
  d <- data.frame(t=1:2,y=1:2)
  x <- panelauto(d,"y","t",function(s) stop("bad"),on_error="skip")
  expect_named(panelauto_forecast(x),c("variable","step","time","mean","lower","upper"))
  g <- data.frame(country=c("A","A"),t=1:2,y=1:2)
  x <- panelauto(g,"y",c("country","t"),function(s) stop("bad"),on_error="skip")
  z <- panelauto_forecast(x)
  expect_named(z,c("variable","country","step","time","mean","lower","upper"))
  expect_type(z$mean, "double")
})
test_that("A6 a point-only predict method returns points with unknown intervals", {
  skip_if(requireNamespace("forecast", quietly=TRUE), "exercise predict-only fallback")
  local({
    method <- function(object, n.ahead, ...) rep(object$last,n.ahead)
    registerS3method("predict","round1_point",method,envir=asNamespace("stats"))
    d <- data.frame(t=1:3,y=1:3)
    x <- panelauto(d,"y","t",function(s) structure(list(last=tail(as.numeric(s),1)),
                                                  class="round1_point"))
    z <- panelauto_forecast(x,h=2)
    expect_equal(z$mean,c(3,3))
    expect_true(all(is.na(z$lower) & is.na(z$upper)))
  })
})
