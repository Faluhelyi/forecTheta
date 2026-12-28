test_that("STL requires an observation beyond two cycles only when applied", {
  y <- window(AirPassengers, end=c(1950,12))
  for (fn in list(stm, otm, dstm, dotm, stheta, auto.theta)) {
    expect_error(fn(y, s_type="stl", s_test=TRUE), "STL.*25 observations")
  }
  expect_error(bagged_dotm(y, num_bootstrap=3, s_type="stl", s_test=TRUE),
               "STL.*25 observations")
  for (type in c("additive", "multiplicative")) {
    f <- dotm(y, s_type=type, s_test=TRUE, level=NULL)
    expect_identical(f$s_type, type)
    expect_true(all(is.finite(f$mean)))
  }
  expect_equal(dotm(y, s_type="stl", s_test=FALSE, level=NULL)$mean,
               dotm(y, s_test=FALSE, level=NULL)$mean)
  expect_true(dotm(y*0, s_type="stl", s_test=TRUE)$constant)
  short <- window(y, end=c(1950,11))
  expect_error(dotm(short, s_type="stl", s_test=TRUE), "two complete cycles")
  expect_true(all(is.finite(dotm(short, s_type="stl", level=NULL)$mean)))
})

test_that("the STL minimum follows the frequency", {
  for (m in c(4,12)) {
    x <- ts(as.numeric(AirPassengers)[seq_len(2*m+1)], frequency=m)
    y <- window(x, end=time(x)[2*m])
    expect_error(stm(y, s_type="stl", s_test=TRUE), paste(2*m+1,"observations"))
    f <- stm(x, s_type="stl", s_test=TRUE, level=NULL)
    expect_equal(f$s_type, "stl")
    expect_true(all(is.finite(f$mean)))
    expect_length(f$states[[1]]$season, m)
  }
})
