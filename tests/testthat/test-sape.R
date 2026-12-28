test_that("exact zeros count towards both symmetric percentage summaries", {
  obs <- c(0,2)
  pred <- c(0,1)
  expect_equal(as.numeric(errorMetric(obs,pred,"sAPE","N")), c(0,200/3))
  expect_equal(errorMetric(obs,pred), 100/3)
  expect_equal(errorMetric(c(0,0,2),c(0,0,1),"sAPE","Md"), 0)
  expect_equal(errorMetric(ts(rep(0,6)),ts(rep(0,6))), 0)
  expect_equal(as.numeric(errorMetric(c(-2,0,0),c(0,-1,0),"sAPE","N")),
               c(200,200,0))
})

test_that("sAPE preserves dimensions, missing values and other metrics", {
  x <- matrix(c(0,NA,0,2,NaN,1), nrow=2)
  y <- matrix(c(0,0,NA,1,0,1), nrow=2)
  e <- errorMetric(x,y,"sAPE","N")
  expect_equal(e, matrix(c(0,NA,NA,200/3,NaN,0),nrow=2))
  expect_equal(errorMetric(x,y), 200/9)
  expect_equal(errorMetric(x,y,"sAPE","Md"), 0)
  expect_true(is.nan(errorMetric(0,0,"APE","N")[1]))
  expect_equal(errorMetric(c(0,2),c(0,1),"AE"), .5)
  expect_equal(errorMetric(c(0,2),c(0,1),"SE"), .5)
})

test_that("zero pairs contribute zero loss at fixed and rolling origins", {
  y <- ts(rep(0,8))
  expect_equal(fixOrig(y,n1=5),0)
  expect_equal(rolOrig(y,n1=5),0)
  expect_equal(groe(ts(c(rep(0,7),1)), stm, n1=5, H=3, p=1),200)
})
