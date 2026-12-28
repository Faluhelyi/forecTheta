test_that("exact constants have analytic forecasts on the original scale", {
  for (fn in list(stm, otm, dstm, dotm)) for (v in c(-3, 0, 0.1, 10)) {
    y <- ts(rep(v, 36), frequency=12, start=c(2020, 5))
    set.seed(2026)
    before <- .Random.seed
    f <- fn(y, h=2, level=c(95,80), lambda="auto")
    expect_true(f$constant)
    expect_equal(unname(coef(f)), c(v/2, .5, 2))
    expect_true(all(fitted(f)==v & residuals(f)==0))
    expect_true(all(c(f$mean, f$median, f$lower, f$upper)==v))
    expect_equal(start(f$mean), c(2023, 5))
    expect_equal(dim(f$lower), c(2,2))
    expect_true(all(f$variance==0))
    expect_true(all(is.na(c(f$tests, f$convergence, logLik(f), AIC(f), BIC(f)))))
    expect_identical(f$opt.method, "none")
    expect_output(print(summary(f)), "not identified")
    fc <- forecast::forecast(f, h=7, level=99)
    expect_equal(dim(fc$upper), c(7,1))
    expect_true(all(c(fc$mean, fc$lower, fc$upper, simulate(f, 7))==v))
    expect_identical(.Random.seed, before)
  }
})

test_that("diagnostics are optional while fitting and validation remain active", {
  for (fn in list(stm, otm, dstm, dotm)) {
    f <- fn(ts(c(2,4,1,3)), h=2, level=95)
    expect_true(all(is.na(f$tests)))
    expect_true(all(is.finite(c(f$mean, f$lower, f$upper))))
    expect_false(isTRUE(fn(ts(c(rep(10,23),10.000001)), level=NULL)$constant))
    expect_error(fn(ts(c(1,2,NA,4))), "finite")
  }
  expect_error(dotm(ts(1:2)), "Insufficient")
  expect_error(auto.theta(ts(c(2,4,1,3))), "finite")
  expect_error(dotm(ts(1:3)), "two one-step errors")
  expect_true(is.finite(dotm(ts(1:3), level=NULL)$mean[1]))
  expect_true(is.na(stm(ts(rep(3,12)), estimation=FALSE)$tests[2,1]))
  expect_true(is.na(stm(ts(rep(1:3,4)))$tests[1,1]))
  five <- stm(ts(c(1,4,2,3,7)))
  expect_true(is.na(five$tests[1,1]))
  expect_true(is.finite(five$tests[2,1]))
  expect_true(all(is.finite(dotm(ts(c(2,4,1,3,6,2)))$tests)))
})

test_that("constants respect transformations, bounds and fixed coefficients", {
  y <- ts(rep(10,24), frequency=12)
  expect_false(seasonal_test(y, "unit_root"))
  expect_false(seasonal_test(y))
  expect_true(is.null(dotm(y, lambda="auto")$lambda))
  expect_error(dotm(y, s_test="invalid"), "arg")
  expect_true(is.null(dotm(y, level=NULL)$lower))
  for (lambda in c(0,.5,1)) {
    f <- dotm(y, lambda=lambda, h=1, level=95)
    expect_equal(unname(coef(f)[1]), as.numeric(forecast::BoxCox(10,lambda))/2)
    expect_true(all(c(f$mean, f$lower, f$upper, simulate(f))==10))
  }
  expect_error(dotm(y*0, lambda=0), "Box-Cox")
  expect_error(dotm(y, par_ini=c(4,.4,3), upper=c(20,.45,5)), "Bounds")
  expect_error(stm(y, xreg=matrix(1,29)), "xreg")
  f <- stm(y,h=2,estimation=FALSE,par_ini=c(5,.4,3),xreg=matrix(c(rep(0,24),1,2)))
  expect_equal(as.numeric(f$mean), c(13,16))
  expect_equal(unname(coef(f)), c(5,.4,2,3))
  expect_equal(as.numeric(stheta(y*0,h=3)$mean), numeric(3))
  for (v in c(0, -1, 3)) {
    f <- dotm(ts(v),h=1)
    expect_equal(as.numeric(f$mean), v)
    expect_equal(summary(f)$sigma, 0)
  }
})

test_that("selection and bagging skip redundant work on constant data", {
  y <- ts(rep(0,36),frequency=12)
  set.seed(222)
  before <- .Random.seed
  a <- auto.theta(y, models="all", lambda="auto")
  expect_identical(a$selected, "constant")
  expect_equal(nrow(a$selection), 4)
  expect_false(any(a$selection$selected | a$selection$retried))
  expect_true(all(is.na(a$selection[,c("logLik","AIC","AICc","BIC")])))
  for (fn in list(bagged_stm,bagged_dstm,bagged_otm,bagged_dotm)) {
    b <- fn(y, h=3, num_bootstrap=20, lambda="auto", bs_method="log")
    expect_equal(b$num_bootstrap, 20)
    expect_equal(nrow(b$bootstrap), 1)
    expect_true(b$constant && all(b$variance==0))
    expect_equal(dim(b$upper), c(3,3))
    expect_true(all(c(b$mean,b$median,b$lower,b$upper,simulate(b,4))==0))
  }
  expect_identical(.Random.seed, before)
})

test_that("tidyverts retains constant keys and degenerate distributions", {
  skip_if_not_installed("fabletools","0.6.1")
  skip_if_not_installed("tsibble")
  skip_if_not_installed("distributional","0.5.0")
  d <- tsibble::as_tsibble(cbind(flat=AirPassengers*0+10, varying=AirPassengers))
  m <- fabletools::model(d, Auto=TD_auto_theta(value),
    Single=TD_dotm(value, lambda=0), Bag=TD_bagged_stm(value,num_bootstrap=3),
    .safely=FALSE)
  g <- generics::glance(m)
  expect_equal(g$selected[g$key=="flat" & g$.model=="Auto"], "constant")
  expect_true(all(is.na(g$AIC[g$key=="flat"])))
  fc <- fabletools::forecast(m,h=3)
  flat <- fc$key=="flat"
  expect_equal(sum(flat), 9)
  expect_true(all(fc$.mean[flat]==10))
  expect_true(all(unlist(quantile(fc$value[flat],.025))==10))
  expect_true(all(unlist(quantile(fc$value[flat],.975))==10))
  sim <- generics::generate(m,h=2,times=2)
  expect_true(all(sim$.sim[sim$key=="flat"]==10))
})
