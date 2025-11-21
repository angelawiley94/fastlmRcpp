test_that("fastlm matches lm", {
  set.seed(123)
  n  <- 200
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  y  <- 1 + 2 * x1 - 3 * x2 + rnorm(n, sd = 1)
  dat <- data.frame(y, x1, x2)
  
  f1 <- fastlm(y ~ x1 + x2, data = dat)
  f2 <- lm(y ~ x1 + x2, data = dat)
  
  # Compare coefficients numerically, ignore names
  expect_true(
    isTRUE(
      all.equal(
        unname(f1$coefficients),
        unname(coef(f2)),
        tolerance = 1e-6
      )
    )
  )
})

test_that("predict.fastlm works on new data", {
  set.seed(123)
  sim <- simulate_lm(n = 100, beta = c(1, 2, -3), sigma = 1)
  
  fit_fast <- fastlm(y ~ x1 + x2, data = sim$data)
  fit_lm   <- lm(y ~ x1 + x2, data = sim$data)
  
  newdat <- data.frame(
    x1 = rnorm(5),
    x2 = rnorm(5)
  )
  
  p_fast <- predict(fit_fast, newdata = newdat)
  p_lm   <- predict(fit_lm,   newdata = newdat)
  
  expect_true(
    isTRUE(
      all.equal(
        unname(p_fast),
        unname(p_lm),
        tolerance = 1e-6
      )
    )
  )
})