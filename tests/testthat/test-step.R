test_that('step optimization adds useful variables', {
  set.seed(1)
  n <- 80
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  y <- 1 + 2 * x1 + 1.5 * x2 + rnorm(n, sd = 0.5)
  d <- data.frame(y = y, x1 = x1, x2 = x2)
  fit <- stats::lm(y ~ x1, data = d)
  rec <- list(name = 'm', engine = 'lm', family_id = 'gaussian', link_id = 'identity',
              response = 'y::none', predictors = 'x1::none',
              formula_text = 'y ~ x1', fit = fit)
  res <- modelador:::modelador_run_step(rec, d, criterion = 'AIC', direction = 'both')
  expect_true(res$ok)
  expect_true(nrow(res$trace) >= 1)
  expect_match(res$formula_text, 'x2')
})

test_that('the step reports when the model cannot be refitted on the data', {
  d <- data.frame(y = c(1, 2, 3, 4, 5, 6), x1 = c(1, 2, 3, 4, 5, 6))
  fit <- stats::lm(y ~ x1, data = d)
  rec <- list(name = 'm', engine = 'lm', family_id = 'gaussian', link_id = 'identity',
              response = 'y::none', predictors = 'x1::none',
              formula_text = 'y ~ x1', fit = fit)
  other <- data.frame(y = c(1, 2, 3, 4, 5, 6), z = c(1, 2, 3, 4, 5, 6))
  res <- modelador:::modelador_run_step(rec, other, criterion = 'AIC', direction = 'both')
  expect_true(res$ok)
  expect_match(res$message, 'could not be refitted')
})

test_that('the criterion is computed for AIC, BIC and AICc', {
  d <- data.frame(y = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10),
                  x = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10))
  fit <- stats::lm(y ~ x, data = d)
  aic <- modelador:::modelador_criterion(fit, 'AIC')
  bic <- modelador:::modelador_criterion(fit, 'BIC')
  aicc <- modelador:::modelador_criterion(fit, 'AICc')
  expect_true(aic < bic)
  expect_true(aicc >= aic)
})
