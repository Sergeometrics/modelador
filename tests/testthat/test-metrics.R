test_that('metrics are extracted for lm and glm', {
  d <- data.frame(
    y = c(1.2, 2.4, 3.1, 4.8, 5.2, 6.4, 7.1, 8.3, 9.0, 10.2),
    x1 = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10),
    stringsAsFactors = FALSE)
  fit <- stats::lm(y ~ x1, data = d)
  m <- modelador:::modelador_metrics(fit, 'lm')
  expect_true(m$r2 > 0.9)
  expect_true(is.finite(m$aic))
  expect_true(is.finite(m$f_p))
  expect_true(m$n == 10)

  set.seed(7)
  d$bin <- factor(rbinom(10, 1, 0.45))
  gfit <- stats::glm(bin ~ x1, data = d, family = stats::binomial())
  gm <- modelador:::modelador_metrics(gfit, 'glm')
  expect_true(is.finite(gm$aic))
  expect_true(is.finite(gm$r2_mcfadden))
  expect_true(gm$deviance >= 0)

  perfect <- stats::glm(bin ~ x1, data = data.frame(
    x1 = 1:10, bin = factor(c(0, 0, 0, 0, 0, 1, 1, 1, 1, 1))),
    family = stats::binomial())
  pm <- modelador:::modelador_metrics(perfect, 'glm')
  expect_true(is.numeric(pm$r2_mcfadden))
})

test_that('coefficients are returned in a tidy table', {
  set.seed(3)
  d <- data.frame(y = c(1.1, 1.9, 3.4, 3.9, 5.2, 6.1),
                  x1 = c(1, 2, 3, 4, 5, 6))
  fit <- stats::lm(y ~ x1, data = d)
  cf <- modelador:::modelador_coefs(fit, 'lm')
  expect_true('Estimate' %in% names(cf))
  expect_true('p-value' %in% names(cf))
  expect_equal(nrow(cf), 2)
})

test_that('the comparison rows keep the same labels across engines', {
  set.seed(4)
  d <- data.frame(y = c(1.1, 1.9, 3.4, 3.9, 5.2, 6.1),
                  x1 = c(1, 2, 3, 4, 5, 6))
  fit <- stats::lm(y ~ x1, data = d)
  rows <- modelador:::modelador_metric_rows(modelador:::modelador_metrics(fit, 'lm'))
  expect_true('AIC' %in% rows$Metric)
  expect_true('R2' %in% rows$Metric)
})


test_that('multinomial models are checked, measured and tabulated', {
  set.seed(11)
  d <- data.frame(
    y = factor(rep(c('a', 'b', 'c'), length.out = 30)),
    x1 = rnorm(30),
    x2 = rnorm(30),
    stringsAsFactors = FALSE)
  chr <- data.frame(y = as.character(d$y), x1 = d$x1, x2 = d$x2,
                   stringsAsFactors = FALSE)
  pred <- c(modelador:::modelador_chip_id('x1', 'none'))

  # a character response has to be turned into a factor first
  chk <- modelador:::modelador_check_model(
    'multinom', 'gaussian', chr, modelador:::modelador_chip_id('y', 'none'), pred)
  expect_false(chk$ok)
  chk2 <- modelador:::modelador_check_model(
    'multinom', 'gaussian', chr, modelador:::modelador_chip_id('y', 'factor'), pred)
  expect_true(chk2$ok)

  res <- modelador:::modelador_fit('multinom', y ~ x1, d)
  expect_true(res$ok)
  m <- modelador:::modelador_metrics(res$fit, 'multinom', d)
  expect_equal(m$n, 30)
  expect_true(m$accuracy >= 0 && m$accuracy <= 1)
  expect_false(is.na(m$r2_mcfadden))

  cf <- modelador:::modelador_coefs(res$fit, 'multinom')
  expect_true(all(c('Level', 'Term', 'Estimate') %in% names(cf)))
  expect_equal(nrow(cf), 4)
})
