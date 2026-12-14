demo <- function() {
  data.frame(
    y = c(1.2, 2.4, 3.1, 4.8, 5.2, 6.4, 7.1, 8.3, 9.0, 10.2),
    x1 = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10),
    x2 = c(2.1, 1.9, 3.4, 3.1, 5.2, 5.9, 6.8, 8.2, 8.9, 10.1),
    g = factor(c('a', 'a', 'b', 'b', 'a', 'b', 'a', 'b', 'a', 'b')),
    count = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 11),
    stringsAsFactors = FALSE)
}

test_that('formulas are built from the chips', {
  fml <- modelador:::modelador_formula('y::none', c('x1::none', 'x2::log'))
  expect_equal(deparse(fml), 'y ~ x1 + log(x2)')
  expect_null(modelador:::modelador_formula('y::none', character()))
})

test_that('models are fitted and errors are captured', {
  d <- demo()
  res <- modelador:::modelador_fit('lm', y ~ x1 + x2, d)
  expect_true(res$ok)
  expect_s3_class(res$fit, 'lm')

  bad <- modelador:::modelador_fit('lm', y ~ nothere, d)
  expect_false(bad$ok)
  expect_true(nzchar(bad$error))
})

test_that('glm and multinomial models are fitted', {
  d <- demo()
  d$bin <- factor(c(0, 0, 1, 1, 0, 1, 0, 1, 0, 1))
  res <- modelador:::modelador_fit('glm', bin ~ x1, d, 'binomial', 'logit')
  expect_true(res$ok)
  expect_s3_class(res$fit, 'glm')

  d$multi <- factor(c('a', 'a', 'b', 'b', 'c', 'c', 'a', 'b', 'c', 'a'))
  res2 <- modelador:::modelador_fit('multinom', multi ~ x1, d)
  expect_true(res2$ok)
})

test_that('model checks report the expected problems', {
  d <- demo()
  chk <- modelador:::modelador_check_model('lm', 'gaussian', d, 'y::none', 'x1::none')
  expect_true(chk$ok)
  chk2 <- modelador:::modelador_check_model('lm', 'gaussian', d, 'g::none', 'x1::none')
  expect_false(chk2$ok)
  chk3 <- modelador:::modelador_check_model('lm', 'gaussian', d, 'y::none', character())
  expect_false(chk3$ok)
})
