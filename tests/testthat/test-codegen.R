test_that('R code is generated for every engine', {
  rec <- list(name = 'my model', engine = 'lm', formula_text = 'y ~ x1 + log(x2)',
              family_id = 'gaussian', link_id = 'identity')
  code <- modelador:::modelador_code(rec)
  expect_true(grepl('my_model <- lm(y ~ x1 + log(x2), data = data)', code, fixed = TRUE))

  rec2 <- list(name = 'g', engine = 'glm', formula_text = 'bin ~ x1',
               family_id = 'binomial', link_id = 'logit')
  expect_true(grepl('glm(bin ~ x1, family = binomial(link = "logit"), data = data)',
                   modelador:::modelador_code(rec2), fixed = TRUE))

  rec3 <- list(name = 'm', engine = 'multinom', formula_text = 'choice ~ x1',
               family_id = 'gaussian', link_id = 'identity')
  expect_true(grepl('nnet::multinom', modelador:::modelador_code(rec3), fixed = TRUE))
})
