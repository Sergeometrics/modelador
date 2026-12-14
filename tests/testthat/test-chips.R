test_that('chips encode the variable and the transformation', {
  chip <- modelador:::modelador_chip_id('price', 'log')
  expect_equal(chip, 'price::log')
  parsed <- modelador:::modelador_parse_chip(chip)
  expect_equal(parsed$var, 'price')
  expect_equal(parsed$transform, 'log')
  expect_equal(modelador:::modelador_chip_label(chip), 'log(price)')
  expect_equal(modelador:::modelador_chip_expr(chip), 'log(price)')
  expect_equal(modelador:::modelador_chip_expr('price::none'), 'price')
  expect_equal(modelador:::modelador_chip_expr('price::square'), 'I(price^2)')
})

test_that('the transformation catalogue is complete', {
  tr <- modelador_transform_catalogue()
  expect_true(all(c('id', 'display', 'expr') %in% names(tr)))
  expect_true('log' %in% tr$id)
  expect_true('none' %in% tr$id)
  expect_true(nrow(tr) >= 8)
})

test_that('chip validation catches impossible transformations', {
  df <- data.frame(
    price = c(1, 2, 3, 4),
    size = c('S', 'M', 'L', 'S'),
    stringsAsFactors = FALSE)
  expect_true(modelador:::modelador_validate_chip('price::none', df)$ok)
  expect_true(modelador:::modelador_validate_chip('price::log', df)$ok)
  expect_false(modelador:::modelador_validate_chip('size::log', df)$ok)
  expect_false(modelador:::modelador_validate_chip('missing::log', df)$ok)

  df2 <- data.frame(price = c(-1, 2, 3, 4))
  expect_false(modelador:::modelador_validate_chip('price::log', df2)$ok)
})
