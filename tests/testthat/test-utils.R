test_that('the dictionary describes every variable', {
  d <- data.frame(a = c(1, 2, NA), b = c('x', 'y', 'z'), stringsAsFactors = FALSE)
  dict <- modelador:::modelador_dictionary(d)
  expect_equal(nrow(dict), 2)
  expect_equal(dict$Type, c('numeric', 'character'))
  expect_equal(dict$Missing[1], 1)
})

test_that('the HTML helpers build valid markup', {
  expect_true(inherits(modelador:::modelador_table(data.frame(a = 1)), 'shiny.tag'))
  expect_true(inherits(modelador:::modelador_metric_card('R2', '0.9'), 'shiny.tag'))
  expect_true(inherits(modelador:::modelador_code_block('lm(y ~ x)'), 'shiny.tag'))
  expect_equal(modelador:::modelador_fmt(NA), 'NA')
  expect_equal(modelador:::modelador_fmt(NULL), '--')
})

test_that('the demo files can be read back', {
  path <- system.file('extdata', 'demo_sales.csv', package = 'modelador')
  skip_if(!nzchar(path))
  df <- modelador_read_file(path)
  expect_true(nrow(df) > 10)
  expect_true('sales' %in% names(df))
})
