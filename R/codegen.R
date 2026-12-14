#' R code for a saved model record.
#' @keywords internal
modelador_code <- function(rec) {
  fml <- rec$formula_text
  safe <- gsub('[^A-Za-z0-9._]', '_', rec$name)
  if (!grepl('^[A-Za-z.]', safe)) safe <- paste0('model_', safe)
  switch(rec$engine,
    lm = paste0(safe, ' <- lm(', fml, ', data = data)'),
    glm = paste0(safe, ' <- glm(', fml, ', family = ', rec$family_id,
                 '(link = "', rec$link_id, '"), data = data)'),
    multinom = paste0(safe, ' <- nnet::multinom(', fml, ', data = data, trace = FALSE)'),
    paste0(safe, ' <- lm(', fml, ', data = data)'))
}

#' Import snippet matching the source of the data.
#' @keywords internal
modelador_import_code <- function(rv) {
  if (is.null(rv$data_path)) return('# (load your data frame as "data")')
  ext <- tolower(tools::file_ext(rv$data_path))
  if (ext %in% c('csv', 'txt', 'tsv')) {
    paste0('data <- readr::read_csv("', rv$data_path, '")')
  } else if (ext %in% c('xlsx', 'xls')) {
    paste0('data <- readxl::read_excel("', rv$data_path, '")')
  } else {
    paste0('data <- read.csv("', rv$data_path, '")')
  }
}

#' Complete R script for every saved model.
#' @keywords internal
modelador_export_script <- function(rv) {
  if (!length(rv$models)) return('# No models saved yet.')
  header <- c('## Generated with modelador', '##', modelador_import_code(rv), '')
  body <- unlist(lapply(rv$models, function(rec) {
    c(paste0('# ', rec$name), modelador_code(rec))
  }), use.names = FALSE)
  c(header, body)
}
