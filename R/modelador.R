#' Launch the modelador application.
#'
#' A point and click interface for linear (lm), generalized linear (glm) and
#' multinomial models: drop variables into the response and predictor areas,
#' transform them, fit, optimize, compare and export the code.
#'
#' @param data Optional data frame to start with.
#' @param launch.browser Whether to open the application in a browser.
#' @param ... Not used, present for future extensions.
#'
#' @return A shiny app object (invisibly when run through runApp).
#' @examples
#' if (interactive()) {
#'   modelador::modelador()
#' }
#' @export
modelador <- function(data = NULL, launch.browser = TRUE, ...) {
  app <- modelador_app(data)
  if (launch.browser) {
    shiny::runApp(app, launch.browser = TRUE)
  } else {
    app
  }
}

#' Build the shiny application object.
#' @keywords internal
modelador_app <- function(data = NULL) {
  shiny::addResourcePath('modelador', modelador_www_dir())
  ui <- modelador_app_ui()
  server <- function(input, output, session) {
    rv <- shiny::reactiveValues(
      data = NULL,
      data_name = '',
      data_path = NULL,
      data_version = 0L,
      models = list(),
      load_request = NULL
    )
    if (!is.null(data)) {
      rv$data <- tibble::as_tibble(data)
      rv$data_name <- 'data'
      rv$data_version <- 1L
    }
    mod_data_server('data', rv)
    mod_lm_server('lm', rv)
    mod_glm_server('glm', rv)
    mod_auto_server('auto', rv)
    mod_compare_server('compare', rv)
    invisible(rv)
  }
  shiny::shinyApp(ui = ui, server = server)
}

#' Use modelador inside another shiny application.
#'
#' @param id Module id.
#' @param data Optional data frame to start with.
#'
#' @return A shiny UI definition.
#' @examples
#' if (interactive()) {
#'   shiny::shinyApp(
#'     ui = modelador::modelador_module('mod'),
#'     server = function(input, output, session) {
#'       modelador::modelador_module_server('mod')
#'     }
#'   )
#' }
#' @export
modelador_module <- function(id, data = NULL) {
  modelador_app_ui(paste0(id, '-'))
}

#' Server counterpart of [modelador_module()].
#'
#' @param id Module id.
#' @param data Optional data frame to start with.
#'
#' @return Called for its side effect.
#' @export
modelador_module_server <- function(id, data = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    modelador_app_server(input, output, session, prefix = paste0(id, '-'))
  })
}

#' Read a CSV or XLSX file into a tibble.
#'
#' @param path Path to the file.
#' @param sheet Sheet name or index (XLSX only).
#'
#' @return A tibble.
#' @examples
#' path <- system.file('extdata', 'demo_sales.csv', package = 'modelador')
#' if (nzchar(path)) head(modelador::modelador_read_file(path))
#' @export
modelador_read_file <- function(path, sheet = NULL) {
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c('csv', 'txt', 'tsv')) {
    df <- readr::read_csv(path, show_col_types = FALSE, progress = FALSE)
  } else if (ext %in% c('xlsx', 'xls')) {
    df <- readxl::read_excel(path, sheet = modelador_or(sheet, 1))
  } else {
    stop('Unsupported file type: .', ext, ' (use .csv or .xlsx).')
  }
  tibble::as_tibble(df)
}
