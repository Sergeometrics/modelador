#' Data tab: import a file, inspect the variables and plot the correlations.
#' @keywords internal
mod_data_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(4, bslib::card(
        bslib::card_header('Data set'),
        bslib::card_body(
          shiny::fileInput(ns('file'), 'Import a CSV or XLSX file',
                            accept = c('.csv', '.txt', '.tsv', '.xlsx', '.xls')),
          shiny::uiOutput(ns('sheet_ui')),
          shiny::actionButton(ns('demo'), 'Load the demo data set',
                              class = 'btn-outline-primary'),
          shiny::uiOutput(ns('meta'))
        )
      )),
      shiny::column(8, bslib::card(
        bslib::card_header('Variables'),
        bslib::card_body(shiny::uiOutput(ns('dictionary')))
      ))
    ),
    bslib::card(
      bslib::card_header('Preview'),
      bslib::card_body(shiny::uiOutput(ns('preview')))
    ),
    bslib::card(
      bslib::card_header('Pairwise correlations (ggpairs)'),
      bslib::card_body(
        shiny::uiOutput(ns('vars_ui')),
        shiny::plotOutput(ns('ggpairs'), height = '640px', fill = FALSE)
      )
    )
  )
}

#' @keywords internal
mod_data_server <- function(id, rv) {
  shiny::moduleServer(id, function(input, output, session) {
    state <- shiny::reactiveValues(sheets = character(), path = NULL, name = '')

    read_current <- function(sheet = NULL) {
      if (is.null(state$path)) return(NULL)
      tryCatch(
        modelador_read_file(state$path, sheet),
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = 'error')
          NULL
        }
      )
    }

    load_data <- function(df, name, path = NULL) {
      rv$data <- df
      rv$data_name <- name
      rv$data_path <- path
      rv$data_version <- rv$data_version + 1L
      rv$data_snapshots[[as.character(rv$data_version)]] <- df
    }

    shiny::observeEvent(input$file, {
      path <- input$file$datapath
      name <- input$file$name
      state$path <- path
      state$name <- name
      ext <- tolower(tools::file_ext(name))
      if (ext %in% c('xlsx', 'xls')) {
        sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) character())
        state$sheets <- sheets
        output$sheet_ui <- shiny::renderUI({
          if (!length(sheets)) return(NULL)
          shiny::selectInput(session, 'sheet', 'Sheet', choices = sheets, selected = sheets[1])
        })
        df <- read_current(sheets[1])
      } else {
        state$sheets <- character()
        output$sheet_ui <- shiny::renderUI(NULL)
        df <- read_current()
      }
      if (!is.null(df)) {
        load_data(df, name, path)
        shiny::showNotification(paste0('Loaded ', nrow(df), ' rows and ', ncol(df), ' variables.'),
                                type = 'message')
      }
    })

    shiny::observeEvent(input$sheet, {
      df <- read_current(input$sheet)
      if (!is.null(df)) load_data(df, state$name, state$path)
    })

    shiny::observeEvent(input$demo, {
      path <- system.file('extdata', 'demo_sales.csv', package = 'modelador')
      if (!nzchar(path) && file.exists('inst/extdata/demo_sales.csv')) {
        path <- 'inst/extdata/demo_sales.csv'
      }
      df <- tryCatch(modelador_read_file(path), error = function(e) NULL)
      if (!is.null(df)) {
        state$path <- path
        state$name <- 'demo_sales.csv'
        load_data(df, 'demo_sales.csv', path)
      }
    })

    output$meta <- shiny::renderUI({
      d <- rv$data
      if (is.null(d)) {
        return(modelador_empty('No data loaded yet.'))
      }
      miss <- sum(vapply(d, function(x) sum(is.na(x)), integer(1)))
      htmltools::tagList(
        htmltools::div(class = 'modelador-meta-row', htmltools::tags$b(rv$data_name)),
        htmltools::div(class = 'modelador-meta-row',
                       paste0(nrow(d), ' rows - ', ncol(d), ' variables - ', miss, ' missing values'))
      )
    })

    output$dictionary <- shiny::renderUI({
      d <- rv$data
      if (is.null(d)) return(modelador_empty('Import a file to see the variables.'))
      modelador_table(modelador_dictionary(d))
    })

    output$preview <- shiny::renderUI({
      d <- rv$data
      if (is.null(d)) return(modelador_empty('Import a file to see the data.'))
      n_row <- min(50, nrow(d))
      n_col <- min(12, ncol(d))
      htmltools::tagList(
        htmltools::p(class = 'modelador-hint',
                     paste0('First ', n_row, ' rows and ', n_col, ' columns of ',
                            nrow(d), ' x ', ncol(d), '.')),
        modelador_table(d[seq_len(n_row), seq_len(n_col), drop = FALSE],
                      max_height = '320px')
      )
    })

    output$vars_ui <- shiny::renderUI({
      d <- rv$data
      if (is.null(d)) return(NULL)
      nums <- names(d)[vapply(d, is.numeric, logical(1))]
      if (!length(nums)) return(modelador_empty('No numeric variable to plot.'))
      shiny::checkboxGroupInput(
        session$ns('gg_vars'), 'Variables shown in the plot',
        choices = nums, selected = utils::head(nums, 8))
    })

    output$ggpairs <- shiny::renderPlot({
      d <- rv$data
      vars <- input$gg_vars
      if (is.null(d) || !length(vars)) {
        graphics::plot.new()
        graphics::text(0.5, 0.5, 'Select at least one variable')
        return(invisible(NULL))
      }
      res <- modelador_pairwise_plot(d, vars)
      if (identical(res$kind, 'ggpairs')) {
        drawn <- tryCatch({
          print(res$plot)
          TRUE
        }, error = function(e) FALSE)
        if (!drawn) print(modelador_pairwise_ggplot(res$data, vars))
      } else {
        print(res$plot)
      }
    }, res = 120)
  })
}
