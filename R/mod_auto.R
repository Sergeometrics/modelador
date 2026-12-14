#' Tab 4: look at the saved models, modify them and optimise them automatically.
#' @keywords internal
mod_auto_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(5, bslib::card(
        bslib::card_header('Saved models'),
        bslib::card_body(
          htmltools::div(id = ns('registry'), class = 'modelador-zone modelador-registry'),
          htmltools::p(class = 'modelador-hint',
                       'Use Edit to load a model in the builder, Step to optimise it, or drag it into the area on the right.')
        )
      )),
      shiny::column(7, bslib::card(
        bslib::card_header('Automatic optimization (step)'),
        bslib::card_body(
          htmltools::div(id = ns('step_zone'), class = 'modelador-zone modelador-target'),
          shiny::fluidRow(
            shiny::column(5, shiny::selectInput(ns('criterion'), 'Criterion',
                                                choices = c('AIC', 'AICc', 'BIC'),
                                                selected = 'AIC')),
            shiny::column(5, shiny::selectInput(ns('direction'), 'Direction',
                                                choices = c('both (add and drop)' = 'both',
                                                            'forward only' = 'forward',
                                                            'backward only' = 'backward'),
                                                selected = 'both'))
          ),
          shiny::actionButton(ns('run_step'), 'Run step()', class = 'btn-primary'),
          shiny::uiOutput(ns('step_out'))
        )
      ))
    )
  )
}

#' @keywords internal
mod_auto_server <- function(id, rv) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    state <- shiny::reactiveValues(
      step_ids = character(),
      step_result = NULL,
      step_source = NULL,
      step_note = '',
      payload_hash = ''
    )

    # Data set a model was fitted with: models stay bound to their own data
    # version, so the optimiser never refits them on another data set.
    model_data <- function(rec) {
      key <- as.character(modelador_or(rec$data_version, ''))
      snap <- if (nzchar(key)) rv$data_snapshots[[key]] else NULL
      if (!is.null(snap)) {
        return(list(data = snap,
                    stale = !identical(key, as.character(rv$data_version))))
      }
      list(data = rv$data, stale = FALSE)
    }

    registry_items <- shiny::reactive({
      lapply(names(rv$models), function(nm) {
        rec <- rv$models[[nm]]
        list(
          id = nm,
          label = nm,
          kind = 'model',
          sublabel = paste0(rec$engine, ': ', rec$formula_text),
          actions = list(
            list(id = 'edit', label = 'Edit'),
            list(id = 'step', label = 'Step'),
            list(id = 'delete', label = 'Delete')
          )
        )
      })
    })

    step_items <- shiny::reactive({
      lapply(state$step_ids, function(nm) {
        rec <- rv$models[[nm]]
        list(id = nm, label = nm, kind = 'model',
             sublabel = if (is.null(rec)) '' else rec$formula_text)
      })
    })

    send_render <- function() {
      grp <- paste0('g_', id)
      payload <- list(
        ns = ns(''),
        zones = list(
          list(name = 'registry', dom_id = ns('registry'), group = grp, source = TRUE,
               items = registry_items()),
          list(name = 'step', dom_id = ns('step_zone'), group = grp, source = FALSE,
               items = step_items())
        ),
        transforms = list(),
        inputPrefix = id
      )
      hash <- paste(names(rv$models), paste(state$step_ids, collapse = ','), sep = '|')
      if (!identical(hash, state$payload_hash)) {
        state$payload_hash <- hash
        session$sendCustomMessage('modelador_render', payload)
      }
    }

    shiny::observeEvent(rv$models, send_render())
    shiny::observeEvent(state$step_ids, send_render())

    shiny::observeEvent(input$zones, {
      parsed <- tryCatch(jsonlite::fromJSON(input$zones, simplifyVector = TRUE),
                         error = function(e) NULL)
      if (is.null(parsed)) return()
      state$step_ids <- as.character(modelador_or(parsed[['step']], character()))
    })

    shiny::observeEvent(input$action, {
      payload <- tryCatch(jsonlite::fromJSON(input$action, simplifyVector = TRUE),
                          error = function(e) NULL)
      if (is.null(payload)) return()
      nm <- as.character(modelador_or(payload$id, ''))
      action <- as.character(modelador_or(payload$action, ''))
      if (!nzchar(nm) || !nm %in% names(rv$models)) return()
      rec <- rv$models[[nm]]
      if (identical(action, 'delete')) {
        rv$models[[nm]] <- NULL
        state$step_ids <- setdiff(state$step_ids, nm)
        shiny::showNotification(paste0('Deleted ', nm), type = 'message')
      } else if (identical(action, 'edit')) {
        target <- if (identical(rec$engine, 'multinom')) 'glm' else rec$engine
        rv$load_request <- list(
          target = target,
          predictors = rec$predictors,
          response = rec$response,
          family_id = rec$family_id,
          link_id = rec$link_id,
          name = rec$name
        )
        shiny::showNotification(paste0('Loading ', nm, ' in the builder.'), type = 'message')
      } else if (identical(action, 'step')) {
        state$step_ids <- unique(c(state$step_ids, nm))
      }
    })

    shiny::observeEvent(input$run_step, {
      if (!length(state$step_ids)) {
        shiny::showNotification('Drop a model in the optimization area first.', type = 'warning')
        return()
      }
      nm <- state$step_ids[1]
      rec <- rv$models[[nm]]
      md <- model_data(rec)
      res <- modelador_run_step(rec, md$data, criterion = input$criterion,
                                direction = input$direction)
      state$step_result <- res
      state$step_source <- nm
      state$step_note <- if (md$stale) {
        paste0('The data set currently loaded (', rv$data_name,
               ') is not the one this model was fitted on: the optimisation used ',
               'the data set the model was built with.')
      } else ''
    })

    shiny::observeEvent(input$save_step, {
      res <- state$step_result
      if (is.null(res) || !isTRUE(res$ok)) return()
      base <- state$step_source
      nm <- paste0(base, '_auto')
      k <- 1L
      while (nm %in% names(rv$models)) {
        k <- k + 1L
        nm <- paste0(base, '_auto_', k)
      }
      source_rec <- rv$models[[base]]
      md <- model_data(source_rec)
      metrics <- modelador_metrics(res$fit, source_rec$engine, md$data)
      rv$models[[nm]] <- list(
        name = nm,
        engine = source_rec$engine,
        family_id = source_rec$family_id,
        link_id = source_rec$link_id,
        response = source_rec$response,
        predictors = modelador_terms(stats::formula(res$fit)),
        formula_text = res$formula_text,
        fit = res$fit,
        metrics = metrics,
        data_version = source_rec$data_version,
        created = format(Sys.time())
      )
      shiny::showNotification(paste0('Optimized model saved: ', nm), type = 'message')
    })

    output$step_out <- shiny::renderUI({
      res <- state$step_result
      if (is.null(res)) {
        return(modelador_empty('Drop a model here and press Run step().'))
      }
      if (!isTRUE(res$ok)) return(modelador_alert(modelador_or(res$message, 'Failed.'), 'error'))
      htmltools::tagList(
        if (nzchar(state$step_note)) modelador_alert(state$step_note, 'warning') else NULL,
        htmltools::p(class = 'modelador-hint', res$message),
        modelador_table(res$trace, max_height = '300px'),
        htmltools::div(
          class = 'modelador-code',
          htmltools::tags$pre(htmltools::tags$code(res$formula_text))
        ),
        shiny::actionButton(ns('save_step'), 'Save the optimised model', class = 'btn-success')
      )
    })
  })
}
