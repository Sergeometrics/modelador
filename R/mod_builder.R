#' Shared model builder used by the linear, GLM and modify panels.
#' @keywords internal
modelador_builder_ui <- function(id, engine = 'lm') {
  ns <- shiny::NS(id)
  extra <- NULL
  if (identical(engine, 'glm')) {
    fam <- modelador_families()
    fam_choices <- stats::setNames(
      vapply(fam, function(f) f$id, character(1)),
      vapply(fam, function(f) f$label, character(1)))
    extra <- shiny::fluidRow(
      shiny::column(4, shiny::selectInput(ns('family'), 'Family', choices = fam_choices,
                                         selected = 'gaussian')),
      shiny::column(4, shiny::selectInput(ns('link'), 'Link',
                                         choices = c('identity' = 'identity'))),
      shiny::column(4, shiny::checkboxInput(ns('multinom'),
                                            'Multinomial model (nnet::multinom)'))
    )
  }
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(4, bslib::card(
        bslib::card_header('Variables'),
        bslib::card_body(
          shiny::textInput(ns('filter'), 'Filter', placeholder = 'Type to filter...'),
          shiny::uiOutput(ns('add_predictor_ui')),
          shiny::uiOutput(ns('add_response_ui')),
          htmltools::div(id = ns('palette'), class = 'modelador-zone modelador-palette'),
          htmltools::p(class = 'modelador-hint',
                       'Drag a variable into the areas on the right, or right click it to transform it.')
        )
      )),
      shiny::column(8, bslib::card(
        bslib::card_header('Model builder'),
        bslib::card_body(
          extra,
          htmltools::div(class = 'modelador-zones',
            htmltools::div(class = 'modelador-zone-col',
              htmltools::tags$h4('Predictors (X)'),
              htmltools::div(id = ns('zone_predictors'), class = 'modelador-zone modelador-target')),
            htmltools::div(class = 'modelador-zone-col',
              htmltools::tags$h4('Response (Y)'),
              htmltools::div(id = ns('zone_response'), class = 'modelador-zone modelador-target'))
          ),
          htmltools::tags$label('Model formula', class = 'form-label'),
          shiny::uiOutput(ns('formula_ui')),
          shiny::div(
            class = 'modelador-actions',
            shiny::actionButton(ns('save'), 'Save model...', class = 'btn-success'),
            shiny::actionButton(ns('clear'), 'Clear', class = 'btn-outline-secondary')
          )
        )
      ))
    ),
    shiny::uiOutput(ns('results'))
  )
}

#' @keywords internal
modelador_builder_server <- function(id, rv, engine = 'lm') {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    state <- shiny::reactiveValues(
      predictors = character(),
      response = character(),
      family_id = 'gaussian',
      link_id = 'identity',
      multinom = FALSE,
      payload_hash = ''
    )

    engine_of <- shiny::reactive({
      if (identical(engine, 'glm') && isTRUE(state$multinom)) 'multinom' else engine
    })

    dat <- shiny::reactive(rv$data)

    palette_items <- shiny::reactive({
      d <- dat()
      if (is.null(d)) return(list())
      lapply(names(d), function(nm) {
        list(id = modelador_chip_id(nm, 'none'), label = nm, kind = 'var',
             sublabel = modelador_var_type(d[[nm]]))
      })
    })

    var_actions <- list(list(id = 'remove', label = 'x'))

    build_payload <- function() {
      grp <- paste0('g_', id)
      list(
        ns = ns(''),
        filterId = ns('filter'),
        zones = list(
          list(name = 'palette', dom_id = ns('palette'), group = grp, source = TRUE,
               clickTarget = 'predictors', items = palette_items()),
          list(name = 'predictors', dom_id = ns('zone_predictors'), group = grp, source = FALSE,
               items = lapply(state$predictors, function(ch) {
                 list(id = ch, label = modelador_chip_label(ch), kind = 'var', actions = var_actions)
               })),
          list(name = 'response', dom_id = ns('zone_response'), group = grp, source = FALSE,
               maxItems = 1,
               items = lapply(state$response, function(ch) {
                 list(id = ch, label = modelador_chip_label(ch), kind = 'var', actions = var_actions)
               }))
        ),
        transforms = modelador_transform_menu(),
        inputPrefix = id
      )
    }

    send_render <- function() {
      payload <- build_payload()
      hash <- modelador_payload_hash(payload)
      if (!identical(hash, state$payload_hash)) {
        state$payload_hash <- hash
        session$sendCustomMessage('modelador_render', payload)
      }
    }

    # When the data set changes, the chips that point to variables that are
    # not in the new file are removed, otherwise the model cannot be fitted.
    shiny::observeEvent(rv$data_version, {
      vars <- names(dat())
      keep <- function(ch) {
        length(ch) == 1L && modelador_parse_chip(ch)$var %in% vars
      }
      old_p <- state$predictors
      old_r <- state$response
      state$predictors <- old_p[keep(old_p)]
      state$response <- if (keep(old_r)) old_r else character()
      if (length(old_p) != length(state$predictors) || length(old_r) != length(state$response)) {
        shiny::showNotification(
          'The data set changed: the variables that are not in the new file were removed.',
          type = 'message')
      }
      send_render()
    }, ignoreInit = TRUE)
    shiny::observeEvent(state$predictors, send_render())
    shiny::observeEvent(state$response, send_render())
    shiny::observeEvent(state$family_id, send_render())
    shiny::observeEvent(state$link_id, send_render())
    shiny::observeEvent(state$multinom, send_render())

    shiny::observeEvent(input$zones, {
      parsed <- tryCatch(jsonlite::fromJSON(input$zones, simplifyVector = TRUE),
                         error = function(e) NULL)
      if (is.null(parsed)) return()
      state$predictors <- as.character(modelador_or(parsed[['predictors']], character()))
      state$response <- utils::head(as.character(modelador_or(parsed[['response']], character())), 1)
    })

    shiny::observeEvent(input$transform, {
      payload <- tryCatch(jsonlite::fromJSON(input$transform, simplifyVector = TRUE),
                          error = function(e) NULL)
      if (is.null(payload)) return()
      zone <- as.character(modelador_or(payload$zone, 'predictors'))
      chip <- as.character(modelador_or(payload$chip, ''))
      transform <- as.character(modelador_or(payload$transform, 'none'))
      if (!nzchar(chip)) return()
      new_chip <- modelador_chip_id(modelador_parse_chip(chip)$var, transform)
      if (identical(zone, 'response')) {
        state$response <- new_chip
      } else if (chip %in% state$predictors) {
        state$predictors <- replace(state$predictors, match(chip, state$predictors), new_chip)
      }
    })

    shiny::observeEvent(input$remove, {
      payload <- tryCatch(jsonlite::fromJSON(input$remove, simplifyVector = TRUE),
                          error = function(e) NULL)
      if (is.null(payload)) return()
      zone <- as.character(modelador_or(payload$zone, 'predictors'))
      chip <- as.character(modelador_or(payload$chip, ''))
      if (identical(zone, 'response')) {
        state$response <- character()
      } else {
        state$predictors <- setdiff(state$predictors, chip)
      }
    })

    shiny::observeEvent(input$add_predictor, {
      v <- input$add_predictor
      if (is.null(v) || !nzchar(v)) return()
      chip <- modelador_chip_id(v, 'none')
      if (!chip %in% state$predictors) state$predictors <- c(state$predictors, chip)
      shiny::updateSelectInput(session, 'add_predictor', selected = '')
    })

    shiny::observeEvent(input$add_response, {
      v <- input$add_response
      if (is.null(v) || !nzchar(v)) return()
      state$response <- modelador_chip_id(v, 'none')
      shiny::updateSelectInput(session, 'add_response', selected = '')
    })

    shiny::observeEvent(input$family, {
      fam <- input$family
      if (is.null(fam)) return()
      state$family_id <- fam
      fam_list <- modelador_families()
      idx <- which(vapply(fam_list, function(f) f$id == fam, logical(1)))
      if (length(idx)) {
        links <- fam_list[[idx[1]]]$links
        if (!state$link_id %in% links) state$link_id <- links[1]
        shiny::updateSelectInput(session, 'link', choices = links, selected = state$link_id)
      }
    })

    shiny::observeEvent(input$link, {
      if (is.null(input$link)) return()
      state$link_id <- input$link
    })

    shiny::observeEvent(input$multinom, {
      state$multinom <- isTRUE(input$multinom)
    })

    shiny::observeEvent(input$clear, {
      state$predictors <- character()
      state$response <- character()
    })

    shiny::observeEvent(rv$load_request, {
      req <- rv$load_request
      if (is.null(req)) return()
      target <- as.character(modelador_or(req$target, ''))
      if (!identical(target, engine_of())) return()
      state$predictors <- as.character(modelador_or(req$predictors, character()))
      state$response <- as.character(modelador_or(req$response, character()))
      if (!is.null(req$family_id)) state$family_id <- as.character(req$family_id)
      if (!is.null(req$link_id)) state$link_id <- as.character(req$link_id)
      rv$load_request <- NULL
      shiny::showNotification(paste0('Loaded ', modelador_or(req$name, 'model'),
                                     ' into the builder.'), type = 'message')
    }, ignoreInit = TRUE)

    fit_result <- shiny::reactive({
      d <- dat()
      eng <- engine_of()
      if (is.null(d) || !length(state$predictors) || !length(state$response)) return(NULL)
      chk <- modelador_check_model(eng, state$family_id, d, state$response, state$predictors)
      if (!isTRUE(chk$ok)) return(list(error = chk$messages))
      fml <- modelador_formula(state$response, state$predictors)
      warns <- character()
      res <- withCallingHandlers(
        modelador_fit(eng, fml, d, state$family_id, state$link_id),
        warning = function(w) {
          warns <<- c(warns, conditionMessage(w))
          invokeRestart('muffleWarning')
        })
      if (!isTRUE(res$ok)) return(list(error = res$error))
      fit <- res$fit
      list(
        fit = fit,
        error = NULL,
        warnings = warns,
        metrics = modelador_metrics(fit, eng, d),
        coefs = modelador_coefs(fit, eng),
        formula_text = paste(deparse(fml), collapse = ' ')
      )
    })

    output$formula_ui <- shiny::renderUI({
      res <- fit_result()
      txt <- if (is.null(res) || !is.null(res$error)) '' else res$formula_text
      htmltools::div(id = ns('formula'), class = 'modelador-formula', txt)
    })

    output$results <- shiny::renderUI({
      res <- fit_result()
      if (is.null(res)) {
        return(modelador_empty(paste0('Drop one variable in the response area and at least ',
                                      'one in the predictors area: the model is fitted ',
                                      'automatically.')))
      }
      if (!is.null(res$error)) return(modelador_alert(res$error, 'error'))
      m <- res$metrics
      eng <- engine_of()
      cards <- htmltools::tagList(
        if (eng == 'lm') {
          modelador_metric_card('R2', modelador_fmt(m$r2))
        } else NULL,
        if (eng == 'lm') {
          modelador_metric_card('Adjusted R2', modelador_fmt(m$adj_r2))
        } else NULL,
        if (eng != 'lm') {
          modelador_metric_card('McFadden R2 (pseudo)', modelador_fmt(m$r2_mcfadden))
        } else NULL,
        if (eng != 'lm' && !is.na(m$r2_nagelkerke)) {
          modelador_metric_card('Nagelkerke R2 (pseudo)', modelador_fmt(m$r2_nagelkerke))
        } else NULL,
        modelador_metric_card('AIC', modelador_fmt(m$aic)),
        modelador_metric_card('BIC', modelador_fmt(m$bic)),
        if (eng == 'lm') {
          modelador_metric_card('Residual SD', modelador_fmt(m$sigma))
        } else NULL,
        modelador_metric_card('Observations', modelador_fmt(m$n, 8)),
        if (eng == 'lm') {
          modelador_metric_card('F statistic',
                                paste0(modelador_fmt(m$f_stat, 4), ' (p = ', modelador_fmt(m$f_p), ')'))
        } else NULL,
        if (eng == 'glm') modelador_metric_card('Deviance', modelador_fmt(m$deviance)) else NULL,
        if (eng == 'glm') modelador_metric_card('Null deviance', modelador_fmt(m$null_deviance)) else NULL,
        if (eng == 'multinom') modelador_metric_card('Accuracy', modelador_fmt(m$accuracy)) else NULL
      )
      code <- modelador_code(list(
        name = 'model', engine = eng, family_id = state$family_id,
        link_id = state$link_id, formula_text = res$formula_text))
      htmltools::tagList(
        if (length(res$warnings)) {
          htmltools::div(class = 'modelador-warnings',
                         htmltools::tags$b('Warnings: '),
                         paste(res$warnings, collapse = ' | '))
        } else NULL,
        if (eng != 'lm') {
          htmltools::p(class = 'modelador-hint',
                       'For generalized linear models the R2 values above are pseudo R2 measures.')
        } else NULL,
        htmltools::div(class = 'modelador-metrics', cards),
        bslib::card(
          bslib::card_header('Coefficients'),
          bslib::card_body(modelador_table(res$coefs, max_height = '320px'))
        ),
        bslib::card(
          bslib::card_header('R code'),
          bslib::card_body(modelador_code_block(code))
        )
      )
    })

    shiny::observeEvent(input$save, {
      res <- fit_result()
      if (is.null(res) || !is.null(res$error)) {
        shiny::showNotification('Fit a model before saving it.', type = 'error')
        return()
      }
      default_name <- paste0(engine_of(), '_', length(rv$models) + 1L)
      shiny::showModal(shiny::modalDialog(
        title = 'Save model',
        shiny::textInput(ns('model_name'), 'Name of the model', value = default_name),
        shiny::actionButton(ns('confirm_save'), 'Save model', class = 'btn-primary'),
        easyClose = TRUE
      ))
    })

    shiny::observeEvent(input$confirm_save, {
      nm <- trimws(as.character(modelador_or(input$model_name, '')))
      if (!nzchar(nm)) {
        shiny::showNotification('Give the model a name.', type = 'error')
        return()
      }
      if (nm %in% names(rv$models)) {
        shiny::showNotification(paste0('A model named ', nm, ' already exists.'), type = 'error')
        return()
      }
      res <- fit_result()
      if (is.null(res) || !is.null(res$error)) {
        shiny::removeModal()
        return()
      }
      rv$models[[nm]] <- list(
        name = nm,
        engine = engine_of(),
        family_id = state$family_id,
        link_id = state$link_id,
        response = state$response,
        predictors = state$predictors,
        formula_text = res$formula_text,
        fit = res$fit,
        metrics = res$metrics,
        data_version = rv$data_version,
        created = format(Sys.time())
      )
      shiny::removeModal()
      shiny::showNotification(paste0('Model saved: ', nm), type = 'message')
    })

    output$add_predictor_ui <- shiny::renderUI({
      d <- dat()
      if (is.null(d)) return(NULL)
      shiny::selectInput(ns('add_predictor'), 'Add a predictor',
                         choices = c('Select a variable' = '', names(d)),
                         selected = '')
    })

    output$add_response_ui <- shiny::renderUI({
      d <- dat()
      if (is.null(d)) return(NULL)
      shiny::selectInput(ns('add_response'), 'Set the response',
                         choices = c('Select a variable' = '', names(d)),
                         selected = '')
    })
  })
}

#' @keywords internal
mod_lm_ui <- function(id) modelador_builder_ui(id, engine = 'lm')

#' @keywords internal
mod_lm_server <- function(id, rv) modelador_builder_server(id, rv, engine = 'lm')

#' @keywords internal
mod_glm_ui <- function(id) modelador_builder_ui(id, engine = 'glm')

#' @keywords internal
mod_glm_server <- function(id, rv) modelador_builder_server(id, rv, engine = 'glm')
