#' Tab 5: compare up to three models and check their assumptions.
#' @keywords internal
mod_compare_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(4, bslib::card(
        bslib::card_header('Saved models'),
        bslib::card_body(
          htmltools::div(id = ns('models'), class = 'modelador-zone modelador-registry'),
          htmltools::p(class = 'modelador-hint', 'Drag up to three models into the comparison area.')
        )
      )),
      shiny::column(8, bslib::card(
        bslib::card_header('Models to compare'),
        bslib::card_body(
          htmltools::div(id = ns('compare'), class = 'modelador-zone modelador-target'),
          shiny::uiOutput(ns('comparison'))
        )
      ))
    ),
    shiny::uiOutput(ns('diagnostics'))
  )
}

#' @keywords internal
mod_compare_server <- function(id, rv) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    state <- shiny::reactiveValues(sel_ids = character(), payload_hash = '')

    model_items <- shiny::reactive({
      lapply(names(rv$models), function(nm) {
        rec <- rv$models[[nm]]
        list(id = nm, label = nm, kind = 'model',
             sublabel = paste0(rec$engine, ': ', rec$formula_text))
      })
    })

    sel_items <- shiny::reactive({
      lapply(state$sel_ids, function(nm) {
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
          list(name = 'models', dom_id = ns('models'), group = grp, source = TRUE,
               items = model_items()),
          list(name = 'compare', dom_id = ns('compare'), group = grp, source = FALSE,
               maxItems = 3, items = sel_items())
        ),
        transforms = list(),
        inputPrefix = id
      )
      hash <- paste(names(rv$models), paste(state$sel_ids, collapse = ','), sep = '|')
      if (!identical(hash, state$payload_hash)) {
        state$payload_hash <- hash
        session$sendCustomMessage('modelador_render', payload)
      }
    }

    shiny::observeEvent(rv$models, send_render())
    shiny::observeEvent(state$sel_ids, send_render())

    shiny::observeEvent(input$zones, {
      parsed <- tryCatch(jsonlite::fromJSON(input$zones, simplifyVector = TRUE),
                         error = function(e) NULL)
      if (is.null(parsed)) return()
      ids <- as.character(modelador_or(parsed[['compare']], character()))
      state$sel_ids <- utils::head(ids, 3)
    })

    selected_recs <- shiny::reactive({
      lapply(state$sel_ids, function(nm) rv$models[[nm]])
    })

    comparison_table <- shiny::reactive({
      recs <- selected_recs()
      if (length(recs) < 2) return(NULL)
      rows <- lapply(recs, function(rec) modelador_metric_rows(rec$metrics, rec$engine))
      labels <- unique(unlist(lapply(rows, function(r) r$Metric)))
      df <- data.frame(Metric = labels, stringsAsFactors = FALSE)
      for (i in seq_along(recs)) {
        vals <- rows[[i]]$Value
        names(vals) <- rows[[i]]$Metric
        picked <- vals[labels]
        picked[is.na(picked)] <- '--'
        df[[recs[[i]]$name]] <- unname(picked)
      }
      df
    })

    nested_test <- shiny::reactive({
      recs <- selected_recs()
      if (length(recs) != 2) return(NULL)
      a <- recs[[1]]
      b <- recs[[2]]
      if (!identical(a$engine, b$engine)) {
        return(list(note = 'The two models use different engines: no nested test is available.'))
      }
      if (!identical(a$data_version, b$data_version)) {
        return(list(note = paste('The nested test is not available: the two models were',
                                'fitted on different versions of the data.')))
      }
      note <- NULL
      out <- tryCatch(
        withCallingHandlers({
        if (a$engine == 'lm') {
          tab <- stats::anova(a$fit, b$fit)
          pv <- if ('Pr(>F)' %in% colnames(tab)) tab[2, 'Pr(>F)'] else NA
          st <- if ('F value' %in% colnames(tab)) tab[2, 'F value'] else NA
          if (is.na(pv)) {
            return(list(note = paste(
              'The two models are not nested, so no nested F test is available.',
              'Compare their AIC and BIC instead.')))
          }
          data.frame(
            Comparison = 'Nested F test',
            Statistic = modelador_fmt(st, 5),
            'p-value' = modelador_fmt(pv),
            stringsAsFactors = FALSE)
        } else if (a$engine == 'glm') {
          tab <- stats::anova(a$fit, b$fit)
          data.frame(
            Comparison = 'Nested likelihood ratio test',
            Statistic = modelador_fmt(tab[2, 'Deviance'], 5),
            'p-value' = modelador_fmt(tab[2, 'Pr(>Chi)']),
            stringsAsFactors = FALSE)
        } else {
          la <- stats::logLik(a$fit)
          lb <- stats::logLik(b$fit)
          stat <- 2 * (as.numeric(lb) - as.numeric(la))
          df <- attr(lb, 'df') - attr(la, 'df')
          pv <- stats::pchisq(stat, df = df, lower.tail = FALSE)
          data.frame(
            Comparison = 'Nested likelihood ratio test (multinom)',
            Statistic = modelador_fmt(stat, 5),
            'p-value' = modelador_fmt(pv),
            stringsAsFactors = FALSE)
        }
        }, warning = function(w) {
          note <<- conditionMessage(w)
          invokeRestart('muffleWarning')
        }),
        error = function(e) {
          data.frame(Comparison = 'Nested test', Statistic = '--',
                     'p-value' = paste0('not available: ', conditionMessage(e)),
                     stringsAsFactors = FALSE)
        })
      if (!is.null(note) && grepl('not nested', note)) {
        return(list(note = paste('The two models are not nested, so no nested test is available.',
                                  'Compare their AIC and BIC instead.')))
      }
      out
    })

    output$comparison <- shiny::renderUI({
      recs <- selected_recs()
      if (!length(recs)) {
        return(modelador_empty('Drag one or more saved models here to compare them.'))
      }
      tbl <- comparison_table()
      nt <- nested_test()
      versions <- vapply(recs, function(r) as.character(modelador_or(r$data_version, '')),
                        character(1))
      htmltools::tagList(
        if (length(unique(versions)) > 1) {
          modelador_alert(paste('These models were fitted on different versions of',
                                 'the data: the comparison is not valid.'), 'warning')
        } else NULL,
        if (length(recs) < 2) {
          htmltools::p(class = 'modelador-hint',
                       'Add a second model to get the side by side comparison.')
        } else NULL,
        if (!is.null(tbl)) {
          bslib::card(
            bslib::card_header('Comparison'),
            bslib::card_body(modelador_table(tbl, max_height = '360px'))
          )
        } else NULL,
        if (!is.null(nt)) {
          if (!is.null(nt$note)) {
            modelador_alert(nt$note, 'warning')
          } else {
            bslib::card(
              bslib::card_header('Nested model test'),
              bslib::card_body(modelador_table(nt))
            )
          }
        } else NULL
      )
    })

    output$diagnostics <- shiny::renderUI({
      recs <- selected_recs()
      if (!length(recs)) return(NULL)
      blocks <- lapply(recs, function(rec) {
        uri <- tryCatch(modelador_diagnostics_uri(rec$fit, rec$engine),
                        error = function(e) NULL)
        tests <- tryCatch(modelador_assumptions(rec$fit, rec$engine),
                          error = function(e) NULL)
        bslib::card(
          bslib::card_header(paste0('Residuals and assumptions: ', rec$name)),
          bslib::card_body(
            htmltools::div(class = 'modelador-diagnostics',
              if (is.null(uri)) modelador_empty('Diagnostics unavailable for this model.')
              else htmltools::img(src = uri, class = 'modelador-diag-img')),
            if (!is.null(tests)) modelador_table(tests) else NULL
          )
        )
      })
      htmltools::tagList(blocks)
    })
  })
}
