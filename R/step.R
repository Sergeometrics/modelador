#' Value of the criterion used to compare candidate models.
#' @keywords internal
modelador_criterion <- function(fit, criterion = 'AIC') {
  criterion <- match.arg(criterion, c('AIC', 'BIC', 'AICc'))
  if (criterion == 'BIC') return(stats::BIC(fit))
  aic <- stats::AIC(fit)
  if (criterion == 'AICc') {
    n <- stats::nobs(fit)
    k <- attr(stats::logLik(fit), 'df')
    if (!is.na(n) && !is.na(k) && n - k - 1 > 0) {
      return(aic + 2 * k * (k + 1) / (n - k - 1))
    }
  }
  aic
}

#' Terms of a formula as character strings.
#' @keywords internal
modelador_terms <- function(formula) {
  tl <- attr(stats::terms(formula), 'term.labels')
  tl
}

#' Stepwise optimisation implemented on top of the fitting helpers.
#'
#' Works for lm, glm and multinomial models. Variables already present in the
#' model (for instance log(x)) are kept fixed: only raw variables coming from
#' the data set can be added or removed.
#'
#' @keywords internal
modelador_run_step <- function(rec, data, criterion = 'AIC', direction = 'both',
                               max_steps = 25) {
  if (is.null(data)) {
    return(list(ok = FALSE, message = 'Import a dataset first (tab 1).'))
  }
  if (is.null(rec$fit)) {
    return(list(ok = FALSE, message = 'This model has no fitted object.'))
  }
  criterion <- match.arg(criterion, c('AIC', 'BIC', 'AICc'))
  direction <- match.arg(direction, c('both', 'forward', 'backward'))
  engine <- rec$engine
  family_id <- rec$family_id
  link_id <- rec$link_id
  response_expr <- modelador_chip_expr(rec$response)
  current <- modelador_terms(stats::formula(rec$fit))
  candidates <- setdiff(names(data), c(modelador_parse_chip(rec$response)$var))
  candidates <- setdiff(candidates, current)
  base_crit <- modelador_criterion(rec$fit, criterion)
  trace_rows <- list()
  step_no <- 0L
  n_failed <- 0L
  current_fit <- rec$fit
  repeat {
    if (step_no >= max_steps) break
    best <- NULL
    if (direction %in% c('both', 'forward')) {
      for (v in candidates) {
        trial_terms <- c(current, v)
        res <- modelador_fit_terms(trial_terms, response_expr, data, engine, family_id, link_id)
        if (!isTRUE(res$ok)) { n_failed <- n_failed + 1L; next }
        crit <- modelador_criterion(res$fit, criterion)
        if (is.na(crit)) next
        if (crit < base_crit - 1e-8 && (is.null(best) || crit < best$crit - 1e-8)) {
          best <- list(terms = trial_terms, crit = crit, fit = res$fit,
                       action = 'add', variable = v)
        }
      }
    }
    if (direction %in% c('both', 'backward')) {
      for (i in seq_along(current)) {
        trial_terms <- current[-i]
        if (!length(trial_terms)) next
        res <- modelador_fit_terms(trial_terms, response_expr, data, engine, family_id, link_id)
        if (!isTRUE(res$ok)) { n_failed <- n_failed + 1L; next }
        crit <- modelador_criterion(res$fit, criterion)
        if (is.na(crit)) next
        if (crit < base_crit - 1e-8 && (is.null(best) || crit < best$crit - 1e-8)) {
          best <- list(terms = trial_terms, crit = crit, fit = res$fit,
                       action = 'drop', variable = current[i])
        }
      }
    }
    if (is.null(best)) break
    step_no <- step_no + 1L
    trace_rows[[length(trace_rows) + 1]] <- data.frame(
      Step = step_no,
      Action = best$action,
      Term = best$variable,
      Before = modelador_fmt(base_crit, 6),
      After = modelador_fmt(best$crit, 6),
      Delta = modelador_fmt(best$crit - base_crit, 6),
      stringsAsFactors = FALSE)
    base_crit <- best$crit
    current <- best$terms
    current_fit <- best$fit
    if (best$action == 'add') candidates <- setdiff(candidates, best$variable)
  }
  trace_df <- if (length(trace_rows)) do.call(rbind, trace_rows) else
    data.frame(Step = integer(0), Action = character(0), Term = character(0),
               Before = character(0), After = character(0), Delta = character(0),
               stringsAsFactors = FALSE)
  list(
    ok = TRUE,
    fit = current_fit,
    trace = trace_df,
    criterion = criterion,
    formula_text = paste(deparse(stats::formula(current_fit)), collapse = ' '),
    message = if (step_no == 0) {
      if (n_failed > 0) {
        paste0('The model could not be refitted: some of its variables are missing ',
               'from the data set available here. Reload the data set it was built with.')
      } else {
        'No variable improved the criterion: the model is already optimal.'
      }
    } else paste('Optimised in', step_no, 'step(s).')
  )
}

#' Fit a model from a list of terms.
#' @keywords internal
modelador_fit_terms <- function(terms, response_expr, data, engine, family_id, link_id) {
  rhs <- paste(terms, collapse = ' + ')
  fml <- stats::as.formula(paste(response_expr, '~', rhs), env = baseenv())
  modelador_fit(engine, fml, data, family_id, link_id)
}
