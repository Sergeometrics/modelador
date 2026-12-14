#' Families and links offered by the GLM builder.
#' @keywords internal
modelador_families <- function() {
  list(
    list(id = 'gaussian', label = 'Gaussian (normal)', links = c('identity', 'log', 'inverse')),
    list(id = 'binomial', label = 'Binomial (logistic)', links = c('logit', 'probit', 'cauchit')),
    list(id = 'poisson', label = 'Poisson (counts)', links = c('log', 'identity', 'sqrt')),
    list(id = 'Gamma', label = 'Gamma (positive, skewed)', links = c('inverse', 'log', 'identity')),
    list(id = 'inverse.gaussian', label = 'Inverse Gaussian', links = c('inverse', '1/mu^2', 'identity')),
    list(id = 'quasipoisson', label = 'Quasi-Poisson', links = c('log', 'identity')),
    list(id = 'quasibinomial', label = 'Quasi-Binomial', links = c('logit', 'probit'))
  )
}

#' @keywords internal
modelador_family_label <- function(family_id) {
  fam <- modelador_families()
  hit <- vapply(fam, function(f) f$id == family_id, logical(1))
  if (!any(hit)) return(family_id)
  fam[[which(hit)[1]]]$label
}

#' @keywords internal
modelador_family <- function(family_id = 'gaussian', link = 'identity') {
  switch(family_id,
    gaussian = stats::gaussian(link = link),
    binomial = stats::binomial(link = link),
    poisson = stats::poisson(link = link),
    Gamma = stats::Gamma(link = link),
    inverse.gaussian = stats::inverse.gaussian(link = link),
    quasipoisson = stats::quasipoisson(link = link),
    quasibinomial = stats::quasibinomial(link = link),
    stats::gaussian(link = link))
}

#' Build a model formula from the chips dropped into the zones.
#' @keywords internal
modelador_formula <- function(response, predictors) {
  if (is.null(response) || !length(response)) return(NULL)
  if (is.null(predictors) || !length(predictors)) return(NULL)
  rhs <- paste(vapply(predictors, modelador_chip_expr, character(1)), collapse = ' + ')
  stats::as.formula(paste(modelador_chip_expr(response), '~', rhs), env = baseenv())
}

#' Fit a model, returning the fit or a friendly error message.
#' @keywords internal
modelador_fit <- function(engine, formula, data, family_id = 'gaussian', link = 'identity') {
  if (is.null(formula)) {
    return(list(ok = FALSE, error = 'Drop one response and at least one predictor.'))
  }
  # The fit is evaluated in a dedicated environment holding the data, so that
  # the stored call can be re-evaluated later (update, step, anova, predict).
  e <- new.env(parent = environment())
  e$data <- data
  e$formula <- formula
  e$engine <- engine
  e$family_id <- family_id
  e$link <- link
  environment(formula) <- e
  tryCatch({
    fit <- eval(quote({
      switch(engine,
        lm = stats::lm(formula, data = data),
        glm = stats::glm(formula, data = data, family = modelador_family(family_id, link)),
        multinom = nnet::multinom(formula, data = data, trace = FALSE, maxit = 200),
        stop('Unknown engine: ', engine))
    }), e)
    # The stored call and the terms must be able to find the formula and the
    # data set again (model.frame, update, predict, ...).
    if (!is.null(fit$call)) environment(fit$call) <- e
    if (!is.null(fit$terms)) environment(fit$terms) <- e
    list(ok = TRUE, fit = fit)
  }, error = function(e) list(ok = FALSE, error = conditionMessage(e)))
}

#' Evaluate the expression of a chip against a data set.
#'
#' A transformed chip (factor(x), log(x), ...) is evaluated the same way the
#' formula will be, so the checks look at the values the model really uses.
#'
#' @keywords internal
modelador_eval_chip <- function(chip, data) {
  if (is.null(chip) || !nzchar(chip) || is.null(data)) return(NULL)
  expr_txt <- modelador_chip_expr(chip)
  if (!nzchar(expr_txt)) return(NULL)
  e <- new.env(parent = baseenv())
  for (nm in names(data)) assign(nm, data[[nm]], envir = e)
  expr <- tryCatch(parse(text = expr_txt)[[1]], error = function(err) NULL)
  if (is.null(expr)) return(NULL)
  tryCatch(eval(expr, envir = e), error = function(err) NULL)
}

#' Checks performed before fitting.
#' @keywords internal
modelador_check_model <- function(engine, family_id, data, response, predictors) {
  msgs <- character()
  if (is.null(data) || NROW(data) == 0) {
    return(list(ok = FALSE, messages = 'Import a dataset first (tab 1).'))
  }
  if (is.null(response) || !length(response)) {
    return(list(ok = FALSE, messages = 'Drop one variable in the response area.'))
  }
  if (is.null(predictors) || !length(predictors)) {
    return(list(ok = FALSE, messages = 'Drop at least one variable in the predictors area.'))
  }
  for (ch in c(response, predictors)) {
    v <- modelador_validate_chip(ch, data)
    if (!isTRUE(v$ok)) msgs <- c(msgs, v$message)
  }
  if (length(msgs)) return(list(ok = FALSE, messages = paste(msgs, collapse = ' ')))

  rvar <- modelador_parse_chip(response)$var
  rval <- modelador_eval_chip(response, data)
  if (is.null(rval)) rval <- data[[rvar]]
  if (engine == 'lm' || (engine == 'glm' && family_id == 'gaussian')) {
    if (!is.numeric(rval)) {
      msgs <- c(msgs, paste0('The response ', rvar, ' must be numeric for this model.'))
    }
  }
  if (engine == 'glm' && family_id %in% c('binomial', 'quasibinomial')) {
    if (is.factor(rval)) {
      if (nlevels(droplevels(rval)) != 2) {
        msgs <- c(msgs, paste0('The response ', rvar, ' must have exactly two levels for a binomial model.'))
      }
    } else if (is.numeric(rval)) {
      if (!all(unique(stats::na.omit(rval)) %in% c(0, 1))) {
        msgs <- c(msgs, paste0('The response ', rvar, ' must be coded 0/1 for a binomial model.'))
      }
    } else {
      msgs <- c(msgs, paste0('The response ', rvar, ' must be a factor or coded 0/1 for a binomial model.'))
    }
  }
  if (engine == 'glm' && family_id %in% c('poisson', 'quasipoisson')) {
    if (!is.numeric(rval)) {
      msgs <- c(msgs, paste0('The response ', rvar, ' must be numeric (counts) for a Poisson model.'))
    } else if (any(stats::na.omit(rval) < 0, na.rm = TRUE)) {
      msgs <- c(msgs, paste0('The response ', rvar, ' cannot contain negative counts for a Poisson model.'))
    }
  }
  if (engine == 'glm' && family_id == 'Gamma') {
    if (!is.numeric(rval) || any(stats::na.omit(rval) <= 0, na.rm = TRUE)) {
      msgs <- c(msgs, paste0('The response ', rvar, ' must be strictly positive for a Gamma model.'))
    }
  }
  if (engine == 'multinom') {
    if (!is.factor(rval)) {
      msgs <- c(msgs, paste0('The response ', rvar, ' must be a factor for a multinomial model.'))
    } else if (nlevels(droplevels(rval)) < 3) {
      msgs <- c(msgs, paste0('The response ', rvar, ' needs at least three levels for a multinomial model.'))
    }
  }
  list(ok = length(msgs) == 0, messages = paste(msgs, collapse = ' '))
}
