#' Breusch-Pagan test for heteroscedasticity (implemented on the fitted values).
#' @keywords internal
modelador_bp_test <- function(fit) {
  r <- tryCatch(stats::residuals(fit), error = function(e) NULL)
  f <- tryCatch(stats::fitted(fit), error = function(e) NULL)
  if (is.null(r) || is.null(f)) return(NULL)
  ok <- is.finite(r) & is.finite(f)
  aux_df <- data.frame(r2 = r[ok]^2, f = f[ok])
  if (nrow(aux_df) < 3 || length(unique(aux_df$f)) < 2) return(NULL)
  aux <- stats::lm(r2 ~ f, data = aux_df)
  ss <- summary(aux)
  if (is.null(ss$fstatistic)) return(NULL)
  fstat <- unname(ss$fstatistic[1])
  df1 <- unname(ss$fstatistic[2])
  df2 <- unname(ss$fstatistic[3])
  p <- stats::pf(fstat, df1, df2, lower.tail = FALSE)
  list(statistic = fstat, df1 = df1, df2 = df2, p.value = p)
}

#' Durbin-Watson statistic.
#' @keywords internal
modelador_dw <- function(fit) {
  r <- tryCatch(stats::residuals(fit), error = function(e) NULL)
  if (is.null(r) || length(r) < 3) return(NA_real_)
  sum(diff(r)^2) / sum(r^2)
}

#' Assumption tests for a fitted model.
#' @keywords internal
modelador_assumptions <- function(fit, engine = 'lm') {
  rows <- list()
  add <- function(test, statistic, p, verdict) {
    rows[[length(rows) + 1]] <<- data.frame(
      Test = test, Statistic = modelador_fmt(statistic, 5),
      'p-value' = modelador_fmt(p), Verdict = verdict,
      stringsAsFactors = FALSE)
  }
  if (engine == 'multinom') {
    add('Multinomial model', NA, NA, 'Residual based tests do not apply to multinomial models.')
    return(do.call(rbind, rows))
  }
  bp <- modelador_bp_test(fit)
  if (!is.null(bp)) {
    verdict <- if (bp$p.value < 0.05) 'Heteroscedasticity detected' else 'No evidence of heteroscedasticity'
    add('Breusch-Pagan (homoscedasticity)', bp$statistic, bp$p.value, verdict)
  }
  r <- tryCatch(stats::residuals(fit), error = function(e) NULL)
  if (!is.null(r) && length(r) >= 3 && length(r) <= 5000) {
    sh <- tryCatch(stats::shapiro.test(r), error = function(e) NULL)
    if (!is.null(sh)) {
      verdict <- if (sh$p.value < 0.05) 'Residuals are not normal' else 'Residuals look normal'
      add('Shapiro-Wilk (normality)', sh$statistic, sh$p.value, verdict)
    }
  }
  dw <- modelador_dw(fit)
  if (!is.na(dw)) {
    verdict <- if (dw > 1.5 && dw < 2.5) 'No clear autocorrelation' else 'Possible autocorrelation'
    add('Durbin-Watson (independence)', dw, NA, verdict)
  }
  cook <- tryCatch(stats::cooks.distance(fit), error = function(e) NULL)
  if (!is.null(cook) && length(cook)) {
    n <- length(cook)
    flag <- sum(cook > 4 / n)
    add('Influential points (Cook D > 4/n)', flag, NA,
        if (flag > 0) paste(flag, 'point(s) worth inspecting') else 'No influential points')
  }
  if (!length(rows)) return(NULL)
  do.call(rbind, rows)
}

#' Four panel residual diagnostic plot, returned as a data URI.
#' @keywords internal
modelador_diagnostics_uri <- function(fit, engine = 'lm') {
  modelador_plot_uri(function() {
    if (engine == 'multinom') {
      obs <- tryCatch(stats::model.response(stats::model.frame(fit)), error = function(e) NULL)
      pred <- tryCatch(stats::predict(fit, type = 'class'), error = function(e) NULL)
      if (is.null(obs) || is.null(pred)) {
        graphics::plot.new()
        graphics::text(0.5, 0.5, 'Diagnostics not available for this model')
        return(invisible(NULL))
      }
      op <- graphics::par(mfrow = c(1, 2), mar = c(5, 4, 3, 1))
      obs_tab <- table(obs)
      pred_tab <- table(pred)
      lev <- union(names(obs_tab), names(pred_tab))
      graphics::barplot(rbind(as.numeric(obs_tab[lev]), as.numeric(pred_tab[lev])),
              beside = TRUE, names.arg = lev,
              legend.text = c('Observed', 'Predicted'),
              ylab = 'Count', main = 'Multinomial: observed vs predicted')
      cm <- table(as.character(obs), as.character(pred))
      graphics::image(seq_along(lev), seq_along(lev), t(cm),
                       xlab = 'Predicted', ylab = 'Observed',
                       axes = FALSE, main = 'Confusion matrix')
      graphics::axis(1, at = seq_along(lev), labels = lev)
      graphics::axis(2, at = seq_along(lev), labels = lev)
      graphics::par(op)
      return(invisible(NULL))
    }
    op <- graphics::par(mfrow = c(2, 2), mar = c(4, 4, 2.5, 1))
    ok <- tryCatch({
      graphics::plot(fit, which = 1:4)
      TRUE
    }, error = function(e) FALSE)
    if (!ok) {
      r <- stats::residuals(fit)
      f <- stats::fitted(fit)
      plot(f, r, xlab = 'Fitted values', ylab = 'Residuals', main = 'Residuals vs fitted')
      stats::qqnorm(r, main = 'Normal Q-Q')
      stats::qqline(r)
      plot(f, sqrt(abs(r)), xlab = 'Fitted values', ylab = 'sqrt(|residuals|)', main = 'Scale-Location')
      plot(seq_along(r), r, type = 'h', xlab = 'Observation', ylab = 'Residuals', main = 'Residuals vs index')
    }
    graphics::par(op)
  }, width = 1000, height = 800)
}
