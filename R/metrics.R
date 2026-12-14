#' Extract the metrics of a fitted model.
#'
#' The same names are used for every engine so that models can be compared
#' in a single table.
#'
#' @keywords internal
modelador_metrics <- function(fit, engine = 'lm', data = NULL) {
  out <- list(
    n = NA_real_, loglik = NA_real_, aic = NA_real_, bic = NA_real_,
    r2 = NA_real_, adj_r2 = NA_real_, rmse = NA_real_, sigma = NA_real_,
    f_stat = NA_real_, f_df1 = NA_real_, f_df2 = NA_real_, f_p = NA_real_,
    chi2 = NA_real_, chi2_df = NA_real_, chi2_p = NA_real_,
    deviance = NA_real_, null_deviance = NA_real_, df_residual = NA_real_,
    dispersion = NA_real_, r2_mcfadden = NA_real_, r2_coxsnell = NA_real_,
    r2_nagelkerke = NA_real_, tjur = NA_real_, accuracy = NA_real_,
    overdispersion = NA_real_
  )
  safe <- function(expr, default = NA_real_) {
    tryCatch({
      v <- expr
      if (is.null(v) || length(v) == 0) default else as.numeric(v)[1]
    }, error = function(e) default)
  }
  out$n <- safe(stats::nobs(fit))
  out$loglik <- safe(stats::logLik(fit))
  out$aic <- safe(stats::AIC(fit))
  out$bic <- safe(stats::BIC(fit))
  out$df_residual <- safe(stats::df.residual(fit))

  if (engine == 'lm') {
    s <- summary(fit)
    out$r2 <- safe(s$r.squared)
    out$adj_r2 <- safe(s$adj.r.squared)
    out$sigma <- safe(s$sigma)
    out$rmse <- safe(s$sigma)
    if (!is.null(s$fstatistic)) {
      out$f_stat <- safe(s$fstatistic[1])
      out$f_df1 <- safe(s$fstatistic[2])
      out$f_df2 <- safe(s$fstatistic[3])
      out$f_p <- safe(stats::pf(out$f_stat, out$f_df1, out$f_df2, lower.tail = FALSE))
    }
  } else if (engine == 'glm') {
    s <- summary(fit)
    out$deviance <- safe(s$deviance)
    out$null_deviance <- safe(s$null.deviance)
    out$dispersion <- safe(s$dispersion)
    out$df_residual <- safe(s$df.residual)
    out$sigma <- safe(s$sigma)
    out$rmse <- safe(s$sigma)
    if (!is.null(s$coefficients)) {
      out$chi2 <- safe(sum(stats::na.omit(s$coefficients[, 1]^2 / s$coefficients[, 2]^2)))
    }
    if (!is.na(out$deviance) && !is.na(out$null_deviance) && out$null_deviance > 0) {
      out$r2_mcfadden <- 1 - out$deviance / out$null_deviance
      if (out$n > 0 && out$df_residual > 0) {
        out$r2_coxsnell <- 1 - exp((out$deviance - out$df_residual) / out$n)
        out$r2_nagelkerke <- out$r2_coxsnell / (1 - exp(-out$null_deviance / out$n))
      }
    }
    if (identical(stats::family(fit)$family, 'binomial') && out$n > 0) {
      out$tjur <- safe({
        ph <- stats::fitted(fit)
        y <- stats::model.response(stats::model.frame(fit))
        if (is.factor(y)) y <- as.numeric(as.character(y)) - 1
        mean(ph) * (1 - mean(y)) / ((1 - mean(ph)) * mean(y))
      })
    }
    if (isTRUE(inherits(fit, 'glm')) && !is.na(out$n) && out$n > 0) {
      out$overdispersion <- safe(sum(stats::residuals(fit, type = 'pearson')^2) / out$df_residual)
    }
  } else if (engine == 'multinom') {
    out$n <- safe(NROW(stats::model.frame(fit)))
    out$deviance <- safe(fit$deviance)
    out$df_residual <- safe(fit$edf)
    # Pseudo R2 of a multinomial model are based on the likelihoods: the
    # null model is the intercept only one, whose likelihood is known.
    null_ll <- safe({
      yy <- stats::model.response(stats::model.frame(fit))
      tab <- as.numeric(table(as.factor(yy)))
      pk <- tab / sum(tab)
      sum(tab * log(pk))
    })
    if (!is.na(out$loglik) && !is.na(null_ll) && null_ll != 0 && out$n > 0) {
      out$r2_mcfadden <- 1 - out$loglik / null_ll
      cs <- 1 - exp(2 * (null_ll - out$loglik) / out$n)
      out$r2_coxsnell <- cs
      denom <- 1 - exp(2 * null_ll / out$n)
      if (!is.na(denom) && abs(denom) > 1e-8) out$r2_nagelkerke <- cs / denom
    }
    acc <- tryCatch({
      obs <- stats::model.response(stats::model.frame(fit))
      pred <- stats::predict(fit, type = 'class')
      mean(as.character(obs) == as.character(pred))
    }, error = function(e) NA_real_)
    out$accuracy <- safe(acc)
  }
  out
}

#' Coefficient table for any of the supported engines.
#' @keywords internal
modelador_coefs <- function(fit, engine = 'lm') {
  tryCatch({
    if (engine == 'multinom') {
      cm <- stats::coef(fit)
      if (is.null(cm)) return(NULL)
      levs <- rownames(cm)
      if (is.null(levs)) levs <- paste0('level', seq_len(nrow(cm)))
      v <- tryCatch(stats::vcov(fit), error = function(e) NULL)
      p <- ncol(cm)
      rows <- list()
      for (i in seq_len(nrow(cm))) {
        for (j in seq_len(p)) {
          est <- as.numeric(cm[i, j])
          se <- NA_real_
          idx <- (i - 1) * p + j
          if (!is.null(v) && nrow(v) >= idx) {
            se <- sqrt(v[idx, idx])
          }
          stat <- if (is.na(se) || se == 0) NA_real_ else est / se
          pv <- if (is.na(stat)) NA_real_ else
            2 * stats::pnorm(abs(stat), lower.tail = FALSE)
          rows[[length(rows) + 1]] <- data.frame(
            Level = levs[i],
            Term = colnames(cm)[j],
            Estimate = est,
            'Std. Error' = se,
            Statistic = stat,
            'p-value' = pv,
            Significance = vapply(pv, function(q) {
              if (is.na(q)) '' else if (q < 0.001) '***' else if (q < 0.01) '**'
              else if (q < 0.05) '*' else ''
            }, character(1)),
            row.names = NULL,
            stringsAsFactors = FALSE)
        }
      }
      do.call(rbind, rows)
    } else {
      s <- summary(fit)
      cf <- s$coefficients
      if (is.null(cf)) return(NULL)
      data.frame(
        Term = rownames(cf),
        Estimate = cf[, 1],
        'Std. Error' = cf[, 2],
        Statistic = cf[, 3],
        'p-value' = cf[, 4],
        Significance = vapply(cf[, 4], function(p) {
          if (is.na(p)) '' else if (p < 0.001) '***' else if (p < 0.01) '**' else if (p < 0.05) '*' else ''
        }, character(1)),
        row.names = NULL,
        check.names = FALSE,
        stringsAsFactors = FALSE)
    }
  }, error = function(e) NULL)
}

#' Metric rows shown in the comparison table.
#' @keywords internal
modelador_metric_rows <- function(metrics, engine = 'lm') {
  rows <- list()
  add <- function(label, value) rows[[length(rows) + 1]] <<- list(label = label, value = value)
  add('Observations', modelador_fmt(metrics$n, 8))
  if (!is.na(metrics$r2)) add('R2', modelador_fmt(metrics$r2))
  if (!is.na(metrics$adj_r2)) add('Adjusted R2', modelador_fmt(metrics$adj_r2))
  if (!is.na(metrics$r2_mcfadden)) add('McFadden R2 (pseudo)', modelador_fmt(metrics$r2_mcfadden))
  if (!is.na(metrics$r2_coxsnell)) add('Cox-Snell R2 (pseudo)', modelador_fmt(metrics$r2_coxsnell))
  if (!is.na(metrics$r2_nagelkerke)) add('Nagelkerke R2 (pseudo)', modelador_fmt(metrics$r2_nagelkerke))
  if (!is.na(metrics$accuracy)) add('Classification accuracy', modelador_fmt(metrics$accuracy))
  add('AIC', modelador_fmt(metrics$aic))
  add('BIC', modelador_fmt(metrics$bic))
  add('Log-likelihood', modelador_fmt(metrics$loglik))
  if (!is.na(metrics$rmse)) add('RMSE (sigma)', modelador_fmt(metrics$rmse))
  if (!is.na(metrics$f_stat)) {
    add('F statistic', paste0(modelador_fmt(metrics$f_stat, 5), ' (p = ', modelador_fmt(metrics$f_p), ')'))
  }
  if (!is.na(metrics$chi2)) add('Chi-square (Wald)', modelador_fmt(metrics$chi2, 5))
  if (!is.na(metrics$deviance)) add('Deviance', modelador_fmt(metrics$deviance))
  if (!is.na(metrics$null_deviance)) add('Null deviance', modelador_fmt(metrics$null_deviance))
  if (!is.na(metrics$dispersion)) add('Dispersion', modelador_fmt(metrics$dispersion))
  if (!is.na(metrics$overdispersion)) add('Pearson dispersion', modelador_fmt(metrics$overdispersion))
  add('Residual df', modelador_fmt(metrics$df_residual, 8))
  do.call(rbind, lapply(rows, function(r) data.frame(
    Metric = r$label, Value = r$value, stringsAsFactors = FALSE)))
}
