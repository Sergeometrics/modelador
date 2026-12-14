#' Cache used to remember which pairwise renderer works in this session.
.modelador_cache <- new.env(parent = emptyenv())

#' Whether GGally::ggpairs() can be used with the installed ggplot2.
#'
#' GGally only supports the ggplot2 versions released after 4.0 from version
#' 2.3.0 onwards; with older combinations the plot cannot be assembled, so the
#' internal ggplot2 implementation is used instead.
#'
#' @keywords internal
modelador_ggpairs_available <- function() {
  v <- tryCatch(utils::packageVersion('GGally'), error = function(e) NULL)
  if (is.null(v)) return(FALSE)
  isTRUE(v >= '2.3.0')
}

#' Pairwise scatter / correlation matrix built with ggplot2.
#'
#' Lower triangle: scatter plots. Diagonal: histograms. Upper triangle:
#' Pearson correlation.
#'
#' @keywords internal
modelador_pairwise_ggplot <- function(data, vars, n_max = 800, seed = 42) {
  vars <- intersect(vars, names(data))
  d <- as.data.frame(data[, vars, drop = FALSE])
  set.seed(seed)
  if (nrow(d) > n_max) {
    d <- d[sample(nrow(d), n_max), , drop = FALSE]
  }
  p <- length(vars)
  if (p < 1) return(NULL)
  scatter_list <- list()
  hist_list <- list()
  text_list <- list()
  for (i in seq_len(p)) {
    for (j in seq_len(p)) {
      if (i > j) {
        scatter_list[[length(scatter_list) + 1]] <- data.frame(
          fx = factor(vars[j], levels = vars), fy = factor(vars[i], levels = vars),
          x = d[[vars[j]]], y = d[[vars[i]]],
          stringsAsFactors = FALSE)
      } else if (i == j) {
        hist_list[[length(hist_list) + 1]] <- data.frame(
          fx = factor(vars[j], levels = vars), fy = factor(vars[i], levels = vars),
          x = d[[vars[i]]],
          stringsAsFactors = FALSE)
      } else {
        r <- suppressWarnings(stats::cor(d[[vars[i]]], d[[vars[j]]], use = 'complete.obs'))
        lbl <- if (is.na(r)) 'NA' else format(round(r, 2), nsmall = 2)
        text_list[[length(text_list) + 1]] <- data.frame(
          fx = factor(vars[j], levels = vars), fy = factor(vars[i], levels = vars),
          x = mean(d[[vars[j]]], na.rm = TRUE),
          y = mean(d[[vars[i]]], na.rm = TRUE),
          label = lbl,
          stringsAsFactors = FALSE)
      }
    }
  }
  scatter_df <- do.call(rbind, scatter_list)
  hist_df <- do.call(rbind, hist_list)
  text_df <- do.call(rbind, text_list)
  gg <- ggplot2::ggplot()
  if (!is.null(scatter_df)) {
    gg <- gg + ggplot2::geom_point(
      data = scatter_df,
      mapping = ggplot2::aes(x = .data$x, y = .data$y),
      inherit.aes = FALSE, size = 0.5, alpha = 0.5)
  }
  if (!is.null(hist_df)) {
    gg <- gg + ggplot2::geom_histogram(
      data = hist_df,
      mapping = ggplot2::aes(x = .data$x),
      inherit.aes = FALSE, bins = 20, fill = '#b9d3e6', colour = 'white')
  }
  if (!is.null(text_df)) {
    gg <- gg + ggplot2::geom_text(
      data = text_df,
      mapping = ggplot2::aes(x = .data$x, y = .data$y, label = .data$label),
      inherit.aes = FALSE, size = 3.4, colour = '#2c7fb8')
  }
  gg +
    ggplot2::facet_grid(
      rows = ggplot2::vars(.data$fy), cols = ggplot2::vars(.data$fx),
      scales = 'free') +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_bw(base_size = 9) +
    ggplot2::theme(
      strip.background = ggplot2::element_rect(fill = '#eef2f7', colour = NA),
      strip.text = ggplot2::element_text(size = 7, colour = '#334155'),
      panel.grid.minor = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(size = 6),
      axis.title = ggplot2::element_text(size = 7),
      panel.border = ggplot2::element_rect(colour = '#e2e8f0'))
}
