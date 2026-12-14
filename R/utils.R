#' @keywords internal
modelador_or <- function(x, y) if (is.null(x)) y else x

modelador_empty <- function(msg = "Nothing here yet.") {
  htmltools::div(class = "modelador-empty", msg)
}

modelador_alert <- function(msg, type = "info") {
  cls <- switch(type,
    info = "modelador-alert modelador-alert-info",
    warning = "modelador-alert modelador-alert-warning",
    error = "modelador-alert modelador-alert-error",
    success = "modelador-alert modelador-alert-success",
    "modelador-alert")
  htmltools::div(class = cls, msg)
}

#' Format a number for display.
#' @keywords internal
modelador_fmt <- function(x, digits = 4) {
  if (is.null(x) || length(x) == 0) return("--")
  if (is.na(x)) return("NA")
  if (is.infinite(x)) return(if (x > 0) "Inf" else "-Inf")
  formatC(x, format = "g", digits = digits)
}

#' Build a simple HTML table.
#' @keywords internal
modelador_table <- function(df, digits = 4, max_height = NULL) {
  if (is.null(df) || NROW(df) == 0) return(modelador_empty("No results yet."))
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  fmt_col <- function(col) {
    if (is.factor(col)) return(as.character(col))
    if (is.numeric(col)) {
      return(vapply(col, function(v) modelador_fmt(v, digits), character(1)))
    }
    as.character(col)
  }
  cols <- lapply(df, fmt_col)
  head_row <- htmltools::tags$tr(
    lapply(names(df), function(nm) htmltools::tags$th(nm))
  )
  body_rows <- lapply(seq_len(NROW(df)), function(i) {
    htmltools::tags$tr(lapply(cols, function(cl) htmltools::tags$td(cl[i])))
  })
  htmltools::tags$div(
    class = "modelador-table-wrap",
    style = if (!is.null(max_height)) {
      paste0("max-height: ", max_height, "; overflow-y: auto;")
    } else NULL,
    htmltools::tags$table(
      class = "modelador-table",
      htmltools::tags$thead(head_row),
      htmltools::tags$tbody(body_rows)
    )
  )
}

#' Metric card used across the model panels.
#' @keywords internal
modelador_metric_card <- function(label, value, note = NULL) {
  htmltools::div(
    class = "modelador-metric",
    htmltools::div(class = "modelador-metric-label", label),
    htmltools::div(class = "modelador-metric-value", value),
    if (!is.null(note)) htmltools::div(class = "modelador-metric-note", note)
  )
}

#' Preformatted block of R code.
#' @keywords internal
modelador_code_block <- function(code) {
  htmltools::div(
    class = "modelador-code",
    htmltools::tags$pre(htmltools::tags$code(code))
  )
}

modelador_var_type <- function(x) {
  if (inherits(x, "Date") || inherits(x, "POSIXct")) return("date")
  if (is.factor(x)) return("factor")
  if (is.logical(x)) return("logical")
  if (is.integer(x)) return("integer")
  if (is.numeric(x)) return("numeric")
  if (is.character(x)) return("character")
  class(x)[1]
}

#' Variable dictionary for a data frame.
#' @keywords internal
modelador_dictionary <- function(df) {
  if (is.null(df)) return(NULL)
  data.frame(
    Variable = names(df),
    Type = vapply(df, modelador_var_type, character(1)),
    Missing = vapply(df, function(x) sum(is.na(x)), integer(1)),
    Unique = vapply(df, function(x) length(unique(x)), integer(1)),
    Summary = vapply(df, function(x) {
      if (is.numeric(x)) {
        if (all(is.na(x))) return("")
        paste0(format(min(x, na.rm = TRUE)), " .. ", format(max(x, na.rm = TRUE)))
      } else if (is.logical(x)) {
        paste0(sum(x, na.rm = TRUE), " TRUE / ", sum(!x, na.rm = TRUE), " FALSE")
      } else {
        paste0(length(unique(x)), " levels")
      }
    }, character(1)),
    stringsAsFactors = FALSE
  )
}

#' PNG plot encoded as a data URI (used to show several plots in one panel).
#' @keywords internal
modelador_plot_uri <- function(plot_fun, width = 900, height = 680) {
  tmp <- tempfile(fileext = ".png")
  grDevices::png(tmp, width = width, height = height, res = 110)
  ok <- tryCatch({
    plot_fun()
    TRUE
  }, error = function(e) FALSE)
  grDevices::dev.off()
  if (!ok || !file.exists(tmp)) {
    unlink(tmp)
    return(NULL)
  }
  enc <- base64enc::base64encode(tmp)
  unlink(tmp)
  paste0("data:image/png;base64,", enc)
}

#' Location of the bundled www assets (works in a source checkout too).
#' @keywords internal
modelador_www_dir <- function() {
  p <- system.file("www", package = "modelador")
  if (!nzchar(p) && dir.exists("inst/www")) p <- "inst/www"
  p
}

#' Hash of a render payload, used to skip redundant re-renders.
#' @keywords internal
modelador_payload_hash <- function(payload) {
  if (is.null(payload$zones)) return('')
  parts <- vapply(payload$zones, function(z) {
    ids <- vapply(z$items, function(i) as.character(i$id), character(1))
    paste0(z$name, '=', paste(ids, collapse = ','))
  }, character(1))
  paste(parts, collapse = '|')
}

#' Pairwise plot of the numeric variables.
#'
#' Uses GGally::ggpairs() when the installed versions are compatible with each
#' other and falls back on a base R pairs plot otherwise.
#'
#' @keywords internal
modelador_pairwise_plot <- function(data, vars, n_max = 800, seed = 42) {
  vars <- intersect(vars, names(data))
  d <- as.data.frame(data[, vars, drop = FALSE])
  set.seed(seed)
  if (nrow(d) > n_max) {
    d <- d[sample(nrow(d), n_max), , drop = FALSE]
  }
  gg <- NULL
  if (modelador_ggpairs_available()) {
    gg <- tryCatch({
      g <- GGally::ggpairs(d, columns = seq_along(vars))
      list(plot = g, kind = 'ggpairs', data = d)
    }, error = function(e) NULL)
  }
  if (!is.null(gg)) return(gg)
  list(plot = modelador_pairwise_ggplot(d, vars), kind = 'ggplot', data = d)
}
