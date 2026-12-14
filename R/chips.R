#' Transformation catalogue offered for the dragged variables.
#'
#' Each entry has an id (stored in the chip), a human readable display template
#' and the R expression that is injected in the model formula.
#'
#' @return A data frame with the available transformations.
#' @export
modelador_transform_catalogue <- function() {
  data.frame(
    id = c("none", "log", "log10", "log1p", "sqrt", "square", "cube",
           "poly2", "scale", "center", "factor"),
    display = c("{v}", "log({v})", "log10({v})", "log1p({v})", "sqrt({v})",
                "{v}^2", "{v}^3", "poly({v}, 2)", "scale({v})", "center({v})",
                "factor({v})"),
    expr = c("{v}", "log({v})", "log10({v})", "log1p({v})", "sqrt({v})",
             "I({v}^2)", "I({v}^3)", "poly({v}, 2)", "scale({v})",
             "scale({v}, center = TRUE, scale = FALSE)", "factor({v})"),
    numeric_only = c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE),
    positive_only = c(FALSE, TRUE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE),
    stringsAsFactors = FALSE
  )
}

#' @keywords internal
modelador_transform_menu <- function() {
  tr <- modelador_transform_catalogue()
  lapply(seq_len(nrow(tr)), function(i) {
    list(id = tr$id[i], label = tr$display[i])
  })
}

#' @keywords internal
modelador_chip_id <- function(var, transform = "none") paste0(var, "::", transform)

#' @keywords internal
modelador_parse_chip <- function(chip) {
  parts <- strsplit(chip, "::", fixed = TRUE)[[1]]
  list(var = parts[1], transform = if (length(parts) > 1) parts[2] else "none")
}

#' @keywords internal
modelador_chip_label <- function(chip) {
  p <- modelador_parse_chip(chip)
  tr <- modelador_transform_catalogue()
  row <- tr[tr$id == p$transform, , drop = FALSE]
  if (nrow(row) == 0) return(p$var)
  gsub("{v}", p$var, row$display[1], fixed = TRUE)
}

#' @keywords internal
modelador_chip_expr <- function(chip) {
  p <- modelador_parse_chip(chip)
  tr <- modelador_transform_catalogue()
  row <- tr[tr$id == p$transform, , drop = FALSE]
  if (nrow(row) == 0) return(p$var)
  gsub("{v}", p$var, row$expr[1], fixed = TRUE)
}

#' @keywords internal
modelador_chip_transform <- function(chip) {
  p <- modelador_parse_chip(chip)
  if (identical(p$transform, "none")) return(p$var)
  modelador_chip_label(chip)
}

#' Validate that a chip can be used with the current data.
#' @keywords internal
modelador_validate_chip <- function(chip, data) {
  p <- modelador_parse_chip(chip)
  tr <- modelador_transform_catalogue()
  row <- tr[tr$id == p$transform, , drop = FALSE]
  if (nrow(row) == 0) {
    return(list(ok = FALSE, message = paste0("Unknown transformation: ", p$transform)))
  }
  if (is.null(data) || !p$var %in% names(data)) {
    return(list(ok = FALSE, message = paste0("Variable not found: ", p$var)))
  }
  x <- data[[p$var]]
  if (isTRUE(row$numeric_only[1]) && !is.numeric(x)) {
    return(list(ok = FALSE, message = paste0(
      p$transform, "() needs a numeric variable, but ", p$var, " is ",
      modelador_var_type(x), ".")))
  }
  if (isTRUE(row$positive_only[1])) {
    xv <- x[is.finite(x)]
    if (length(xv) && any(xv <= 0)) {
      return(list(ok = FALSE, message = paste0(
        p$transform, "() needs positive values in ", p$var,
        " (", sum(xv <= 0), " value(s) are <= 0).")))
    }
  }
  list(ok = TRUE, message = "")
}
