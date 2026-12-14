#' Server logic of the application.
#' @keywords internal
modelador_app_server <- function(input, output, session, prefix = '') {
  rv <- shiny::reactiveValues(
    data = NULL,
    data_name = '',
    data_path = NULL,
    data_version = 0L,
    data_snapshots = list(),
    models = list(),
    load_request = NULL
  )
  mod_data_server(paste0(prefix, 'data'), rv)
  mod_lm_server(paste0(prefix, 'lm'), rv)
  mod_glm_server(paste0(prefix, 'glm'), rv)
  mod_auto_server(paste0(prefix, 'auto'), rv)
  mod_compare_server(paste0(prefix, 'compare'), rv)
  invisible(rv)
}
