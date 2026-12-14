#' Bootstrap theme used by the application.
#' @keywords internal
modelador_theme <- function() {
  bslib::bs_theme(
    version = 5,
    bootswatch = 'flatly',
    bg = '#ffffff',
    fg = '#1f2933',
    primary = '#2c7fb8',
    success = '#2a9d8f',
    warning = '#e9c46a',
    danger = '#e76f51',
    base_font_size = '0.94rem'
  )
}

#' User interface of the application.
#' @keywords internal
modelador_app_ui <- function(prefix = '') {
  shiny::tagList(
    shiny::tags$head(
      shiny::tags$link(rel = 'stylesheet', type = 'text/css', href = 'modelador/modelador.css'),
      shiny::tags$script(src = 'modelador/sortable.min.js'),
      shiny::tags$script(src = 'modelador/modelador.js')
    ),
    bslib::page_navbar(
      title = 'modelador',
      theme = modelador_theme(),
      bslib::nav_panel('Data', mod_data_ui(paste0(prefix, 'data'))),
      bslib::nav_panel('Linear regression', mod_lm_ui(paste0(prefix, 'lm'))),
      bslib::nav_panel('GLM', mod_glm_ui(paste0(prefix, 'glm'))),
      bslib::nav_panel('Auto / Modify', mod_auto_ui(paste0(prefix, 'auto'))),
      bslib::nav_panel('Comparison & assumptions', mod_compare_ui(paste0(prefix, 'compare')))
    )
  )
}
