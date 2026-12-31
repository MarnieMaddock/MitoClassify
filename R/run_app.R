#' Run MitoClassify
#'
#' @param ... Arguments passed to [shiny::runApp()].
#'
#' @export
run_app <- function(...) {
  app <- shiny::shinyApp(
    ui = app_ui(),
    server = app_server
  )
  
  # Allow uploads up to 3 GB
  options(shiny.maxRequestSize = 3 * 1024^3)
  
  shiny::runApp(app, ...)
}

