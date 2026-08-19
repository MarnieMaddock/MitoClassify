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
  
  shiny::runApp(app, ...)
}