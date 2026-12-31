library(MitoClassify)

options(shiny.maxRequestSize = 3 * 1024^3)

shiny::shinyApp(
  ui = MitoClassify:::app_ui(),
  server = MitoClassify:::app_server
)