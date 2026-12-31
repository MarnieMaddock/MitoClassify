#' Application User Interface
#'
#' Defines the UI layout for the MitoClassify app.
#' @import shiny
#' @import bslib
#' @importFrom shinyjs useShinyjs
#' @importFrom fontawesome fa
#' @noRd

# logos/css
# Define helper functions for resource paths ----------------------

get_logo_path <- function() {
  if (file.exists("inst/www/dottori_lab_pentagon.svg")) {
    return("inst/www/dottori_lab_pentagon.svg")  # shinyapps.io
  } else {
    return(system.file("www", "dottori_lab_pentagon.svg", package = "MitoClassify"))  # GitHub / package
  }
}

get_UOW_path <- function() {
  if (file.exists("inst/www/UOW.png")) {
    return("inst/www/UOW.png")  # shinyapps.io
  } else {
    return(system.file("www", "UOW.png", package = "MitoClassify"))
  }
}

get_css_path <- function() {
  if (file.exists("inst/www/style.css")) {
    return("inst/www/style.css")  # shinyapps.io
  } else {
    return(system.file("www", "style.css", package = "MitoClassify"))
  }
}


app_ui <- function() {
  fluidPage(
    theme = bslib::bs_theme(version = 5, bootswatch = "pulse"),

    tags$head(
      includeCSS(get_css_path())
    ),


    # --- Logos / header branding -----------------------------------------
    div(id = "logo", bslib::card_image(file = get_logo_path(), fill = FALSE, width = "70px")),
    div(id = "logo2", bslib::card_image(file = get_UOW_path(), fill = FALSE, width = "220px")),

    # --- Main Layout -----------------------------------------------------
    # Application title
    div(
      id = "app_title",
      tags$div(
        class = "title_text",
        tags$h1("MitoClassify"),
        tags$div(
          class = "app_subtitle",
          "Automated Mitochondrial Morphology Classification"
        )
      )
    ),
    
    shinyjs::useShinyjs(), # Use shinyjs to hide and show elements

    #sidebar options
    sidebarLayout(
      sidebarPanel(
        style = "height: 85vh; overflow-y: auto;", # Set the sidebar height and add a scroll bar
        id = "sidebar",

        conditionalPanel(condition = "input.tabselected == 2",
          insertDataSidebarUI("insert_data")
        ),
        conditionalPanel(
          condition = "input.tabselected == 3",
          classifySidebarUI("classify")
        ),
        conditionalPanel(
          condition = "input.tabselected == 4",
          graphSidebarUI("graphs")
        )
      ), #sidebarPanel closing bracket

      mainPanel(
        id = "main_wrap",
        
        div(
          id = "main_tabs",
          
        tabsetPanel(
          type = "tabs",
          id = "tabselected",
          selected = 0, # Default tab selected is 1
          tabPanel("About", icon = icon("home", lib = "font-awesome"), #display home icon in the tab
                   value = 0,
                   tabsetPanel(
                     id = "home_tab",
                     type = "tabs"
                   )
          ),
          tabPanel("Insert Data",
                   value = 2,
                   insertDataMainUI("insert_data")
          ),
          tabPanel("Classify Data",
                   value = 3,
                   classifyMainUI("classify"),
          ),
          tabPanel("Graphs",
                   value = 4,
                   graphMainUI("graphs")
          )
          )
        )
      ) #main panel close bracket
    ) #sidebarLayout close bracket
  ) #fluidPage close bracket
}
