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
    theme = bslib::bs_theme(version = 4, bootswatch = "pulse"),

    tags$head(
      includeCSS(get_css_path())
    ),


    # --- Logos / header branding -----------------------------------------
    div(id = "logo", bslib::card_image(file = get_logo_path(), fill = FALSE, width = "70px")),
    div(id = "logo2", bslib::card_image(file = get_UOW_path(), fill = FALSE, width = "220px")),

    # --- Main Layout -----------------------------------------------------
    # Application title
    div(tags$h1("MitoClassify", style = "margin-left: 65px;")),
    shinyjs::useShinyjs(), # Use shinyjs to hide and show elements

    #sidebar options
    sidebarLayout(
      sidebarPanel(
        style = "height: 85vh; overflow-y: auto;", # Set the sidebar height and add a scroll bar
        id = "sidebar",

        conditionalPanel(condition = "input.tabselected == 2",
          #insertDataSidebarUI("insert_data")
        ),
        conditionalPanel(
          condition = "input.tabselected == 3",
          #classifySidebarUI("classify")
        ),
        conditionalPanel(
          condition = "input.tabselected == 4",
          #graphSidebarUI("graphs")
        )
      ), #sidebarPanel closing bracket

      mainPanel(id = "main_wrap",
        tabsetPanel(
          type = "tabs",
          id = "tabselected",
          selected = 0, # Default tab selected is 1
          tabPanel("Home", icon = icon("home", lib = "font-awesome"), #display home icon in the tab
                   value = 0,
                   tabsetPanel(
                     id = "home_tab",
                     type = "tabs",
                     tabPanel("About",
                              value = 1,
                              #aboutMainUI("about"),
                     )
                   )
          ),
          tabPanel("Datasets",
                   value = 2,
                   #classifyMainUI("classify"),
          ),
          tabPanel("Graphs & Statistics",
                   value = 4,
                   #graphMainUI("isoform_confidence")
          )

        )
      ) #main panel close bracket
    ) #sidebarLayout close bracket
  ) #fluidPage close bracket
}
