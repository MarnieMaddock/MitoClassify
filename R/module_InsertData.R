#' Insert Data Sidebar UI
#'
#' Sidebar controls for uploading morphology data and defining metadata.
#' @param id Module namespace ID.
#' @noRd
insertDataSidebarUI <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    
    shiny::h4("Upload morphology data"),
    
    shiny::fileInput(
      ns("ap_file"),
      "AP summary file",
      accept = c(".csv", "text/csv"),
      buttonLabel = "Browse...",
      placeholder = "Select AP_summary.csv"
    ),
    
    shiny::fileInput(
      ns("skeleton_file"),
      "Skeleton summary file",
      accept = c(".csv", "text/csv"),
      buttonLabel = "Browse...",
      placeholder = "Select Skeleton_summary.csv"
    ),
    
    shiny::actionButton(
      ns("load_data"),
      "Load and validate data",
      class = "btn-primary",
      width = "100%"
    ),
    
    shiny::hr(),
    
    # Metadata controls appear once data have been loaded
    shiny::uiOutput(ns("metadata_controls"))
  )
}
#' Insert Data Main UI
#'
#' Displays uploaded data previews, parsed metadata and validation results.
#' @param id Module namespace ID.
#' @noRd
insertDataMainUI <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    
    bslib::navset_card_tab(
      id = ns("insert_data_tabs"),
      
      bslib::nav_panel(
        "AP Data",
        value = "ap",
        shiny::br(),
        shiny::uiOutput(ns("ap_summary")),
        shiny::hr(),
        DT::DTOutput(ns("ap_preview"))
      ),
      
      bslib::nav_panel(
        "Skeleton Data",
        value = "skeleton",
        shiny::br(),
        shiny::uiOutput(ns("skeleton_summary")),
        shiny::hr(),
        DT::DTOutput(ns("skeleton_preview"))
      ),
      
      bslib::nav_panel(
        "Metadata",
        value = "metadata",
        shiny::br(),
        
        shiny::p(
          "Review the extracted metadata before proceeding to classification."
        ),
        
        shiny::uiOutput(ns("metadata_status")),
        shiny::hr(),
        
        shiny::h5("Metadata values"),
        shiny::uiOutput(ns("metadata_values")),
        
        shiny::hr(),
        
        DT::DTOutput(ns("metadata_preview"))
      ),
      
      bslib::nav_panel(
        "Validation",
        value = "validation",
        shiny::br(),
        shiny::uiOutput(ns("validation_results"))
      )
    )
  )
}

#' Insert Data Server
#'
#' Loads, validates and previews mitochondrial morphology input files.
#' Allows experimental metadata to be extracted from image labels using
#' a user-defined regular expression.
#'
#' @param id Module namespace ID.
#' @return Reactive list containing AP data, Skeleton data and parsed metadata.
#' @noRd
insertDataServer <- function(id) {
  
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    ap_data <- shiny::reactiveVal(NULL)
    skeleton_data <- shiny::reactiveVal(NULL)
    parsed_metadata <- shiny::reactiveVal(NULL)
    
    # Standardise image labels so AP and Skeleton data
    # can be matched using a common image identifier
    clean_label <- function(x) {
      x |>
        stringr::str_remove("\\.tiff?$") |>
        stringr::str_remove("-\\d+$")
    }
    # ------------------------------------------------------------------
    # Load morphology files
    # ------------------------------------------------------------------
    
    shiny::observeEvent(input$load_data, {
      
      shiny::req(input$ap_file)
      shiny::req(input$skeleton_file)
      
      shiny::withProgress(
        message = "Loading morphology data...",
        value = 0,
        {
          
          shiny::incProgress(
            0.25,
            detail = "Loading AP data"
          )
          
          ap <- data.table::fread(
            input$ap_file$datapath,
            blank.lines.skip = TRUE,
            showProgress = FALSE
          )
          
          # Convert the first exported Analyze Particles index column
          # into an explicit AP Mito ID column
          if (!"AP Mito ID" %in% names(ap)) {
            
            first_col <- names(ap)[1]
            
            if (
              first_col %in% c("", "V1", "...1") ||
              grepl("^V[0-9]+$", first_col)
            ) {
              names(ap)[1] <- "AP Mito ID"
            }
          }
          
          # Convert AP Mito ID to numeric
          if ("AP Mito ID" %in% names(ap)) {
            ap[["AP Mito ID"]] <- as.numeric(
              ap[["AP Mito ID"]]
            )
          }
          
          shiny::incProgress(
            0.25,
            detail = "Loading Skeleton data"
          )
          
          skeleton <- data.table::fread(
            input$skeleton_file$datapath,
            blank.lines.skip = TRUE,
            showProgress = FALSE
          )
          
          # Convert the first exported Analyze Skeleton index column
          # into an explicit Skeleton ID column
          if (!"Skeleton ID" %in% names(skeleton)) {
            
            first_col <- names(skeleton)[1]
            
            if (
              first_col %in% c("", "V1", "...1") ||
              grepl("^V[0-9]+$", first_col)
            ) {
              names(skeleton)[1] <- "Skeleton ID"
            }
            
            skeleton[["Skeleton ID"]] <- as.numeric(
              skeleton[["Skeleton ID"]]
            )
          }
          
          # Remove rows that contain neither an image label nor a Skeleton ID
          
          empty_ap_rows <-
            (is.na(ap$Label) | trimws(ap$Label) == "") &
            is.na(ap[["Skeleton ID"]])
          
          if (any(empty_ap_rows)) {
            
            message(
              "Removed ",
              sum(empty_ap_rows),
              " empty AP row(s)."
            )
            
            ap <- ap[!empty_ap_rows, ]
          }
          
          
          empty_skeleton_rows <-
            (is.na(skeleton$Label) | trimws(skeleton$Label) == "") &
            is.na(skeleton[["Skeleton ID"]])
          
          if (any(empty_skeleton_rows)) {
            
            message(
              "Removed ",
              sum(empty_skeleton_rows),
              " empty Skeleton row(s)."
            )
            
            skeleton <- skeleton[!empty_skeleton_rows, ]
          }
          shiny::incProgress(
            0.25,
            detail = "Validating input files"
          )
          
          # Basic required-column validation
          shiny::validate(
            shiny::need(
              nrow(ap) > 0,
              "AP_summary.csv is empty."
            ),
            shiny::need(
              nrow(skeleton) > 0,
              "Skeleton_summary.csv is empty."
            ),
            shiny::need(
              "Label" %in% names(ap),
              "AP_summary.csv must contain a 'Label' column."
            ),
            shiny::need(
              "Label" %in% names(skeleton),
              "Skeleton_summary.csv must contain a 'Label' column."
            ),
            shiny::need(
              "Skeleton ID" %in% names(ap),
              "AP_summary.csv must contain a 'Skeleton ID' column."
            ),
            shiny::need(
              "Skeleton ID" %in% names(skeleton),
              "Skeleton_summary.csv must contain a 'Skeleton ID' column."
            )
          )

          # Create a common image identifier for matching AP and Skeleton results
          ap[["Image_ID"]] <- clean_label(ap[["Label"]])
          skeleton[["Image_ID"]] <- clean_label(skeleton[["Label"]])
          
          ap_data(ap)
          skeleton_data(skeleton)
          
          
          # Clear previous metadata if new files are loaded
          parsed_metadata(NULL)
          
          shiny::incProgress(
            0.25,
            detail = "Preparing previews"
          )
        }
      )
    })
    
    
    # ------------------------------------------------------------------
    # Generate representative labels for AI prompt
    # ------------------------------------------------------------------
    
    example_labels <- shiny::reactive({
      
      shiny::req(ap_data())
      
      labels <- unique(ap_data()$Label)
      labels <- labels[!is.na(labels)]
      
      # Select up to 10 labels distributed across the dataset
      if (length(labels) > 10) {
        idx <- unique(
          round(
            seq(
              from = 1,
              to = length(labels),
              length.out = 10
            )
          )
        )
        
        labels <- labels[idx]
      }
      
      labels
    })
    
    
    # ------------------------------------------------------------------
    # Dynamically create metadata controls
    # ------------------------------------------------------------------
    
    output$metadata_controls <- shiny::renderUI({
      
      shiny::req(ap_data())
      
      labels_text <- paste(
        paste0("- ", example_labels()),
        collapse = "\n"
      )
      
      ai_prompt <- paste0(
        "I have image labels containing experimental metadata. ",
        "Below are representative labels from my dataset:\n\n",
        labels_text,
        "\n\n",
        "Please create an R-compatible regular expression that extracts ",
        "the experimental metadata from these labels using capture groups. ",
        "Each metadata field should have its own capture group.\n\n",
        "The regular expression must match the complete label and should ",
        "work across all labels that follow this naming convention. ",
        "Do not include separators in the captured values.\n\n",
        "Return exactly two lines:\n",
        "Regex: <regular expression>\n",
        "Columns: <comma-separated names of the capture groups in order>"
      )
      
      shiny::tagList(
        
        shiny::h4("Extract experimental metadata"),
        
        shiny::p(
          "MitoClassify extracts experimental information from the ",
          "Label column using a regular expression. Each capture group ",
          "in the regular expression becomes a metadata column."
        ),
        
        bslib::accordion(
          bslib::accordion_panel(
            "Need help creating a regular expression?",
            
            shiny::p(
              "Copy the prompt below into an AI assistant, then paste ",
              "the returned regular expression and column names into ",
              "the fields below."
            ),
            
            shiny::textAreaInput(
              ns("ai_prompt"),
              "Suggested prompt",
              value = ai_prompt,
              width = "100%",
              height = "300px"
            )
          )
        ),
        
        shiny::textInput(
          ns("metadata_regex"),
          "Regular expression",
          placeholder = "^([^_]+)_([^_]+)_([^_]+)_([^_]+)$"
        ),
        
        shiny::helpText(
          "Each capture group in parentheses will become one metadata column."
        ),
        
        shiny::textInput(
          ns("metadata_names"),
          "Metadata column names",
          placeholder = "CellType, CellLine, Condition, Replicate"
        ),
        
        shiny::helpText(
          "Enter one column name for each capture group, separated by commas."
        ),
        
        shiny::actionButton(
          ns("preview_metadata"),
          "Preview metadata extraction",
          class = "btn-secondary",
          width = "100%"
        )
      )
    })
    
    
    # ------------------------------------------------------------------
    # Parse metadata using user-provided regex
    # ------------------------------------------------------------------
    
    shiny::observeEvent(input$preview_metadata, {
      
      shiny::req(ap_data())
      shiny::req(input$metadata_regex)
      shiny::req(input$metadata_names)

      labels <- unique(ap_data()$Label)
      
      # Clean user-defined column names
      metadata_names <- trimws(
        unlist(
          strsplit(
            input$metadata_names,
            ",",
            fixed = TRUE
          )
        )
      )
      
      metadata_names <- metadata_names[
        nzchar(metadata_names)
      ]
      
      # Apply regex
      matches <- tryCatch(
        stringr::str_match(
          labels,
          input$metadata_regex
        ),
        error = function(e) {
          shiny::showNotification(
            paste(
              "Invalid regular expression:",
              e$message
            ),
            type = "error"
          )
          
          return(NULL)
        }
      )
      
      shiny::req(matches)
      
      # First column is the complete match.
      # Remaining columns are capture groups.
      n_capture_groups <- ncol(matches) - 1
      
      if (length(metadata_names) != n_capture_groups) {
        
        shiny::showNotification(
          paste0(
            "The regular expression contains ",
            n_capture_groups,
            " capture group(s), but ",
            length(metadata_names),
            " metadata column name(s) were provided."
          ),
          type = "error",
          duration = NULL
        )
        
        return()
      }
      
      if (anyDuplicated(metadata_names)) {
        
        shiny::showNotification(
          "Metadata column names must be unique.",
          type = "error"
        )
        
        return()
      }
      
      # Build metadata table
      metadata <- data.table::data.table(
        Label = labels
      )
      
      captured <- as.data.frame(
        matches[, -1, drop = FALSE],
        stringsAsFactors = FALSE
      )
      
      names(captured) <- metadata_names
      
      metadata <- cbind(
        metadata,
        captured
      )
      
      # Record whether the complete label matched the regex
      metadata$Regex_Match <- !is.na(matches[, 1])
      
      parsed_metadata(
        data.table::as.data.table(metadata)
      )
      # Switch to Metadata tab
      bslib::nav_select(
        id = "insert_data_tabs",
        selected = "metadata",
        session = session
      )
      
    })
    
    
    # ------------------------------------------------------------------
    # Dataset summaries
    # ------------------------------------------------------------------
    
    output$ap_summary <- shiny::renderUI({
      
      shiny::req(ap_data())
      
      dat <- ap_data()
      
      shiny::tags$div(
        shiny::strong(
          format(
            nrow(dat),
            big.mark = ","
          )
        ),
        " mitochondria loaded across ",
        shiny::strong(ncol(dat)),
        " columns and ",
        shiny::strong(
          format(
            data.table::uniqueN(dat$Label),
            big.mark = ","
          )
        ),
        " images."
      )
    })
    
    
    output$skeleton_summary <- shiny::renderUI({
      
      shiny::req(skeleton_data())
      
      dat <- skeleton_data()
      
      shiny::tags$div(
        shiny::strong(
          format(
            nrow(dat),
            big.mark = ","
          )
        ),
        " skeleton records loaded across ",
        shiny::strong(ncol(dat)),
        " columns and ",
        shiny::strong(
          format(
            data.table::uniqueN(dat$Label),
            big.mark = ","
          )
        ),
        " images."
      )
    })
    
    
    # ------------------------------------------------------------------
    # Data previews
    # ------------------------------------------------------------------
    
    output$ap_preview <- DT::renderDT({
      
      shiny::req(ap_data())
      
      DT::datatable(
        head(ap_data(), 100),
        options = list(
          scrollX = TRUE,
          pageLength = 10
        ),
        rownames = FALSE
      )
    })
    
    
    output$skeleton_preview <- DT::renderDT({
      
      shiny::req(skeleton_data())
      
      DT::datatable(
        head(skeleton_data(), 100),
        options = list(
          scrollX = TRUE,
          pageLength = 10
        ),
        rownames = FALSE
      )
    })
    
    
    # ------------------------------------------------------------------
    # Metadata preview
    # ------------------------------------------------------------------
    
    output$metadata_preview <- DT::renderDT({
      
      shiny::req(parsed_metadata())
      
      DT::datatable(
        parsed_metadata(),
        options = list(
          scrollX = TRUE,
          pageLength = 10
        ),
        rownames = FALSE
      )
    })
    
    
    # ------------------------------------------------------------------
    # Metadata extraction status
    # ------------------------------------------------------------------
    
    output$metadata_status <- shiny::renderUI({
      
      shiny::req(parsed_metadata())
      
      metadata <- parsed_metadata()
      
      n_total <- nrow(metadata)
      n_matched <- sum(metadata$Regex_Match)
      n_failed <- n_total - n_matched
      
      if (n_failed == 0) {
        
        shiny::tags$div(
          class = "alert alert-success",
          
          shiny::strong("Metadata extraction successful. "),
          
          paste0(
            "All ",
            format(n_total, big.mark = ","),
            " unique image labels matched the regular expression."
          )
        )
        
      } else {
        
        failed_labels <- metadata$Label[!metadata$Regex_Match]
        
        shiny::tags$div(
          class = "alert alert-danger",
          
          shiny::strong("Metadata extraction incomplete. "),
          
          paste0(
            format(n_failed, big.mark = ","),
            " of ",
            format(n_total, big.mark = ","),
            " unique image labels did not match the regular expression."
          ),
          
          shiny::tags$details(
            style = "margin-top: 10px;",
            
            shiny::tags$summary(
              style = "cursor: pointer; font-weight: 600;",
              paste0(
                "Show unmatched labels (",
                format(n_failed, big.mark = ","),
                ")"
              )
            ),
            
            shiny::tags$div(
              style = "
          max-height: 250px;
          overflow-y: auto;
          margin-top: 8px;
          font-family: monospace;
          font-size: 0.9em;
        ",
              
              shiny::tags$ul(
                lapply(
                  failed_labels,
                  function(x) shiny::tags$li(x)
                )
              )
            )
          )
        )
      }
    })
    
    # ------------------------------------------------------------------
    # Unique metadata values
    # ------------------------------------------------------------------
    
    output$metadata_values <- shiny::renderUI({
      
      shiny::req(parsed_metadata())
      
      metadata <- parsed_metadata()
      
      # User-defined metadata columns only
      metadata_cols <- setdiff(
        names(metadata),
        c("Label", "Regex_Match")
      )
      
      shiny::tagList(
        lapply(
          metadata_cols,
          function(col) {
            
            values <- sort(
              unique(
                metadata[[col]][
                  !is.na(metadata[[col]]) &
                    nzchar(metadata[[col]])
                ]
              )
            )
            
            shiny::tags$details(
              style = "
            margin-bottom: 8px;
            border: 1px solid #ddd;
            border-radius: 5px;
            padding: 8px 10px;
          ",
              
              shiny::tags$summary(
                style = "
              cursor: pointer;
              font-weight: 600;
            ",
                paste0(
                  col,
                  " (",
                  length(values),
                  " unique value",
                  if (length(values) == 1) "" else "s",
                  ")"
                )
              ),
              
              shiny::tags$div(
                style = "margin-top: 8px;",
                
                if (length(values) == 0) {
                  
                  shiny::em("No values extracted.")
                  
                } else {
                  
                  shiny::tags$ul(
                    style = "margin-bottom: 0;",
                    lapply(
                      values,
                      function(x) shiny::tags$li(x)
                    )
                  )
                }
              )
            )
          }
        )
      )
    })
    # ------------------------------------------------------------------
    # Input validation summary
    # ------------------------------------------------------------------
    
    output$validation_results <- shiny::renderUI({
      
      shiny::req(ap_data())
      shiny::req(skeleton_data())
      
      ap <- ap_data()
      sk <- skeleton_data()
      
      # --------------------------------------------------------------
      # Basic checks
      # --------------------------------------------------------------
      
      ap_has_rows <- nrow(ap) > 0
      sk_has_rows <- nrow(sk) > 0
      
      ap_has_label <- "Label" %in% names(ap)
      sk_has_label <- "Label" %in% names(sk)
      
      ap_has_skel_id <- "Skeleton ID" %in% names(ap)
      sk_has_skel_id <- "Skeleton ID" %in% names(sk)
      
      
      # --------------------------------------------------------------
      # Image-label checks
      # --------------------------------------------------------------
      
      ap_labels <- if (ap_has_label) {
        unique(ap$Image_ID)
      } else {
        character(0)
      }
      
      sk_labels <- if (sk_has_label) {
        unique(sk$Image_ID)
      } else {
        character(0)
      }
      
      labels_match <- setequal(
        ap_labels,
        sk_labels
      )
      
      ap_only_labels <- setdiff(
        ap_labels,
        sk_labels
      )
      
      sk_only_labels <- setdiff(
        sk_labels,
        ap_labels
      )
      
      
      # --------------------------------------------------------------
      # Skeleton-key checks
      # --------------------------------------------------------------
      
      if (
        ap_has_skel_id &&
        sk_has_skel_id &&
        "Image_ID" %in% names(ap) &&
        "Image_ID" %in% names(sk)
      ) {
        
        ap_keys <- paste(
          ap$Image_ID,
          ap[["Skeleton ID"]],
          sep = "___"
        )
        
        sk_keys <- paste(
          sk$Image_ID,
          sk[["Skeleton ID"]],
          sep = "___"
        )
        
        missing_ap_idx <- !ap_keys %in% sk_keys
        
        all_ap_skeletons_found <- !any(missing_ap_idx)
        
        missing_ap_keys <- unique(
          data.frame(
            Image_ID = ap$Image_ID[missing_ap_idx],
            Skeleton_ID = ap[["Skeleton ID"]][missing_ap_idx],
            stringsAsFactors = FALSE
          )
        )
        
        duplicated_sk_idx <-
          duplicated(sk_keys) |
          duplicated(sk_keys, fromLast = TRUE)
        
        skeleton_keys_unique <- !any(duplicated_sk_idx)
        
        duplicated_sk_keys <- unique(
          data.frame(
            Image_ID = sk$Image_ID[duplicated_sk_idx],
            Skeleton_ID = sk[["Skeleton ID"]][duplicated_sk_idx],
            stringsAsFactors = FALSE
          )
        )
        
      } else {
        
        all_ap_skeletons_found <- FALSE
        skeleton_keys_unique <- FALSE
        
        missing_ap_keys <- data.frame()
        duplicated_sk_keys <- data.frame()
      }
      
      
      # --------------------------------------------------------------
      # Metadata validation
      # --------------------------------------------------------------
      
      metadata_valid <-
        !is.null(parsed_metadata()) &&
        all(parsed_metadata()$Regex_Match)
      
      if (!is.null(parsed_metadata())) {
        
        metadata <- parsed_metadata()
        
        failed_metadata_labels <- metadata$Label[
          !metadata$Regex_Match
        ]
        
      } else {
        
        failed_metadata_labels <- character(0)
      }
      
      
      # --------------------------------------------------------------
      # Overall status
      # --------------------------------------------------------------
      
      all_valid <- all(
        ap_has_rows,
        sk_has_rows,
        ap_has_label,
        sk_has_label,
        ap_has_skel_id,
        sk_has_skel_id,
        all_ap_skeletons_found,
        skeleton_keys_unique,
        labels_match,
        metadata_valid
      )
      
      
      # --------------------------------------------------------------
      # Helper for expandable diagnostics
      # --------------------------------------------------------------
      
      validation_item <- function(ok, title, content) {
        
        shiny::tags$details(
          style = paste(
            "margin-bottom: 8px;",
            "padding: 8px 10px;",
            "border: 1px solid #ddd;",
            "border-radius: 5px;"
          ),
          
          shiny::tags$summary(
            style = "cursor: pointer;",
            
            shiny::tags$span(
              style = "font-weight: 600;",
              if (ok) "✓ " else "✗ ",
              title
            )
          ),
          
          shiny::tags$div(
            style = "margin-top: 8px;",
            content
          )
        )
      }
      
      
      # --------------------------------------------------------------
      # Helper for long diagnostic lists
      # --------------------------------------------------------------
      
      scroll_list <- function(x) {
        
        if (length(x) == 0) {
          return(
            shiny::em("None.")
          )
        }
        
        shiny::tags$div(
          style = paste(
            "max-height: 250px;",
            "overflow-y: auto;",
            "font-family: monospace;",
            "font-size: 0.9em;"
          ),
          
          shiny::tags$ul(
            lapply(
              x,
              function(value) shiny::tags$li(value)
            )
          )
        )
      }
      
      
      # --------------------------------------------------------------
      # Build validation UI
      # --------------------------------------------------------------
      
      shiny::tagList(
        
        validation_item(
          ap_has_rows,
          "AP file contains data",
          shiny::p(
            format(nrow(ap), big.mark = ","),
            " mitochondrial records loaded."
          )
        ),
        
        
        validation_item(
          sk_has_rows,
          "Skeleton file contains data",
          shiny::p(
            format(nrow(sk), big.mark = ","),
            " skeleton records loaded."
          )
        ),
        
        
        validation_item(
          ap_has_label,
          "AP file contains Label column",
          
          if (ap_has_label) {
            
            shiny::p(
              format(
                data.table::uniqueN(ap$Label),
                big.mark = ","
              ),
              " unique AP image labels found."
            )
            
          } else {
            
            shiny::tagList(
              shiny::p("Label column is missing."),
              shiny::strong("Columns present:"),
              scroll_list(names(ap))
            )
          }
        ),
        
        
        validation_item(
          sk_has_label,
          "Skeleton file contains Label column",
          
          if (sk_has_label) {
            
            shiny::p(
              format(
                data.table::uniqueN(sk$Label),
                big.mark = ","
              ),
              " unique Skeleton image labels found."
            )
            
          } else {
            
            shiny::tagList(
              shiny::p("Label column is missing."),
              shiny::strong("Columns present:"),
              scroll_list(names(sk))
            )
          }
        ),
        
        
        validation_item(
          ap_has_skel_id,
          "AP file contains Skeleton ID column",
          
          if (ap_has_skel_id) {
            
            shiny::tagList(
              shiny::p(
                format(
                  sum(is.na(ap[["Skeleton ID"]])),
                  big.mark = ","
                ),
                " missing Skeleton ID values."
              )
            )
            
          } else {
            
            shiny::tagList(
              shiny::p("Skeleton ID column is missing."),
              shiny::strong("Columns present:"),
              scroll_list(names(ap))
            )
          }
        ),
        
        
        validation_item(
          sk_has_skel_id,
          "Skeleton file contains Skeleton ID column",
          
          if (sk_has_skel_id) {
            
            shiny::tagList(
              shiny::p(
                format(
                  sum(is.na(sk[["Skeleton ID"]])),
                  big.mark = ","
                ),
                " missing Skeleton ID values."
              )
            )
            
          } else {
            
            shiny::tagList(
              shiny::p("Skeleton ID column is missing."),
              shiny::strong("Columns present:"),
              scroll_list(names(sk))
            )
          }
        ),
        
        
        validation_item(
          labels_match,
          "AP and Skeleton files contain matching image labels",
          
          if (labels_match) {
            
            shiny::p(
              format(length(ap_labels), big.mark = ","),
              " image IDs are present in both files."
            )
            
          } else {
            
            shiny::tagList(
              
              shiny::strong(
                paste0(
                  "Present in AP but missing from Skeleton (",
                  length(ap_only_labels),
                  ")"
                )
              ),
              
              scroll_list(ap_only_labels),
              
              shiny::br(),
              
              shiny::strong(
                paste0(
                  "Present in Skeleton but missing from AP (",
                  length(sk_only_labels),
                  ")"
                )
              ),
              
              scroll_list(sk_only_labels)
            )
          }
        ),
        
        
        validation_item(
          skeleton_keys_unique,
          "Skeleton IDs are unique within each image",
          
          if (skeleton_keys_unique) {
            
            shiny::p(
              "No duplicate Image ID + Skeleton ID combinations were detected."
            )
            
          } else {
            
            shiny::tagList(
              
              shiny::p(
                format(
                  nrow(duplicated_sk_keys),
                  big.mark = ","
                ),
                " duplicated Image ID + Skeleton ID combinations were detected."
              ),
              
              scroll_list(
                paste(
                  duplicated_sk_keys$Image_ID,
                  "| Skeleton ID:",
                  duplicated_sk_keys$Skeleton_ID
                )
              )
            )
          }
        ),
        
        
        validation_item(
          all_ap_skeletons_found,
          "All mitochondria are matched to Skeleton measurements",
          
          if (all_ap_skeletons_found) {
            
            shiny::p(
              "Every AP mitochondrion has a corresponding Skeleton measurement."
            )
            
          } else {
            
            shiny::tagList(
              
              shiny::p(
                format(
                  nrow(missing_ap_keys),
                  big.mark = ","
                ),
                " AP mitochondria could not be matched to a Skeleton record."
              ),
              
              scroll_list(
                paste(
                  missing_ap_keys$Image_ID,
                  "| Skeleton ID:",
                  missing_ap_keys$Skeleton_ID
                )
              )
            )
          }
        ),
        
        
        validation_item(
          metadata_valid,
          "Metadata successfully extracted from all image labels",
          
          if (is.null(parsed_metadata())) {
            
            shiny::p(
              "Metadata extraction has not yet been run."
            )
            
          } else if (metadata_valid) {
            
            shiny::p(
              "All ",
              format(
                nrow(parsed_metadata()),
                big.mark = ","
              ),
              " unique image labels matched the regular expression."
            )
            
          } else {
            
            shiny::tagList(
              
              shiny::p(
                format(
                  length(failed_metadata_labels),
                  big.mark = ","
                ),
                " image labels did not match the regular expression."
              ),
              
              scroll_list(
                failed_metadata_labels
              )
            )
          }
        ),
        
        
        if (all_valid) {
          
          shiny::tagList(
            
            shiny::hr(),
            
            shiny::tags$div(
              class = "alert alert-success",
              
              shiny::strong(
                "All validation checks passed."
              )
            ),
            
            shiny::actionButton(
              session$ns("go_classify"),
              "Proceed to the Classify Data Tab",
              class = "btn-primary",
              width = "100%"
            )
          )
        }
      )
    })
    
    go_classify <- shiny::eventReactive(
      input$go_classify,
      TRUE
    )
    
    return(
      list(
        data = shiny::reactive({
          list(
            ap = ap_data(),
            skeleton = skeleton_data(),
            metadata = parsed_metadata()
          )
        }),
        
        go_classify = go_classify
      )
    )
  })
}