#' Classify Data Sidebar UI
#'
#' @param id Module namespace ID.
#' @noRd
classifySidebarUI <- function(id) {
  
  ns <- shiny::NS(id)
  
  shiny::tagList(
    
    shiny::h4("Select Classifier"),
    
    shiny::radioButtons(
      ns("model_type"),
      label = NULL,
      choices = c(
        "Neuron" = "neuron",
        "Fibroblast" = "fibroblast"
      ),
      selected = "neuron"
    ),
    
    shiny::uiOutput(ns("model_description")),
    
    shiny::hr(),
    
    shiny::actionButton(
      ns("run_classification"),
      "Classify Mitochondria",
      class = "btn-primary",
      width = "100%"
    ),
    
    shiny::br(),
    shiny::br(),
    
    shiny::uiOutput(ns("classification_status")),
    
    shiny::uiOutput(ns("range_warning")),
    
    shiny::uiOutput(ns("download_ui"))
  )
}
#' Classify Data Main UI
#'
#' @param id Module namespace ID.
#' @noRd
classifyMainUI <- function(id) {
  
  ns <- shiny::NS(id)
  
  shiny::tagList(
    
    bslib::navset_card_tab(
      
      # ==========================================================
      # VALIDATION TAB
      # ==========================================================
      
      bslib::nav_panel(
        "Validation",
        
        shiny::br(),
        
        # --------------------------------------------------------
        # Classifier applicability heading + help
        # --------------------------------------------------------
        
        shiny::div(
          style = paste(
            "display: flex;",
            "align-items: center;",
            "gap: 8px;",
            "margin-bottom: 10px;"
          ),
          
          shiny::h5(
            "Classifier Applicability",
            style = "margin-bottom: 0;"
          ),
          
          bslib::popover(
            shiny::span(
              shiny::icon("circle-info"),
              style = "cursor: pointer; color: #26788E;"
            ),
            
            title = "About classifier applicability",
            
            shiny::p(
              shiny::strong("Feature-range check")
            ),
            
            shiny::p(
              "The classifier was trained on mitochondria spanning a defined range of ",
              "geometric measurements. An out-of-range value means that at least one ",
              "measurement for a mitochondrion falls outside the minimum or maximum ",
              "observed in the training dataset."
            ),
            
            shiny::p(
              "The classifier will still return a prediction, but an out-of-range value ",
              "indicates that the model is being applied to a feature value that was not ",
              "represented during training. A small proportion of out-of-range mitochondria ",
              "is not necessarily problematic and may reflect natural biological variation. ",
              "However, if a large proportion of mitochondria, or multiple predictors, fall ",
              "outside the training range, the new dataset may differ substantially from ",
              "the training data and predictions should be interpreted cautiously."
            ),
            
            shiny::p(
              shiny::strong("Multivariate applicability-domain check")
            ),
            
            shiny::p(
              "The feature-range check considers each morphology measurement independently. ",
              "However, a mitochondrion may fall within the observed range for every individual ",
              "measurement while still having an unusual combination of features that was not ",
              "well represented during model training."
            ),
            
            shiny::p(
              "The multivariate applicability-domain check therefore evaluates all morphology ",
              "measurements together using Mahalanobis distance in the preprocessed feature ",
              "space. The 95th- and 99th-percentile thresholds are defined empirically from ",
              "Mahalanobis distances observed in the classifier training dataset."
            ),
            
            shiny::p(
              style = "margin-bottom: 0;",
              "Together, these checks assess whether the classifier is being applied to ",
              "mitochondria that are reasonably represented by its training data. Neither ",
              "check determines whether an individual prediction is correct or incorrect, ",
              "but substantial divergence from the training data indicates that classification ",
              "results should be interpreted with greater caution."
            ),
            
            placement = "right"
          )
        ),
        
        shiny::uiOutput(
          ns("applicability_summary")
        ),
        
        shiny::uiOutput(
          ns("range_details_ui")
        )
      ),
      
      
      # ==========================================================
      # RESULTS TAB
      # ==========================================================
      
      bslib::nav_panel(
        "Results",
        
        shiny::br(),
        
        # --------------------------------------------------------
        # Classification summary
        # --------------------------------------------------------
        
        shiny::h5("Classification Summary"),
        
        shiny::uiOutput(
          ns("classification_summary")
        ),
        
        shiny::hr(),
        
        # --------------------------------------------------------
        # Classified data
        # --------------------------------------------------------
        
        shiny::h5("Classified Mitochondrial Morphology"),
        
        DT::DTOutput(
          ns("classified_preview")
        )
      )
    )
  )
}


#' Classify Data Server
#'
#' @param id Module namespace ID.
#' @param data Reactive data returned by insertDataServer().
#' @return Reactive classified dataset.
#' @noRd
classifyServer <- function(id, data) {
  
  shiny::moduleServer(id, function(input, output, session) {
    
    # Ensure model dependencies are available
    requireNamespace("caret", quietly = TRUE)
    requireNamespace("e1071", quietly = TRUE)
    
    classified_data <- shiny::reactiveVal(NULL)
    range_qc <- shiny::reactiveVal(NULL)
    applicability_qc <- shiny::reactiveVal(NULL)
    
    
    # ------------------------------------------------------------
    # Model description
    # ------------------------------------------------------------
    
    output$model_description <- shiny::renderUI({
      
      if (input$model_type == "neuron") {
        
        shiny::helpText(
          "Classifies sensory neuron mitochondria as punctate, swollen, ",
          "short rod or long rod."
        )
        
      } else {
        
        shiny::helpText(
          "Classifies fibroblast mitochondria as punctate, swollen, ",
          "rod or network."
        )
      }
    })
    
    
    # ------------------------------------------------------------
    # Helper: locate packaged model
    # ------------------------------------------------------------
    
    get_model_path <- function(model_type) {
      
      model_name <- if (model_type == "neuron") {
        "neuron_SVM.rds"
      } else {
        "fibroblast_SVM.rds"
      }
      
      # Installed/package mode
      path <- system.file(
        "models",
        model_name,
        package = "MitoClassify"
      )
      
      # Development/source-tree fallback
      if (!nzchar(path) || !file.exists(path)) {
        path <- file.path(
          "inst",
          "models",
          model_name
        )
      }
      
      path
    }
    
    
    # ------------------------------------------------------------
    # Helper: check predictor ranges
    # ------------------------------------------------------------
    
    check_training_range <- function(new_data, bundle) {
      
      predictors <- bundle$predictors
      ranges <- bundle$training_ranges
      
      outside <- matrix(
        FALSE,
        nrow = nrow(new_data),
        ncol = length(predictors),
        dimnames = list(NULL, predictors)
      )
      
      for (p in predictors) {
        
        lower <- ranges$Min[
          ranges$Predictor == p
        ]
        
        upper <- ranges$Max[
          ranges$Predictor == p
        ]
        
        outside[, p] <-
          !is.na(new_data[[p]]) &
          (
            new_data[[p]] < lower |
              new_data[[p]] > upper
          )
      }
      
      row_flag <- rowSums(outside) > 0
      n_features_outside <- rowSums(outside)
      
      feature_summary <- data.frame(
        Feature = predictors,
        N_Outside = colSums(outside),
        Percent_Outside = 100 * colMeans(outside),
        stringsAsFactors = FALSE
      )
      
      list(
        outside_matrix = outside,
        row_flag = row_flag,
        n_features_outside = n_features_outside,
        percent_rows_outside = 100 * mean(row_flag),
        feature_summary = feature_summary
      )
    }
    
    # ------------------------------------------------------------
    # Helper: multivariate applicability-domain check
    # ------------------------------------------------------------
    
    check_applicability_domain <- function(prediction_data, bundle) {
      
      ad <- bundle$ad_reference
      
      md2 <- stats::mahalanobis(
        prediction_data,
        center = ad$center,
        cov = ad$covariance
      )
      
      outside_95 <- md2 > ad$cutoff_95
      outside_99 <- md2 > ad$cutoff_99
      
      list(
        mahalanobis_distance = md2,
        outside_95 = outside_95,
        outside_99 = outside_99,
        percent_outside_95 = 100 * mean(outside_95),
        percent_outside_99 = 100 * mean(outside_99)
      )
    }
    
    # ------------------------------------------------------------
    # Run classification
    # ------------------------------------------------------------
    
    shiny::observeEvent(input$run_classification, {
      
      shiny::req(data())
      
      dat <- data()
      
      shiny::req(dat$ap)
      shiny::req(dat$skeleton)
      shiny::req(dat$metadata)
      
      classified_data(NULL)
      range_qc(NULL)
      applicability_qc(NULL)
      
      shiny::withProgress(
        message = "Classifying mitochondria...",
        value = 0,
        {
          
          # ------------------------------------------------------
          # Load model bundle
          # ------------------------------------------------------
          
          shiny::incProgress(
            0.1,
            detail = "Loading classifier"
          )
          
          model_path <- get_model_path(
            input$model_type
          )
          
          shiny::validate(
            shiny::need(
              file.exists(model_path),
              "The selected classifier could not be found."
            )
          )
          
          bundle <- readRDS(model_path)
          
          
          # ------------------------------------------------------
          # Prepare AP and Skeleton data
          # ------------------------------------------------------
          
          shiny::incProgress(
            0.15,
            detail = "Preparing measurements"
          )
          
          ap <- as.data.frame(dat$ap)
          skeleton <- as.data.frame(dat$skeleton)
          metadata <- as.data.frame(dat$metadata)
          
          
          # Skeleton results need a common Image_ID
          shiny::validate(
            shiny::need(
              "Image_ID" %in% names(ap),
              "AP data do not contain Image_ID."
            ),
            shiny::need(
              "Image_ID" %in% names(skeleton),
              "Skeleton data do not contain Image_ID."
            ),
            shiny::need(
              "Skeleton ID" %in% names(ap),
              "AP data do not contain Skeleton ID."
            ),
            shiny::need(
              "Skeleton ID" %in% names(skeleton),
              "Skeleton data do not contain Skeleton ID."
            )
          )
          
          
          # ------------------------------------------------------
          # Merge AP and skeleton measurements
          # ------------------------------------------------------
          
          shiny::incProgress(
            0.15,
            detail = "Matching skeleton measurements"
          )
          
          combined <- merge(
            ap,
            skeleton,
            by = c(
              "Image_ID",
              "Skeleton ID"
            ),
            all.x = TRUE,
            suffixes = c("", "_Skeleton"),
            sort = FALSE
          )
          
          
          # ------------------------------------------------------
          # Add user-defined metadata
          # ------------------------------------------------------
          
          shiny::incProgress(
            0.1,
            detail = "Adding metadata"
          )
          
          combined <- merge(
            combined,
            metadata,
            by = "Label",
            all.x = TRUE,
            suffixes = c("", "_Metadata"),
            sort = FALSE
          )
          
          
          # ------------------------------------------------------
          # Convert names to same R-safe format used in training
          # ------------------------------------------------------
          
          names(combined) <- make.names(
            names(combined),
            unique = TRUE
          )
          
          
          # ------------------------------------------------------
          # Check required model predictors
          # ------------------------------------------------------
          
          missing_predictors <- setdiff(
            bundle$predictors,
            names(combined)
          )
          
          shiny::validate(
            shiny::need(
              length(missing_predictors) == 0,
              paste0(
                "The following measurements required by the selected ",
                "classifier are missing: ",
                paste(
                  missing_predictors,
                  collapse = ", "
                )
              )
            )
          )
          
          
          # ------------------------------------------------------
          # Select exact model predictors
          # ------------------------------------------------------
          
          raw_predictors <- combined[
            ,
            bundle$predictors,
            drop = FALSE
          ]
          
          
          # ------------------------------------------------------
          # Identify rows containing missing predictor values
          # ------------------------------------------------------
          
          complete_idx <- complete.cases(
            raw_predictors
          )
          
          
          # ------------------------------------------------------
          # Training-range quality control
          # ------------------------------------------------------
          
          shiny::incProgress(
            0.15,
            detail = "Checking classifier applicability"
          )
          
          qc <- check_training_range(
            raw_predictors,
            bundle
          )
          
          range_qc(qc)
          
          
          # ------------------------------------------------------
          # Apply saved preprocessing
          # ------------------------------------------------------
          
          shiny::incProgress(
            0.15,
            detail = "Applying model preprocessing"
          )
          
          prediction_data <- raw_predictors[
            complete_idx,
            ,
            drop = FALSE
          ]
          
          if (!is.null(bundle$preProc)) {
            
            prediction_data <- stats::predict(
              bundle$preProc,
              newdata = prediction_data
            )
          }
          
          # ------------------------------------------------------
          # Multivariate applicability-domain quality control
          # ------------------------------------------------------
          
          ad_qc <- check_applicability_domain(
            prediction_data,
            bundle
          )
          
          applicability_qc(ad_qc)
          
          # ------------------------------------------------------
          # Generate morphology predictions
          # ------------------------------------------------------
          
          shiny::incProgress(
            0.15,
            detail = "Predicting morphology"
          )
          
          predictions <- stats::predict(
            bundle$model,
            newdata = prediction_data
          )
          
          combined$Predicted_Morphology <- NA_character_
          
          combined$Predicted_Morphology[
            complete_idx
          ] <- as.character(predictions)
          
          
          # ------------------------------------------------------
          # Human-readable morphology names
          # ------------------------------------------------------
          
          morphology_names <- if (
            input$model_type == "neuron"
          ) {
            
            c(
              p = "Punctate",
              s = "Swollen",
              r = "Short rod",
              e = "Long rod"
            )
            
          } else {
            
            c(
              p = "Punctate",
              s = "Swollen",
              r = "Rod",
              n = "Network"
            )
          }
          
          combined$Predicted_Morphology <-
            unname(
              morphology_names[
                combined$Predicted_Morphology
              ]
            )
          
          
          # ------------------------------------------------------
          # Remove unnecessary columns from public output
          # ------------------------------------------------------
          # Create final classification output
          # ------------------------------------------------------
          
          # Metadata columns defined by the user during data import
          metadata_cols <- setdiff(
            names(metadata),
            c("Label", "Regex_Match")
          )
          
          # Match the R-safe column names used in combined
          metadata_cols <- make.names(
            metadata_cols,
            unique = TRUE
          )
          
          # Keep identifiers, user metadata, predicted class and model predictors
          output_cols <- c(
            "Label",
            "Image_ID",
            metadata_cols,
            "AP.Mito.ID",
            "Skeleton.ID",
            "Predicted_Morphology",
            bundle$predictors
          )
          
          # Retain only columns that are actually present
          output_cols <- intersect(
            output_cols,
            names(combined)
          )
          
          classification_output <- combined[
            ,
            output_cols,
            drop = FALSE
          ]
          
          pretty_names <- c(
            "Area" = "Area",
            "Perim." = "Perimeter",
            "Circ." = "Circularity",
            "Feret" = "Feret",
            "MinFeret" = "Minimum Feret",
            "AR" = "Aspect Ratio",
            "Round" = "Roundness",
            "Solidity" = "Solidity",
            "Elongation" = "Elongation",
            "Interconnectivity" = "Interconnectivity",
            "X..Branches" = "# Branches",
            "X..Junctions" = "# Junctions",
            "X..End.point.voxels" = "# End-point voxels",
            "X..Junction.voxels" = "# Junction voxels",
            "X..Slab.voxels" = "# Slab voxels",
            "Average.Branch.Length" = "Average Branch Length",
            "X..Triple.points" = "# Triple points",
            "X..Quadruple.points" = "# Quadruple points",
            "Maximum.Branch.Length" = "Maximum Branch Length",
            "Longest.Shortest.Path" = "Longest Shortest Path"
          )
          
          for (old_name in names(pretty_names)) {
            if (old_name %in% names(classification_output)) {
              names(classification_output)[
                names(classification_output) == old_name
              ] <- pretty_names[[old_name]]
            }
          }
          
          # Rename presentation columns
          names(classification_output)[
            names(classification_output) == "Image_ID"
          ] <- "Image ID"
          
          names(classification_output)[
            names(classification_output) == "AP.Mito.ID"
          ] <- "AP Mito ID"
          
          names(classification_output)[
            names(classification_output) == "Skeleton.ID"
          ] <- "Skeleton ID"
          
          names(classification_output)[
            names(classification_output) == "Predicted_Morphology"
          ] <- "Predicted Morphology"
          
          classified_data(classification_output)
          
          shiny::incProgress(
            0.05,
            detail = "Complete"
          )
        }
      )
    })
    
    
    # ------------------------------------------------------------
    # Training-range warning
    # ------------------------------------------------------------
    output$applicability_summary <- shiny::renderUI({
      
      shiny::req(range_qc())
      shiny::req(applicability_qc())
      
      range <- range_qc()
      ad <- applicability_qc()
      
      range_pct <- range$percent_rows_outside
      ad95_pct <- ad$percent_outside_95
      ad99_pct <- ad$percent_outside_99
      
      n_affected_features <- sum(
        range$feature_summary$N_Outside > 0
      )
      
      n_total_features <- nrow(
        range$feature_summary
      )
      
      shiny::tagList(
        
        # Feature-range result
        shiny::tags$div(
          class = if (range_pct > 50) {
            "alert alert-danger"
          } else if (range_pct > 20) {
            "alert alert-warning"
          } else {
            "alert alert-success"
          },
          
          shiny::strong("Feature-range check"),
          
          shiny::tags$p(
            style = "margin-top: 8px; margin-bottom: 4px;",
            paste0(
              round(range_pct, 1),
              "% of mitochondria contained at least one predictor outside ",
              "the minimum-to-maximum range observed during training."
            )
          ),
          
          shiny::tags$p(
            style = "margin-bottom: 0;",
            paste0(
              n_affected_features,
              " of ",
              n_total_features,
              " predictors contained out-of-range observations."
            )
          )
        ),
        
        # Multivariate result
        shiny::tags$div(
          class = if (ad99_pct > 20 || ad95_pct > 50) {
            "alert alert-danger"
          } else if (ad99_pct > 5 || ad95_pct > 20) {
            "alert alert-warning"
          } else {
            "alert alert-success"
          },
          
          shiny::strong("Multivariate applicability-domain check"),
          
          shiny::tags$p(
            style = "margin-top: 8px; margin-bottom: 4px;",
            paste0(
              round(ad95_pct, 1),
              "% of mitochondria exceeded the empirical 95th-percentile ",
              "Mahalanobis-distance threshold."
            )
          ),
          
          shiny::tags$p(
            style = "margin-bottom: 0;",
            paste0(
              round(ad99_pct, 1),
              "% exceeded the empirical 99th-percentile threshold."
            )
          )
        )
      )
    })
    
    # ------------------------------------------------------------
    # Classification status
    # ------------------------------------------------------------
    
    output$classification_status <- shiny::renderUI({
      
      shiny::req(classified_data())
      
      dat <- classified_data()
      
      n_classified <- sum(
        !is.na(dat[["Predicted Morphology"]])
      )
      
      n_missing <- sum(
        is.na(dat[["Predicted Morphology"]])
      )
      
      shiny::tags$div(
        class = "alert alert-success",
        
        shiny::strong(
          paste0(
            format(
              n_classified,
              big.mark = ","
            ),
            " mitochondria classified."
          )
        ),
        
        if (n_missing > 0) {
          shiny::tags$div(
            paste0(
              format(
                n_missing,
                big.mark = ","
              ),
              " mitochondria could not be classified because ",
              "one or more required measurements were missing."
            )
          )
        }
      )
    })
    
    
    # ------------------------------------------------------------
    # Preview classified data
    # ------------------------------------------------------------
    
    output$classified_preview <- DT::renderDT({
      
      shiny::req(classified_data())
      
      DT::datatable(
        head(
          classified_data(),
          100
        ),
        options = list(
          scrollX = TRUE,
          pageLength = 10
        ),
        rownames = FALSE
      )
    })
    
    
    # ------------------------------------------------------------
    # Download classified dataset
    # ------------------------------------------------------------
    
    output$download_ui <- shiny::renderUI({
      
      shiny::req(classified_data())
      
      shiny::downloadButton(
        session$ns("download_classified"),
        "Download classified CSV",
        class = "btn-primary",
        width = "100%"
      )
    })
    
    
    output$download_classified <-
      shiny::downloadHandler(
        
        filename = function() {
          
          paste0(
            "MitoClassify_",
            input$model_type,
            "_classified.csv"
          )
        },
        
        content = function(file) {
          
          data.table::fwrite(
            classified_data(),
            file
          )
        }
      )
    # range errors
    output$range_details <- DT::renderDT({
      
      shiny::req(range_qc())
      
      qc <- range_qc()
      
      affected <- qc$feature_summary[
        qc$feature_summary$N_Outside > 0,
        ,
        drop = FALSE
      ]
      
      if (nrow(affected) == 0) {
        return(NULL)
      }
      
      affected$Percent_Outside <- round(
        affected$Percent_Outside,
        1
      )
      
      DT::datatable(
        affected,
        rownames = FALSE,
        colnames = c(
          "Predictor",
          "N outside range",
          "% outside range"
        ),
        options = list(
          dom = "t",
          paging = FALSE,
          searching = FALSE,
          ordering = TRUE,
          scrollX = TRUE
        )
      )
    })
    
    
    output$range_details_ui <- shiny::renderUI({
      
      shiny::req(range_qc())
      
      qc <- range_qc()
      
      affected <- qc$feature_summary[
        qc$feature_summary$N_Outside > 0,
        ,
        drop = FALSE
      ]
      
      if (nrow(affected) == 0) {
        return(NULL)
      }
      
      shiny::tagList(
        shiny::h6("Features with out-of-range observations"),
        DT::DTOutput(session$ns("range_details"))
      )
    })
    
    output$classification_summary <- shiny::renderUI({
      
      shiny::req(classified_data())
      
      dat <- classified_data()
      
      # ----------------------------------------------------------
      # Overall counts
      # ----------------------------------------------------------
      
      n_total <- nrow(dat)
      
      n_classified <- sum(
        !is.na(dat[["Predicted Morphology"]])
      )
      
      n_unclassified <- sum(
        is.na(dat[["Predicted Morphology"]])
      )
      
      n_images <- dplyr::n_distinct(
        dat[["Image ID"]]
      )
      
      
      # ----------------------------------------------------------
      # Morphology counts
      # ----------------------------------------------------------
      
      morphology_counts <- dat |>
        dplyr::filter(
          !is.na(.data[["Predicted Morphology"]])
        ) |>
        dplyr::count(
          .data[["Predicted Morphology"]],
          name = "n"
        ) |>
        dplyr::mutate(
          percent = 100 * n / sum(n)
        )
      
      
      # ----------------------------------------------------------
      # UI
      # ----------------------------------------------------------
      
      shiny::tagList(
        
        # Overall QC summary
        shiny::fluidRow(
          
          shiny::column(
            width = 3,
            shiny::div(
              class = "classification-stat",
              shiny::div(
                class = "classification-stat-number",
                format(n_total, big.mark = ",")
              ),
              shiny::div(
                class = "classification-stat-label",
                "Mitochondria"
              )
            )
          ),
          
          shiny::column(
            width = 3,
            shiny::div(
              class = "classification-stat",
              shiny::div(
                class = "classification-stat-number",
                format(n_classified, big.mark = ",")
              ),
              shiny::div(
                class = "classification-stat-label",
                "Classified"
              )
            )
          ),
          
          shiny::column(
            width = 3,
            shiny::div(
              class = "classification-stat",
              shiny::div(
                class = "classification-stat-number",
                format(n_unclassified, big.mark = ",")
              ),
              shiny::div(
                class = "classification-stat-label",
                "Not classified"
              )
            )
          ),
          
          shiny::column(
            width = 3,
            shiny::div(
              class = "classification-stat",
              shiny::div(
                class = "classification-stat-number",
                format(n_images, big.mark = ",")
              ),
              shiny::div(
                class = "classification-stat-label",
                "Images"
              )
            )
          )
        ),
        
        shiny::br(),
        
        # Morphology composition
        shiny::div(
          class = "morphology-summary",
          
          lapply(
            seq_len(nrow(morphology_counts)),
            function(i) {
              
              shiny::div(
                class = "morphology-summary-item",
                
                shiny::strong(
                  morphology_counts[["Predicted Morphology"]][i]
                ),
                
                shiny::span(
                  paste0(
                    format(
                      morphology_counts$n[i],
                      big.mark = ","
                    ),
                    " (",
                    round(
                      morphology_counts$percent[i],
                      1
                    ),
                    "%)"
                  )
                )
              )
            }
          )
        )
      )
    })
    # ------------------------------------------------------------
    # Return classified data for Graphs & Statistics
    # ------------------------------------------------------------
    
    return(
      shiny::reactive(
        classified_data()
      )
    )
    
    
  })
}