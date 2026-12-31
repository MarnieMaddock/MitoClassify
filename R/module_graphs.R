#' Graph Sidebar UI
#'
#' @param id Module namespace ID.
#' @noRd
graphSidebarUI <- function(id) {
  
  ns <- shiny::NS(id)
  
  shiny::tagList(
    
    shiny::h4("Plot options"),
    
    shiny::selectInput(
      ns("plot_type"),
      "Plot type",
      choices = c(
        "Morphology Proportions" = "proportions",
        "Morphology Composition" = "stacked",
        "Morphology Geometric Parameters" = "metric",
        "Morphology Geometric Heatmap" = "heatmap"
      ),
      selected = "proportions"
    ),
    
    # Metadata grouping controls
    shiny::uiOutput(
      ns("group_controls")
    ),
    
    # Individual metric selector
    shiny::conditionalPanel(
      condition = sprintf(
        "input['%s'] == 'metric'",
        ns("plot_type")
      ),
      
      shiny::selectInput(
        ns("metric"),
        "Morphology metric",
        choices = NULL
      )
    ),
    
    # Stacked composition options
    shiny::conditionalPanel(
      condition = sprintf(
        "input['%s'] == 'stacked'",
        ns("plot_type")
      ),
      
      shiny::checkboxInput(
        ns("show_percentages"),
        "Show Percentages",
        value = TRUE
      )
    ),
    
    # Heatmap options
    shiny::conditionalPanel(
      condition = sprintf(
        "input['%s'] == 'heatmap'",
        ns("plot_type")
      ),
      
      shiny::radioButtons(
        ns("heatmap_scale"),
        "Heatmap values",
        choices = c(
          "Z-score" = "z",
          "Raw mean" = "raw"
        ),
        selected = "z"
      ),
      
      shiny::checkboxInput(
        ns("cluster_rows"),
        "Cluster morphology metrics",
        value = TRUE
      ),
      
      shiny::checkboxInput(
        ns("cluster_columns"),
        "Cluster groups",
        value = TRUE
      )
    )
  )
}

#' Graph Main UI
#'
#' @param id Module namespace ID.
#' @noRd
graphMainUI <- function(id) {
  
  ns <- shiny::NS(id)
  
  shiny::tagList(
    
    shiny::plotOutput(
      ns("main_plot"),
      height = "650px"
    ),
    
    shiny::hr(),
    
    shiny::fluidRow(
      
      shiny::column(
        width = 2,
        shiny::selectInput(
          ns("download_format"),
          "Format",
          choices = c(
            "SVG" = "svg",
            "PNG" = "png"
          ),
          selected = "svg"
        )
      ),
      
      shiny::column(
        width = 2,
        shiny::numericInput(
          ns("plot_width"),
          "Width",
          value = 20,
          min = 3,
          max = 200,
          step = 0.5
        )
      ),
      
      shiny::column(
        width = 2,
        shiny::numericInput(
          ns("plot_height"),
          "Height",
          value = 16,
          min = 3,
          max = 200,
          step = 0.5
        )
      ),
      shiny::column(
        width = 3,
        shiny::downloadButton(
          ns("download_plot"),
          "Download Graph",
          class = "btn-secondary",
          width = "100%"
        )
      )
    ),
    tags$br()
  )
}

#' Graph Server
#'
#' Generates descriptive plots from classified mitochondrial morphology data.
#'
#' @param id Module namespace ID.
#' @param data Reactive classified dataset returned by classifyServer().
#' @noRd
graphServer <- function(id, data) {
  
  shiny::moduleServer(id, function(input, output, session) {
    
    # ------------------------------------------------------------
    # Predictor names used in classified MitoClassify output
    # ------------------------------------------------------------
    
    predictor_names <- c(
      "Area",
      "Perimeter",
      "Circularity",
      "Feret",
      "Minimum Feret",
      "Aspect Ratio",
      "Roundness",
      "Solidity",
      "Elongation",
      "Interconnectivity",
      "# Branches",
      "# Junctions",
      "# End-point voxels",
      "# Junction voxels",
      "# Slab voxels",
      "Average Branch Length",
      "# Triple points",
      "# Quadruple points",
      "Maximum Branch Length",
      "Longest Shortest Path"
    )
    
    # ------------------------------------------------------------
    # Helper: create plotting group
    # ------------------------------------------------------------
    
    prepare_graph_group <- function(dat, group_variable) {
      
      if (
        is.null(group_variable) ||
        !nzchar(group_variable)
      ) {
        
        dat$Graph_Group <- "All data"
        
        return(
          list(
            data = dat,
            group_var = "Graph_Group"
          )
        )
      }
      
      list(
        data = dat,
        group_var = group_variable
      )
    }
    
    # ------------------------------------------------------------
    # Identify metadata and available morphology metrics
    # ------------------------------------------------------------
    
    available_metrics <- shiny::reactive({
      
      shiny::req(data())
      
      intersect(
        predictor_names,
        names(data())
      )
    })
    
    
    metadata_columns <- shiny::reactive({
      
      shiny::req(data())
      
      dat <- data()
      
      fixed_columns <- c(
        "Label",
        "Image ID",
        "AP Mito ID",
        "Skeleton ID",
        "Predicted Morphology",
        predictor_names
      )
      
      setdiff(
        names(dat),
        fixed_columns
      )
    })
    
    
    # ------------------------------------------------------------
    # Dynamic grouping controls
    # ------------------------------------------------------------
    output$group_controls <- shiny::renderUI({
    
      metadata <- metadata_columns()
    
      shiny::tagList(
    
        # ----------------------------------------------------------
        # Group variable
        # ----------------------------------------------------------
    
        shiny::selectInput(
          session$ns("group_variable"),
          "Group by",
          choices = c(
            "None" = "",
            metadata
          ),
          selected = ""
        ),
    
    
        # ----------------------------------------------------------
        # Biological replicate
        # ----------------------------------------------------------
    
        if (
          input$plot_type %in%
            c("proportions", "metric", "heatmap")
        ) {
    
          shiny::tagList(
    
            shiny::div(
              style = paste(
                "display: flex;",
                "align-items: center;",
                "gap: 6px;",
                "margin-bottom: 5px;"
              ),
    
              shiny::span(
                "Biological replicate",
                style = "font-weight: 400;"
              ),
    
              bslib::popover(
                shiny::span(
                  shiny::icon("circle-info"),
                  style = paste(
                    "cursor: pointer;",
                    "color: #26788E;"
                  )
                ),
    
                title = "Biological replicate averaging",
    
                shiny::p(
                  "When a biological replicate column is selected, MitoClassify ",
                  "first calculates the mean morphology metric within each replicate, ",
                  "then calculates the group mean across those replicate-level means. ",
                  "This gives each biological replicate equal weight, regardless of ",
                  "the number of mitochondria detected within each replicate."
                ),
    
                shiny::p(
                  shiny::strong("Recommended: "),
                  "Replicate-level averaging is recommended when comparing ",
                  "experimental groups because individual mitochondria within the ",
                  "same biological replicate are not independent biological observations. Please select your metadata column corresponding to Biological Repeat."
                ),
    
                shiny::p(
                  "If no replicate column is selected, the mean is calculated ",
                  "directly across all mitochondria within each group."
                ),
    
                options = list(
                  container = "body"
                )
              )
            ),
    
            shiny::selectInput(
              session$ns("replicate_variable"),
              label = NULL,
              choices = c(
                "None" = "",
                metadata
              ),
              selected = ""
            )
          )
        }
      )
    })
    
    
    # ------------------------------------------------------------
    # Populate morphology metric selector
    # ------------------------------------------------------------
    
    shiny::observe({
      
      metrics <- available_metrics()
      
      shiny::updateSelectInput(
        session,
        "metric",
        choices = metrics,
        selected = metrics[1]
      )
    })
    
    
    # ------------------------------------------------------------
    # Morphology colour dictionary
    # ------------------------------------------------------------
    
    morphology_colours <- c(
      "Punctate" = "#fe6100",
      "Rod" = "#785ef0",
      "Short rod" = "#785ef0",
      "Long rod" = "#ffb000",
      "Swollen" = "#648fff",
      "Network" = "#dc267f"
    )
    
    
    # ============================================================
    # MORPHOLOGY PROPORTION DATA
    # ============================================================
    
    morphology_summary <- shiny::reactive({
      
      shiny::req(data())
      
      dat <- data()
      
      group_info <- prepare_graph_group(
        dat,
        input$group_variable
      )
      
      dat <- group_info$data
      group_var <- group_info$group_var
      # Stacked composition does not use biological replicate
      rep_var <- if (
        identical(input$plot_type, "stacked")
      ) {
        ""
      } else {
        input$replicate_variable
      }
      
      # Group and replicate cannot be the same variable
      if (
        !is.null(rep_var) &&
        nzchar(rep_var) &&
        identical(rep_var, group_var)
      ) {
        rep_var <- ""
      }
      
      shiny::validate(
        shiny::need(
          "Predicted Morphology" %in% names(dat),
          "Predicted Morphology column not found."
        )
      )
      
      dat <- dat |>
        dplyr::filter(
          !is.na(.data[["Predicted Morphology"]])
        )
      
      
      # ----------------------------------------------------------
      # Biological replicate available
      # ----------------------------------------------------------
      
      if (
        !is.null(rep_var) &&
        nzchar(rep_var)
      ) {
        
        rep_counts <- dat |>
          dplyr::count(
            .data[[group_var]],
            .data[[rep_var]],
            .data[["Predicted Morphology"]],
            name = "n_class"
          )
        
        rep_totals <- dat |>
          dplyr::count(
            .data[[group_var]],
            .data[[rep_var]],
            name = "n_total"
          )
        
        rep_prop <- rep_counts |>
          dplyr::left_join(
            rep_totals,
            by = c(
              group_var,
              rep_var
            )
          ) |>
          dplyr::mutate(
            proportion = n_class / n_total
          )
        
        group_summary <- rep_prop |>
          dplyr::group_by(
            .data[[group_var]],
            .data[["Predicted Morphology"]]
          ) |>
          dplyr::summarise(
            mean_proportion = mean(
              proportion,
              na.rm = TRUE
            ),
            sd_proportion = stats::sd(
              proportion,
              na.rm = TRUE
            ),
            n_replicates = dplyr::n_distinct(
              .data[[rep_var]]
            ),
            .groups = "drop"
          )
        
        return(
          list(
            replicate = rep_prop,
            group = group_summary,
            has_replicates = TRUE,
            group_var = group_var
          )
        )
      }
      
      
      # ----------------------------------------------------------
      # No biological replicate supplied
      # ----------------------------------------------------------
      
      group_summary <- dat |>
        dplyr::count(
          .data[[group_var]],
          .data[["Predicted Morphology"]],
          name = "n_class"
        ) |>
        dplyr::group_by(
          .data[[group_var]]
        ) |>
        dplyr::mutate(
          n_total = sum(n_class),
          mean_proportion = n_class / n_total
        ) |>
        dplyr::ungroup()
      
      list(
        replicate = NULL,
        group = group_summary,
        has_replicates = FALSE,
        group_var = group_var
      )
    })
    
    
    # ============================================================
    # MORPHOLOGY PROPORTION PLOT
    # ============================================================
    
    plot_morphology_proportions <- shiny::reactive({
      
      shiny::req(morphology_summary())
      
      
      res <- morphology_summary()
      x_var <- res$group_var
      
      p <- ggplot2::ggplot(
        res$group,
        ggplot2::aes(
          x = .data[[x_var]],
          y = .data[["mean_proportion"]],
          fill = .data[["Predicted Morphology"]]
        )
      ) +
        ggplot2::geom_col(
          position = ggplot2::position_dodge(
            width = 0.75
          ),
          width = 0.65,
          alpha = 0.65,
          colour = "black"
        )
      
      
      # Add replicate points and SD when replicates exist
      if (res$has_replicates) {
        
        p <- p +
          ggplot2::geom_errorbar(
            ggplot2::aes(
              ymin = pmax(
                mean_proportion - sd_proportion,
                0
              ),
              ymax = pmin(
                mean_proportion + sd_proportion,
                1
              ),
              group = .data[["Predicted Morphology"]]
            ),
            position = ggplot2::position_dodge(
              width = 0.75
            ),
            width = 0.25
          ) +
          ggplot2::geom_point(
            data = res$replicate,
            ggplot2::aes(
              x = .data[[x_var]],
              y = .data[["proportion"]],
              colour = .data[["Predicted Morphology"]],
              group = .data[["Predicted Morphology"]]
            ),
            position = ggplot2::position_jitterdodge(
              jitter.width = 0.08,
              dodge.width = 0.75
            ),
            size = 2,
            inherit.aes = FALSE
          )
      }
      
      
      available_colours <- morphology_colours[
        intersect(
          names(morphology_colours),
          unique(
            res$group[["Predicted Morphology"]]
          )
        )
      ]
      
      # Fill scale is always required because bars use fill
      p <- p +
        ggplot2::scale_fill_manual(
          values = available_colours
        ) +
        ggplot2::scale_y_continuous(
          labels = scales::percent_format(
            accuracy = 1
          ),
          limits = c(0, 1),
          expand = ggplot2::expansion(
            mult = c(0, 0.05)
          )
        ) +
        ggplot2::labs(
          x = "",
          y = "Proportion of Mitochondria",
          fill = "Morphology"
        )
      
      # Colour scale is only needed when biological replicate
      # points are displayed
      if (res$has_replicates) {
        
        p <- p +
          ggplot2::scale_colour_manual(
            values = available_colours
          ) +
          ggplot2::labs(
            colour = "Morphology"
          )
      }
      
      p +
        ggplot2::theme_classic(
          base_size = 38
        ) +
        ggplot2::theme(
          axis.text.x = ggplot2::element_text(
            angle = 45,
            hjust = 1
          )
        )
    })
    
    
    # ============================================================
    # STACKED MORPHOLOGY COMPOSITION
    # ============================================================
    plot_morphology_stacked <- shiny::reactive({
      
      shiny::req(morphology_summary())
      
      res <- morphology_summary()
      dat <- res$group
      x_var <- res$group_var
      
      
      
      available_colours <- morphology_colours[
        intersect(
          names(morphology_colours),
          unique(
            dat[["Predicted Morphology"]]
          )
        )
      ]
      
      
      p <- ggplot2::ggplot(
        dat,
        ggplot2::aes(
          x = .data[[x_var]],
          y = .data[["mean_proportion"]],
          fill = .data[["Predicted Morphology"]]
        )
      ) +
        
        ggplot2::geom_col(
          width = 0.72,
          colour = "black",
          alpha = 0.85,
          linewidth = 0.7
        ) +
        
        ggplot2::scale_fill_manual(
          values = available_colours,
          name = "Morphology"
        ) +
        
        ggplot2::scale_y_continuous(
          labels = scales::percent_format(
            accuracy = 1
          ),
          limits = c(0, 1),
          expand = ggplot2::expansion(
            mult = c(0, 0)
          )
        ) +
        
        ggplot2::labs(
          x = "",
          y = "Mitochondrial Morphology\nComposition"
        ) +
        
        ggplot2::theme_classic(base_size = 38) +
        
        ggplot2::theme(
          axis.text.x = ggplot2::element_text(
            angle = 45,
            hjust = 1
          )
        )
      
      
      # Add percentage labels if requested
      if (isTRUE(input$show_percentages)) {
        
        p <- p +
          
          ggplot2::geom_text(
            ggplot2::aes(
              label = ifelse(
                mean_proportion >= 0.02,
                scales::percent(
                  mean_proportion,
                  accuracy = 1
                ),
                ""
              )
            ),
            position = ggplot2::position_stack(
              vjust = 0.5
            ),
            size = 9
          )
      }
      
      
      p
    })
    
    # ============================================================
    # INDIVIDUAL MORPHOLOGY METRIC
    # ============================================================
    
    metric_summary <- shiny::reactive({
      
      shiny::req(data())
      shiny::req(input$metric)
      
      dat <- data()
      
      group_info <- prepare_graph_group(
        dat,
        input$group_variable
      )
      
      dat <- group_info$data
      group_var <- group_info$group_var
      
      metric <- input$metric
      # Stacked composition does not use biological replicate
      rep_var <- if (
        identical(input$plot_type, "stacked")
      ) {
        ""
      } else {
        input$replicate_variable
      }
      
      # Group and replicate cannot be the same variable
      if (
        !is.null(rep_var) &&
        nzchar(rep_var) &&
        identical(rep_var, group_var)
      ) {
        rep_var <- ""
      }
      
      
      # ----------------------------------------------------------
      # Replicate-aware summary
      # ----------------------------------------------------------
      
      if (
        !is.null(rep_var) &&
        nzchar(rep_var)
      ) {
        
        rep_summary <- dat |>
          dplyr::group_by(
            .data[[group_var]],
            .data[[rep_var]]
          ) |>
          dplyr::summarise(
            value = mean(
              .data[[metric]],
              na.rm = TRUE
            ),
            .groups = "drop"
          )
        
        group_summary <- rep_summary |>
          dplyr::group_by(
            .data[[group_var]]
          ) |>
          dplyr::summarise(
            mean = mean(
              value,
              na.rm = TRUE
            ),
            sd = stats::sd(
              value,
              na.rm = TRUE
            ),
            .groups = "drop"
          )
      
        
        return(
          list(
            replicate = rep_summary,
            group = group_summary,
            has_replicates = TRUE,
            group_var = group_var
          )
        )
      }
      
      
      # ----------------------------------------------------------
      # No replicate supplied
      # ----------------------------------------------------------
      
      group_summary <- dat |>
        dplyr::group_by(
          .data[[group_var]]
        ) |>
        dplyr::summarise(
          mean = mean(
            .data[[metric]],
            na.rm = TRUE
          ),
          sd = stats::sd(
            .data[[metric]],
            na.rm = TRUE
          ),
          .groups = "drop"
        )
      
      list(
        replicate = NULL,
        group = group_summary,
        has_replicates = FALSE,
        group_var = group_var
      )
    })
    
    plot_metric <- shiny::reactive({
      
      shiny::req(metric_summary())
      shiny::req(input$metric)
      
      res <- metric_summary()
      
      # Use the resolved grouping variable from metric_summary().
      # This will be "Graph_Group" when Group by = None.
      x_var <- res$group_var
      
      metric <- input$metric
      
      
      p <- ggplot2::ggplot(
        res$group,
        ggplot2::aes(
          x = .data[[x_var]],
          y = .data[["mean"]]
        )
      ) +
        ggplot2::geom_col(
          width = 0.65,
          alpha = 0.85,
          colour = "black",
          fill = "#ffb000"
        )
      
      
      # ----------------------------------------------------------
      # Add replicate-level points and SD when replicates exist
      # ----------------------------------------------------------
      
      if (res$has_replicates) {
        
        p <- p +
          ggplot2::geom_errorbar(
            ggplot2::aes(
              ymin = mean - sd,
              ymax = mean + sd
            ),
            width = 0.25,
            linewidth = 0.9
          ) +
          ggplot2::geom_point(
            data = res$replicate,
            ggplot2::aes(
              x = .data[[x_var]],
              y = .data[["value"]]
            ),
            position = ggplot2::position_jitter(
              width = 0.08
            ),
            size = 3,
            inherit.aes = FALSE
          )
      }
      
      
      p +
        ggplot2::scale_y_continuous(
          expand = ggplot2::expansion(
            mult = c(0, 0.05)
          )
        ) +
        ggplot2::labs(
          x = "",
          y = metric
        ) +
        ggplot2::theme_classic(
          base_size = 38
        ) +
        ggplot2::theme(
          axis.text.x = ggplot2::element_text(
            angle = 45,
            hjust = 1
          )
        )
    })
    
    
    # ============================================================
    # MORPHOLOGY METRIC HEATMAP
    # ============================================================
    heatmap_matrix <- shiny::reactive({
      
      shiny::req(data())
      
      dat <- data()
      
      group_info <- prepare_graph_group(
        dat,
        input$group_variable
      )
      
      dat <- group_info$data
      group_var <- group_info$group_var
      
      metrics <- available_metrics()
      
      # Stacked composition does not use biological replicate
      rep_var <- if (
        identical(input$plot_type, "stacked")
      ) {
        ""
      } else {
        input$replicate_variable
      }
      
      # Group and replicate cannot be the same variable
      if (
        !is.null(rep_var) &&
        nzchar(rep_var) &&
        identical(rep_var, group_var)
      ) {
        rep_var <- ""
      }
      
      
      shiny::validate(
        shiny::need(
          length(metrics) > 1,
          "At least two morphology metrics are required."
        )
      )
      
      
      # ----------------------------------------------------------
      # Average within biological replicate first
      # ----------------------------------------------------------
      
      if (
        !is.null(rep_var) &&
        nzchar(rep_var)
      ) {
        
        rep_metric_avg <- dat |>
          
          dplyr::group_by(
            .data[[group_var]],
            .data[[rep_var]]
          ) |>
          
          dplyr::summarise(
            dplyr::across(
              dplyr::all_of(metrics),
              ~ {
                if (all(is.na(.x))) {
                  NA_real_
                } else {
                  mean(.x, na.rm = TRUE)
                }
              }
            ),
            .groups = "drop"
          )
        
        
        group_metric_avg <- rep_metric_avg |>
          
          dplyr::group_by(
            .data[[group_var]]
          ) |>
          
          dplyr::summarise(
            dplyr::across(
              dplyr::all_of(metrics),
              ~ {
                if (all(is.na(.x))) {
                  NA_real_
                } else {
                  mean(.x, na.rm = TRUE)
                }
              }
            ),
            .groups = "drop"
          )
        
      } else {
        
        # No biological replicate selected
        group_metric_avg <- dat |>
          
          dplyr::group_by(
            .data[[group_var]]
          ) |>
          
          dplyr::summarise(
            dplyr::across(
              dplyr::all_of(metrics),
              ~ {
                if (all(is.na(.x))) {
                  NA_real_
                } else {
                  mean(.x, na.rm = TRUE)
                }
              }
            ),
            .groups = "drop"
          )
      }
      
      
      # ----------------------------------------------------------
      # Construct metric × group matrix
      # ----------------------------------------------------------
      
      mat_raw <- group_metric_avg |>
        
        tidyr::pivot_longer(
          cols = dplyr::all_of(metrics),
          names_to = "Metric",
          values_to = "Value"
        ) |>
        
        tidyr::pivot_wider(
          names_from = dplyr::all_of(group_var),
          values_from = Value
        ) |>
        
        tibble::column_to_rownames(
          "Metric"
        ) |>
        
        as.matrix()
      
      
      # ----------------------------------------------------------
      # Row Z-score
      # ----------------------------------------------------------
      
      mat_z <- t(
        scale(
          t(mat_raw)
        )
      )
      
      
      # Rows that are invariant across groups become NaN
      mat_z[!is.finite(mat_z)] <- 0
      
      
      list(
        raw = mat_raw,
        z = mat_z
      )
    })
    
    # ============================================================
    # COMPLEX HEATMAP
    # ============================================================
    
    plot_heatmap <- shiny::reactive({
      
      shiny::req(heatmap_matrix())
      
      mats <- heatmap_matrix()
      
      # ----------------------------------------------------------
      # Select raw or Z-score matrix
      # ----------------------------------------------------------
      
      if (identical(input$heatmap_scale, "raw")) {
        
        mat <- mats$raw
        
        min_value <- min(
          mat,
          na.rm = TRUE
        )
        
        mid_value <- stats::median(
          mat,
          na.rm = TRUE
        )
        
        max_value <- max(
          mat,
          na.rm = TRUE
        )
        
        col_fun <- circlize::colorRamp2(
          c(
            min_value,
            mid_value,
            max_value
          ),
          c(
            "#030058",
            "white",
            "red"
          )
        )
        
        legend_title <- "Mean"
        
      } else {
        
        mat <- mats$z
        
        # Same scale used in thesis heatmap
        col_fun <- circlize::colorRamp2(
          c(-2, 0, 2),
          c(
            "#030058",
            "white",
            "red"
          )
        )
        
        legend_title <- "Z-score"
      }
      
      
      # ----------------------------------------------------------
      # Row clustering
      # ----------------------------------------------------------
      
      row_cluster <- FALSE
      
      if (
        isTRUE(input$cluster_rows) &&
        nrow(mat) > 1
      ) {
        
        row_cluster <- as.dendrogram(
          stats::hclust(
            stats::dist(mat)
          )
        )
      }
      
      
      # ----------------------------------------------------------
      # Column clustering
      # ----------------------------------------------------------
      
      col_cluster <- FALSE
      
      if (
        isTRUE(input$cluster_columns) &&
        ncol(mat) > 1
      ) {
        
        col_cluster <- as.dendrogram(
          stats::hclust(
            stats::dist(
              t(mat)
            )
          )
        )
      }
      
      
      # ----------------------------------------------------------
      # Create heatmap
      # ----------------------------------------------------------
      
      ComplexHeatmap::Heatmap(
        mat,
        
        name = legend_title,
        
        col = col_fun,
        
        cluster_rows = row_cluster,
        cluster_columns = col_cluster,
        
        show_row_dend =
          isTRUE(input$cluster_rows) &&
          nrow(mat) > 1,
        
        show_column_dend =
          isTRUE(input$cluster_columns) &&
          ncol(mat) > 1,
        
        row_names_side = "left",
        column_names_side = "bottom",
        
        column_names_rot = 45,
        
        border = TRUE,
        
        na_col = "grey85",
        
        heatmap_legend_param = list(
          title = legend_title,
          at = if (
            identical(input$heatmap_scale, "z")
          ) {
            c(-2, -1, 0, 1, 2)
          } else {
            NULL
          }
        ),
        
        column_title = "Mitochondrial Morphology Metrics"
      )
    })
    
    output$main_plot <- shiny::renderPlot({
      
      shiny::req(
        input$plot_type
      )
      
      if (
        input$plot_type == "heatmap"
      ) {
        
        ComplexHeatmap::draw(
          plot_heatmap(),
          heatmap_legend_side = "right",
          annotation_legend_side = "right"
        )
        
      } else if (
        input$plot_type == "proportions"
      ) {
        
        print(
          plot_morphology_proportions()
        )
        
      } else if (
        input$plot_type == "stacked"
      ) {
        
        print(
          plot_morphology_stacked()
        )
        
      } else if (
        input$plot_type == "metric"
      ) {
        
        print(
          plot_metric()
        )
      }
    })
    
    # ------------------------------------------------------------
    # Helper: current plot
    # ------------------------------------------------------------
    
    current_plot <- shiny::reactive({
      
      shiny::req(input$plot_type)
      
      switch(
        input$plot_type,
        
        "proportions" =
          plot_morphology_proportions(),
        
        "stacked" =
          plot_morphology_stacked(),
        
        "metric" =
          plot_metric(),
        
        "heatmap" =
          plot_heatmap()
      )
    })
    
    # ============================================================
    # DOWNLOAD GRAPH
    # ============================================================
    
    output$download_plot <- shiny::downloadHandler(
      
      # ----------------------------------------------------------
      # File name
      # ----------------------------------------------------------
      
      filename = function() {
        
        shiny::req(input$download_format)
        
        plot_name <- switch(
          input$plot_type,
          "proportions" = "Morphology_proportions",
          "stacked" = "Morphology_composition",
          "metric" = paste0(
            "Morphology_metric_",
            gsub(
              "[^A-Za-z0-9]+",
              "_",
              input$metric
            )
          ),
          "heatmap" = "Morphology_metric_heatmap",
          "MitoClassify_plot"
        )
        
        paste0(
          "MitoClassify_",
          plot_name,
          ".",
          input$download_format
        )
      },
      
      
      # ----------------------------------------------------------
      # Save plot
      # ----------------------------------------------------------
      
      content = function(file) {
        
        shiny::req(input$plot_type)
        shiny::req(input$download_format)
        shiny::req(input$plot_width)
        shiny::req(input$plot_height)
        
        format <- input$download_format
        plot_width <- input$plot_width
        plot_height <- input$plot_height
        
        
        # ========================================================
        # COMPLEXHEATMAP
        # ========================================================
        
        if (input$plot_type == "heatmap") {
          
          ht <- plot_heatmap()
          
          
          # SVG
          if (format == "svg") {
            
            grDevices::svg(
              filename = file,
              width = plot_width,
              height = plot_height,
              pointsize = 14
            )
            
            ComplexHeatmap::draw(
              ht,
              heatmap_legend_side = "right",
              annotation_legend_side = "right"
            )
            
            grDevices::dev.off()
          }
          
          
          # PNG
          if (format == "png") {
            
            grDevices::png(
              filename = file,
              width = plot_width,
              height = plot_height,
              units = "in",
              res = 300
            )
            
            ComplexHeatmap::draw(
              ht,
              heatmap_legend_side = "right",
              annotation_legend_side = "right"
            )
            
            grDevices::dev.off()
          }
          
          
          # ========================================================
          # GGPLOT GRAPHS
          # ========================================================
          
        } else {
          
          p <- current_plot()
          
          
          if (format == "svg") {
            
            ggplot2::ggsave(
              filename = file,
              plot = p,
              device = "svg",
              width = plot_width,
              height = plot_height,
              units = "in"
            )
          }
          
          
          if (format == "png") {
            
            ggplot2::ggsave(
              filename = file,
              plot = p,
              device = "png",
              width = plot_width,
              height = plot_height,
              units = "in",
              dpi = 300
            )
          }
        }
      }
    )
  })
}