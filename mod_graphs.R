#' graphs UI Function
#'
#' @description A shiny Module for Automatic and Customized Data Visualization.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
#' @import plotly dplyr
mod_graphs_ui <- function(id) {
  ns <- NS(id)
  tabPanel(
    title = "Graphs",
    
    ## Custom CSS for Visible Download + 3-Dots Menu & Clean Spacing
    tags$head(
      tags$style(HTML(paste0("
        #", ns("plot_wrapper"), " {
          position: relative;
          background: #ffffff;
          border: 1px solid #e9ecef;
          border-radius: 8px;
          padding: 10px;
        }
        #", ns("plot_toolbar"), " {
          position: absolute;
          top: 10px;
          right: 14px;
          z-index: 999;
          display: flex;
          gap: 6px;
          align-items: center;
        }
        /* Hide default Plotly hover bar; toggle via 3-dots button */
        #", ns("plot_wrapper"), " .modebar {
          top: 46px !important;
          right: 14px !important;
          background: #ffffff !important;
          border: 1px solid #ced4da !important;
          border-radius: 6px !important;
          padding: 4px !important;
          box-shadow: 0 3px 8px rgba(0,0,0,0.15) !important;
          display: none;
        }
        #", ns("plot_wrapper"), ".show-tools .modebar {
          display: flex !important;
        }
      ")))
    ),
    
    ## Main Container with Clean Left/Right Margins
    div(
      style = "padding: 5px 20px 20px 20px;",
      
      ## 1. Header & Row Fetch Controls
      fluidRow(
        column(
          width = 5,
          h3(textOutput(ns("heading")), style = "margin-top: 8px; margin-bottom: 5px; font-weight: 600;")
        ),
        column(
          width = 7,
          uiOutput(ns("data_settings_ui"))
        )
      ),
      hr(style = "margin: 8px 0 14px 0;"),
      
      ## 2. Main Layout: Left Sidebar (One-by-One Vertical Controls) + Right Chart
      fluidRow(
        column(
          width = 3,
          style = "background-color: #f8f9fa; padding: 16px; border-radius: 8px; border: 1px solid #dee2e6;",
          
          ## Visualization Mode Buttons (Stacked One-by-One, Full Width)
          tags$label("Visualization Mode:", style = "font-weight: bold; font-size: 13px; margin-bottom: 8px; display: block; color: #212529;"),
          actionButton(
            ns("btn_auto"),
            "⚡ Automatic Graph",
            class = "btn-primary",
            style = "width: 100%; font-weight: bold; padding: 8px 12px; margin-bottom: 8px; border-radius: 6px; text-align: left;"
          ),
          actionButton(
            ns("btn_custom"),
            "🎨 Customization",
            class = "btn-success",
            style = "width: 100%; font-weight: bold; padding: 8px 12px; margin-bottom: 4px; border-radius: 6px; text-align: left;"
          ),
          
          hr(style = "margin: 12px 0;"),
          
          ## One-by-One Full-Width Dropdowns
          selectInput(ns("x_axis"), "X- Axis", choices = c(), width = "100%"),
          selectInput(ns("y_axis"), "Y- Axis", choices = c(), width = "100%"),
          selectInput(ns("types_of_charts"), "Type Of Chart", choices = c(), width = "100%"),
          
          ## Dynamic Customization Controls (Color, Title, Show Legend)
          uiOutput(ns("custom_controls_ui")),
          
          hr(style = "margin: 12px 0;"),
          
          ## Data Sampling Controls (One-by-One)
          sliderInput(
            ns("sampleSize"),
            "Plot sample size (n)",
            min = 1,
            max = 1,
            value = 1,
            step = 1,
            round = 0,
            width = "100%"
          ),
          radioButtons(
            ns("sampleType"),
            "Plot Sample Type",
            choices = list("Random n" = "random", "First n" = "first"),
            inline = TRUE
          ),
          numericInput(ns("sampleSeed"), "Sample seed", value = 1, width = "100%")
        ),
        
        ## Right Panel: Chart Card with Visible Download & 3-Dots Menu
        column(
          width = 9,
          style = "padding-left: 18px;",
          div(
            id = ns("plot_wrapper"),
            div(
              id = ns("plot_toolbar"),
              ## Visible Download Button
              tags$button(
                type = "button",
                class = "btn btn-default btn-sm",
                style = "font-weight: 600; border: 1px solid #ced4da; background: #f8f9fa; color: #212529;",
                onclick = sprintf("var btn = document.querySelector('#%s .modebar-btn[data-title*=\"Download\"]'); if(btn) btn.click();", ns("plot_wrapper")),
                icon("download"), " Download"
              ),
              ## 3-Dots Button to Show/Hide Extra Chart Tools (Zoom, Pan, Reset)
              tags$button(
                type = "button",
                class = "btn btn-default btn-sm",
                title = "More Chart Options",
                style = "font-weight: bold; border: 1px solid #ced4da; background: #f8f9fa; color: #212529; padding: 5px 10px;",
                onclick = sprintf("document.getElementById('%s').classList.toggle('show-tools');", ns("plot_wrapper")),
                icon("ellipsis-v")
              )
            ),
            plotlyOutput(ns("plot"), height = "540px")
          )
        )
      )
    )
  )
}

#' graphs Server Functions
#'
#' @noRd 
mod_graphs_server <- function(input, output, session, conn) {
  ns <- session$ns
  
  ## Track Active Mode: "auto" (Old GSoC Logic) vs "custom" (New User Controls)
  viz_mode <- reactiveVal("auto")
  
  ## Store Active Table Data & Column Types
  table_info <- reactiveValues(
    total_rows = NULL,
    number_rows = 1000,
    offset = 0,
    raw_df = NULL,
    not_numeric = NULL
  )
  
  ## Button 1: Switch to Automatic Graph
  observeEvent(input$btn_auto, {
    viz_mode("auto")
  })
  
  ## Button 2: Switch to Customization Mode & Unlock All Chart Types
  observeEvent(input$btn_custom, {
    viz_mode("custom")
    updateSelectInput(
      session,
      inputId = "types_of_charts",
      choices = c("scatter", "line", "bar", "pie", "box", "histogram", "heatmap"),
      selected = if (!is.null(input$types_of_charts) && input$types_of_charts != "") input$types_of_charts else "scatter"
    )
  })
  
  ## Dynamic UI for Customization Mode vs Automatic Mode
  output$custom_controls_ui <- renderUI({
    if (viz_mode() == "custom") {
      tagList(
        selectInput(
          ns("solid_color"),
          "Select Chart Color:",
          choices = c(
            "Emerald Green",
            "Ocean Blue",
            "Crimson Red",
            "Amber Orange",
            "Royal Purple",
            "Teal",
            "Charcoal"
          ),
          selected = "Emerald Green",
          width = "100%"
        ),
        textInput(
          ns("custom_title"),
          "Custom Chart Title:",
          placeholder = "Type title here...",
          width = "100%"
        ),
        checkboxInput(ns("show_legend"), "Show Legend", value = FALSE)
      )
    } else {
      selectInput(
        ns("color"),
        "Group Color (Auto):",
        choices = c("None", names(table_info$raw_df)[table_info$not_numeric]),
        selected = "None",
        width = "100%"
      )
    }
  })
  
  ## Populate Axis Dropdowns Cleanly When Table Loads (Single Default Selection)
  observeEvent(table_info$raw_df, {
    if (!is.null(table_info$raw_df) && nrow(table_info$raw_df) > 0) {
      df <- table_info$raw_df
      col_names <- names(df)
      
      updateSliderInput(
        session,
        inputId = "sampleSize",
        label = "Plot sample size (n)",
        min = 1,
        max = nrow(df),
        value = min(1000, nrow(df)),
        step = max(1, floor(nrow(df) / 50))
      )
      
      updateSelectInput(
        session,
        inputId = "x_axis",
        choices = col_names,
        selected = col_names[1]
      )
      
      default_y <- if (length(col_names) >= 2) col_names[2] else "None"
      updateSelectInput(
        session,
        inputId = "y_axis",
        choices = c("None", col_names),
        selected = default_y
      )
    }
  })
  
  ## Table Heading
  output$heading <- renderText({
    paste0("Viewing Table - ", conn$active_table)
  })
  
  ## Top Row-Fetch Controls
  output$data_settings_ui <- renderUI({
    req(table_info$total_rows)
    fluidRow(
      column(
        width = 4,
        numericInput(
          inputId = ns("change_rows_fetched"),
          label = "Rows to Plot:",
          value = ifelse(table_info$total_rows <= 1000, table_info$total_rows, 1000),
          min = 1
        )
      ),
      column(
        width = 2,
        style = "margin-top: 25px; padding-left: 0;",
        actionButton(inputId = ns("confirm_change_rows_fetched"), label = "Apply", class = "btn-sm btn-primary")
      ),
      column(
        width = 4,
        numericInput(
          inputId = ns("fetch_offset"),
          label = "Start Row:",
          value = 1,
          min = 1
        )
      ),
      column(
        width = 2,
        style = "margin-top: 25px; padding-left: 0;",
        actionButton(inputId = ns("confirm_fetch_offset"), label = "Apply", class = "btn-sm btn-primary")
      )
    )
  })
  
  ## Fetch Data on Row Limit Update
  observeEvent(input$confirm_change_rows_fetched, {
    tryCatch({
      req(input$change_rows_fetched)
      table_info$number_rows <- input$change_rows_fetched
      withProgress(message = "Processing", expr = {
        data <- RSQLite::dbGetQuery(
          conn$active_db,
          data_fetch_query(conn$active_table, table_info$number_rows, table_info$offset)
        )
        table_info$raw_df <- data
        table_info$not_numeric <- sapply(names(table_info$raw_df), function(x) !is.numeric(table_info$raw_df[[x]]))
      })
    }, error = function(err) {
      showNotification(ui = "Please specify a valid value first.", duration = 3, type = "error")
    })
  })
  
  ##Fetch Data on Start Row Offset Update
  
  observeEvent(input$confirm_fetch_offset, {
    tryCatch({
      req(input$fetch_offset)
      table_info$offset <- input$fetch_offset - 1
      withProgress(message = "Processing", expr = {
        data <- RSQLite::dbGetQuery(
          conn$active_db,
          data_fetch_query(conn$active_table, table_info$number_rows, table_info$offset)
        )
        table_info$raw_df <- data
        table_info$not_numeric <- sapply(names(table_info$raw_df), function(x) !is.numeric(table_info$raw_df[[x]]))
      })
    }, error = function(err) {
      showNotification(ui = "Please specify a valid value first.", duration = 3, type = "error")
    })
  })
  
 ## Auto-Fetch Data When Table Changes
  
  observeEvent(conn$active_table, {
    if (conn$active_table != "") {
      withProgress(message = "Processing", expr = {
        data <- RSQLite::dbGetQuery(
          conn$active_db,
          data_fetch_query(conn$active_table, table_info$number_rows, table_info$offset)
        )
        table_info$raw_df <- data
        table_info$not_numeric <- sapply(names(table_info$raw_df), function(x) !is.numeric(table_info$raw_df[[x]]))
      })
      table_info$total_rows <- as.integer(RSQLite::dbGetQuery(conn$active_db, total_rows_query(conn$active_table)))
    } else {
      table_info$raw_df <- NULL
    }
  })
  
 ## Sampled Indices
  
  idx <- reactive({
    req(table_info$raw_df, input$sampleSize)
    n_available <- nrow(table_info$raw_df)
    sample_n <- min(input$sampleSize, n_available)
    if (input$sampleType == "first") {
      1:sample_n
    } else {
      set.seed(input$sampleSeed)
      sample(n_available, sample_n)
    }
  })
  
 ## Subset Data Frame
  
  df <- reactive({
    req(table_info$raw_df)
    table_info$raw_df[idx(), , drop = FALSE]
  })
  
  ##Automatic Mode Column Type Logic
  
  plot_type <- reactive({
    if (!is.null(table_info$raw_df) && !is.null(input$x_axis) && input$x_axis != "" && !is.null(input$y_axis)) {
      if (input$y_axis != "None") {
        is.numeric(table_info$raw_df[[input$x_axis]]) + is.numeric(table_info$raw_df[[input$y_axis]])
      } else {
        -1
      }
    } else {
      -2
    }
  })
  
 ## Update Chart Type Dropdown ONLY When in Automatic Mode
  
  observeEvent(list(plot_type(), viz_mode()), {
    if (!is.null(table_info$raw_df) && viz_mode() == "auto") {
      if (plot_type() == 2) {
        updateSelectInput(session, inputId = "types_of_charts", choices = c("scatter"))
      } else if (plot_type() == 1) {
        updateSelectInput(session, inputId = "types_of_charts", choices = c("box", "bar"))
      } else if (plot_type() == 0) {
        updateSelectInput(session, inputId = "types_of_charts", choices = c("heatmap"))
      } else if (plot_type() == -1) {
        updateSelectInput(session, inputId = "types_of_charts", choices = c("bar", "pie"))
      }
    }
  }, ignoreNULL = TRUE)
  
  ##Render Plot (Automatic Mode vs Customization Mode)
  
  output$plot <- renderPlotly({
    req(table_info$raw_df, input$x_axis, input$y_axis, input$types_of_charts)
    current_df <- df()
    req(nrow(current_df) > 0, input$x_axis %in% names(current_df))
    x_data <- current_df[[input$x_axis]]
    y_data <- if (input$y_axis != "None" && input$y_axis %in% names(current_df)) current_df[[input$y_axis]] else NULL
    ## Auto-Title Generation
    mean_info <- ""
    if (is.numeric(x_data)) {
      mean_info <- paste0(" | Mean ", input$x_axis, " = ", round(mean(x_data, na.rm = TRUE), 2))
    } else if (!is.null(y_data) && is.numeric(y_data)) {
      mean_info <- paste0(" | Mean ", input$y_axis, " = ", round(mean(y_data, na.rm = TRUE), 2))
    }
    auto_title_text <- paste0(
      "Title: ", tools::toTitleCase(input$types_of_charts),
      " (", input$x_axis, ifelse(!is.null(y_data) && input$types_of_charts != "pie", paste0(" vs ", input$y_axis), ""), ")",
      mean_info
    )
    ## ==========================================================
    ## MODE 1: AUTOMATIC GRAPH (Original GSoC Logic)
    ## ==========================================================
    if (viz_mode() == "auto") {
      color_data <- if (!is.null(input$color) && input$color != "None" && input$color %in% names(current_df)) current_df[[input$color]] else NULL
      p <- if (plot_type() == 2) {
        plot_ly(height = 540) %>%
          add_trace(x = x_data, y = y_data, type = "scatter", mode = "markers", showlegend = FALSE, color = color_data)
      } else if (plot_type() == 1) {
        plot_ly(height = 540, y = y_data, x = x_data, type = input$types_of_charts, showlegend = FALSE, boxpoints = "all", color = color_data)
      } else if (plot_type() == 0) {
        temp_df <- current_df %>%
          group_by(across(all_of(c(input$x_axis, input$y_axis)))) %>%
          summarise(count = n(), .groups = "drop")
        plot_ly(height = 540, x = temp_df[[input$x_axis]], y = temp_df[[input$y_axis]], z = temp_df$count, type = "heatmap")
      } else if (plot_type() == -1) {
        temp_df <- current_df %>% count(.data[[input$x_axis]])
        if (input$types_of_charts == "pie") {
          plot_ly(height = 540, labels = temp_df[[input$x_axis]], values = temp_df$n, type = "pie")
        } else {
          plot_ly(height = 540, x = temp_df[[input$x_axis]], y = temp_df$n, type = "bar")
        }
      }
      p %>%
        layout(
          title = list(text = auto_title_text, x = 0),
          margin = list(t = 55),
          xaxis = list(title = input$x_axis),
          yaxis = list(title = ifelse(is.null(y_data), "Count", input$y_axis))
        ) %>%
        config(displayModeBar = TRUE, displaylogo = FALSE)
      ## ==========================================================
      ## MODE 2: CUSTOMIZATION GRAPH (All Charts, Title Prefix, Legend Toggle)
      ## ==========================================================
    } else {
      color_map <- c(
        "Emerald Green" = "#10B981",
        "Ocean Blue"    = "#3B82F6",
        "Crimson Red"   = "#EF4444",
        "Amber Orange"  = "#F59E0B",
        "Royal Purple"  = "#8B5CF6",
        "Teal"          = "#14B8A6",
        "Charcoal"      = "#374151"
      )
      sel_col <- if (!is.null(input$solid_color) && input$solid_color %in% names(color_map)) input$solid_color else "Emerald Green"
      hex_color <- color_map[[sel_col]]
      ## Always Prefix "Title: " When User Enters Custom Title
      final_title <- if (!is.null(input$custom_title) && trimws(input$custom_title) != "") {
        paste0("Title: ", trimws(input$custom_title))
      } else {
        auto_title_text
      }
      ## Strictly Follow Show Legend Checkbox (TRUE = Show, FALSE = Hide)
      show_leg <- isTRUE(input$show_legend)
      ctype <- input$types_of_charts
      p <- if (ctype == "pie") {
        if (!is.null(y_data) && is.numeric(y_data)) {
          pie_df <- current_df %>%
            group_by(across(all_of(input$x_axis))) %>%
            summarise(val = sum(.data[[input$y_axis]], na.rm = TRUE), .groups = "drop")
          plot_ly(height = 540, labels = pie_df[[input$x_axis]], values = pie_df$val, type = "pie", showlegend = show_leg)
        } else {
          pie_df <- current_df %>% count(.data[[input$x_axis]])
          plot_ly(height = 540, labels = pie_df[[input$x_axis]], values = pie_df$n, type = "pie", showlegend = show_leg)
        }
      } else if (ctype == "scatter") {
        plot_ly(height = 540, x = x_data, y = y_data, type = "scatter", mode = "markers",
                name = input$y_axis, showlegend = show_leg,
                marker = list(color = hex_color, size = 8))
      } else if (ctype == "line") {
        plot_ly(height = 540, x = x_data, y = y_data, type = "scatter", mode = "lines+markers",
                name = input$y_axis, showlegend = show_leg,
                line = list(color = hex_color, width = 3),
                marker = list(color = hex_color, size = 6))
      } else if (ctype == "bar") {
        plot_ly(height = 540, x = x_data, y = y_data, type = "bar",
                name = input$y_axis, showlegend = show_leg,
                marker = list(color = hex_color))
      } else if (ctype == "box") {
        plot_ly(height = 540, x = x_data, y = y_data, type = "box",
                name = input$y_axis, showlegend = show_leg,
                marker = list(color = hex_color), line = list(color = hex_color), fillcolor = hex_color)
      } else if (ctype == "histogram") {
        plot_ly(height = 540, x = x_data, type = "histogram",
                name = input$x_axis, showlegend = show_leg,
                marker = list(color = hex_color))
      } else {
        temp_df <- current_df %>%
          group_by(across(all_of(c(input$x_axis, input$y_axis)))) %>%
          summarise(count = n(), .groups = "drop")
        plot_ly(height = 540, x = temp_df[[input$x_axis]], y = temp_df[[input$y_axis]], z = temp_df$count,
                type = "heatmap", showscale = show_leg)
      }
      if (ctype == "pie") {
        p %>%
          layout(
            title = list(text = final_title, x = 0),
            margin = list(t = 55),
            showlegend = show_leg
          ) %>%
          config(displayModeBar = TRUE, displaylogo = FALSE)
      } else {
        p %>%
          layout(
            title = list(text = final_title, x = 0),
            margin = list(t = 55),
            xaxis = list(title = input$x_axis),
            yaxis = list(title = ifelse(is.null(y_data), "Count", input$y_axis)),
            showlegend = show_leg
          ) %>%
          config(displayModeBar = TRUE, displaylogo = FALSE)
      }
    }
  })
}