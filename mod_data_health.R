#' data_health UI Function
#'
#' @description A shiny Module for Automated Data Health Auditing & Sanitization.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList
#' @import dplyr DT
mod_data_health_ui <- function(id) {
  ns <- NS(id)
  tabPanel(
    title = "Data Health",
    div(
      style = "padding: 10px 20px 20px 20px;",
      
      ## 1. Header & Refresh Button
      fluidRow(
        column(
          width = 8,
          h3(textOutput(ns("health_heading")), style = "margin-top: 5px; font-weight: 600;"),
          p("Automated data quality audit for missing values, duplicate records, and column anomalies.",
            style = "color: #6c757d; margin-bottom: 10px;")
        ),
        column(
          width = 4,
          style = "text-align: right; margin-top: 10px;",
          actionButton(
            ns("refresh_health"),
            "🔄 Re-Scan Table",
            class = "btn-primary",
            style = "font-weight: bold;"
          )
        )
      ),
      hr(style = "margin: 8px 0 15px 0;"),
      
      ## 2. Top KPI Cards (Health Score, Total Rows, Missing Cells, Duplicate Rows)
      uiOutput(ns("kpi_cards_ui")),
      
      hr(style = "margin: 15px 0;"),
      
      ## 3. Main Split: Column Health Table (Left 8) + Auto-Heal Actions (Right 4)
      fluidRow(
        column(
          width = 8,
          div(
            style = "background: #ffffff; border: 1px solid #dee2e6; border-radius: 8px; padding: 15px;",
            h4("Column-by-Column Diagnostic Report", style = "margin-top: 0; font-weight: 600;"),
            DT::dataTableOutput(ns("col_health_table"))
          )
        ),
        column(
          width = 4,
          div(
            style = "background-color: #f8f9fa; padding: 16px; border-radius: 8px; border: 1px solid #dee2e6;",
            h4("🛠️ One-Click Auto-Heal", style = "margin-top: 0; font-weight: 600;"),
            p("Sanitize active SQLite table directly:", style = "color: #495057; font-size: 13px;"),
            hr(style = "margin: 10px 0;"),
            
            ## Action 1: Remove Duplicate Rows
            actionButton(
              ns("btn_remove_dups"),
              "🧹 Remove Duplicate Rows",
              class = "btn-warning",
              style = "width: 100%; font-weight: bold; margin-bottom: 10px; text-align: left;"
            ),
            
            ## Action 2: Impute Missing Numeric Values with Column Mean
            actionButton(
              ns("btn_impute_mean"),
              "📊 Fill Numeric Nulls (Mean)",
              class = "btn-info",
              style = "width: 100%; font-weight: bold; margin-bottom: 10px; text-align: left;"
            ),
            
            ## Action 3: Drop Rows with Any Missing Values
            actionButton(
              ns("btn_drop_na"),
              "✂️ Drop Incomplete Rows",
              class = "btn-danger",
              style = "width: 100%; font-weight: bold; text-align: left;"
            ),
            
            hr(style = "margin: 12px 0;"),
            tags$small("Note: Changes update the active SQLite table immediately.", style = "color: #6c757d;")
          )
        )
      )
    )
  )
}

#' data_health Server Functions
#'
#' @noRd 
mod_data_health_server <- function(input, output, session, conn) {
  ns <- session$ns
  
  ## Reactive Store for Active Table Data
  health_data <- reactiveValues(df = NULL)
  
  ## Helper Function to Fetch Full Table Safely
  load_table_data <- function() {
    req(conn$active_db, conn$active_table)
    if (conn$active_table != "") {
      query <- sprintf('SELECT * FROM "%s"', conn$active_table)
      df <- RSQLite::dbGetQuery(conn$active_db, query)
      ## Convert empty strings "" to NA for accurate missing value auditing
      df[] <- lapply(df, function(col) {
        if (is.character(col)) {
          col[trimws(col) == ""] <- NA
        }
        col
      })
      health_data$df <- df
    }
  }
  
  ## Auto-Load When Table Changes or Refresh Button Clicked
  observeEvent(conn$active_table, {
    load_table_data()
  })
  
  observeEvent(input$refresh_health, {
    load_table_data()
    showNotification("Data Health scan refreshed!", type = "message", duration = 2)
  })
  
  ## Heading Output
  output$health_heading <- renderText({
    paste0("Data Health Audit - ", conn$active_table)
  })
  
  ## Compute Overall Health Metrics
  metrics <- reactive({
    req(health_data$df)
    df <- health_data$df
    n_rows <- nrow(df)
    n_cols <- ncol(df)
    total_cells <- max(1, n_rows * n_cols)
    
    missing_cells <- sum(is.na(df))
    dup_rows <- sum(duplicated(df))
    complete_rows <- sum(complete.cases(df))
    
    ## Health Score Formula (Penalizes missing cells & duplicate rows)
    missing_penalty <- (missing_cells / total_cells) * 60
    dup_penalty <- (dup_rows / max(1, n_rows)) * 40
    score <- max(0, round(100 - missing_penalty - dup_penalty, 1))
    
    list(
      score = score,
      n_rows = n_rows,
      missing_cells = missing_cells,
      dup_rows = dup_rows,
      complete_pct = round((complete_rows / max(1, n_rows)) * 100, 1)
    )
  })
  
  ## Render Top KPI Summary Cards
  output$kpi_cards_ui <- renderUI({
    m <- metrics()
    score_color <- if (m$score >= 85) "#10B981" else if (m$score >= 60) "#F59E0B" else "#EF4444"
    score_label <- if (m$score >= 85) "Healthy" else if (m$score >= 60) "Needs Attention" else "Critical"
    
    fluidRow(
      column(
        width = 3,
        div(
          style = sprintf("background: #ffffff; border-left: 5px solid %s; border-top: 1px solid #dee2e6; border-right: 1px solid #dee2e6; border-bottom: 1px solid #dee2e6; border-radius: 6px; padding: 12px;", score_color),
          tags$small("OVERALL HEALTH SCORE", style = "font-weight: bold; color: #6c757d;"),
          h3(paste0(m$score, "% (", score_label, ")"), style = sprintf("margin: 5px 0 0 0; font-weight: bold; color: %s;", score_color))
        )
      ),
      column(
        width = 3,
        div(
          style = "background: #ffffff; border-left: 5px solid #3B82F6; border-top: 1px solid #dee2e6; border-right: 1px solid #dee2e6; border-bottom: 1px solid #dee2e6; border-radius: 6px; padding: 12px;",
          tags$small("TOTAL RECORDS", style = "font-weight: bold; color: #6c757d;"),
          h3(format(m$n_rows, big.mark = ","), style = "margin: 5px 0 0 0; font-weight: bold; color: #212529;")
        )
      ),
      column(
        width = 3,
        div(
          style = "background: #ffffff; border-left: 5px solid #F59E0B; border-top: 1px solid #dee2e6; border-right: 1px solid #dee2e6; border-bottom: 1px solid #dee2e6; border-radius: 6px; padding: 12px;",
          tags$small("MISSING VALUES (NULL/NA)", style = "font-weight: bold; color: #6c757d;"),
          h3(format(m$missing_cells, big.mark = ","), style = "margin: 5px 0 0 0; font-weight: bold; color: #212529;")
        )
      ),
      column(
        width = 3,
        div(
          style = "background: #ffffff; border-left: 5px solid #8B5CF6; border-top: 1px solid #dee2e6; border-right: 1px solid #dee2e6; border-bottom: 1px solid #dee2e6; border-radius: 6px; padding: 12px;",
          tags$small("DUPLICATE ROWS", style = "font-weight: bold; color: #6c757d;"),
          h3(format(m$dup_rows, big.mark = ","), style = "margin: 5px 0 0 0; font-weight: bold; color: #212529;")
        )
      )
    )
  })
  
  ## Render Column-by-Column Diagnostic Table
  output$col_health_table <- DT::renderDataTable({
    req(health_data$df)
    df <- health_data$df
    n_rows <- max(1, nrow(df))
    
    report <- do.call(rbind, lapply(names(df), function(col_name) {
      col_vec <- df[[col_name]]
      miss_cnt <- sum(is.na(col_vec))
      miss_pct <- round((miss_cnt / n_rows) * 100, 1)
      uniq_cnt <- length(unique(na.omit(col_vec)))
      
      status <- if (miss_pct == 0) {
        "🟢 Healthy"
      } else if (miss_pct <= 15) {
        "🟡 Warning"
      } else {
        "🔴 Critical"
      }
      
      data.frame(
        Column = col_name,
        Type = class(col_vec)[1],
        Missing_Count = miss_cnt,
        Missing_Pct = paste0(miss_pct, "%"),
        Unique_Values = uniq_cnt,
        Status = status,
        stringsAsFactors = FALSE
      )
    }))
    
    DT::datatable(
      report,
      rownames = FALSE,
      options = list(pageLength = 8, dom = "tp", scrollX = TRUE)
    )
  })
  
  ## Auto-Heal 1: Remove Duplicate Rows
  observeEvent(input$btn_remove_dups, {
    req(health_data$df, conn$active_db, conn$active_table)
    df <- health_data$df
    dup_cnt <- sum(duplicated(df))
    if (dup_cnt == 0) {
      showNotification("No duplicate rows found!", type = "message", duration = 3)
      return()
    }
    clean_df <- df[!duplicated(df), , drop = FALSE]
    RSQLite::dbWriteTable(conn$active_db, conn$active_table, clean_df, overwrite = TRUE)
    load_table_data()
    showNotification(paste0("Removed ", dup_cnt, " duplicate rows!"), type = "message", duration = 3)
  })
  
  ## Auto-Heal 2: Fill Numeric Nulls with Mean
  observeEvent(input$btn_impute_mean, {
    req(health_data$df, conn$active_db, conn$active_table)
    df <- health_data$df
    changed <- FALSE
    for (col_name in names(df)) {
      if (is.numeric(df[[col_name]]) && any(is.na(df[[col_name]]))) {
        col_mean <- round(mean(df[[col_name]], na.rm = TRUE), 2)
        df[[col_name]][is.na(df[[col_name]])] <- col_mean
        changed <- TRUE
      }
    }
    if (!changed) {
      showNotification("No missing numeric values to fill!", type = "message", duration = 3)
      return()
    }
    RSQLite::dbWriteTable(conn$active_db, conn$active_table, df, overwrite = TRUE)
    load_table_data()
    showNotification("Filled missing numeric cells with column means!", type = "message", duration = 3)
  })
  
  ## Auto-Heal 3: Drop Incomplete Rows
  observeEvent(input$btn_drop_na, {
    req(health_data$df, conn$active_db, conn$active_table)
    df <- health_data$df
    na_rows <- sum(!complete.cases(df))
    if (na_rows == 0) {
      showNotification("All rows are already complete!", type = "message", duration = 3)
      return()
    }
    clean_df <- df[complete.cases(df), , drop = FALSE]
    RSQLite::dbWriteTable(conn$active_db, conn$active_table, clean_df, overwrite = TRUE)
    load_table_data()
    showNotification(paste0("Dropped ", na_rows, " incomplete rows!"), type = "message", duration = 3)
  })
}
