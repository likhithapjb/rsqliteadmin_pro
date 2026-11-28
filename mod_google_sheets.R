#' google_sheets UI Function
#'
#' @description A shiny Module for Live Shop Counter POS Entry, Multi-Source Sync & Daily/Weekly/Monthly Sales Analytics.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
#' @importFrom RSQLite dbWriteTable dbListTables dbGetQuery
#' @import DT
mod_google_sheets_ui <- function(id) {
  ns <- NS(id)
  tabPanel(
    title = "Business Sync",
    div(
      style = "padding: 12px 20px 20px 20px;",
      
      # 1. Header + Period Filter (Today / Weekly / Monthly / All Time)
      fluidRow(
        column(
          width = 6,
          h3("🏪 Live Shop Counter & Business Sync", style = "margin-top: 5px; font-weight: 600;"),
          p("Scan or enter live counter sales, sync Google Sheets, or upload files to track Daily, Weekly & Monthly profit.",
            style = "color: #6c757d; margin-bottom: 8px;")
        ),
        column(
          width = 6,
          style = "text-align: right; margin-top: 8px;",
          div(
            style = "display: inline-flex; align-items: center; gap: 12px;",
            radioButtons(
              inputId = ns("report_period"),
              label = NULL,
              choices = c("Today" = "today", "Weekly (7d)" = "week", "Monthly (30d)" = "month", "All Time" = "all"),
              selected = "today",
              inline = TRUE
            ),
            checkboxInput(
              inputId = ns("auto_sync_toggle"),
              label = "⏱️ Auto-Sync (15s)",
              value = FALSE
            )
          )
        )
      ),
      hr(style = "margin: 6px 0 15px 0;"),
      
      # 2. Main Split: Live Counter & Sources (Left 5) + Live KPIs, Category Breakdown & Records (Right 7)
      fluidRow(
        column(
          width = 5,
          div(
            style = "background-color: #f8f9fa; padding: 15px; border-radius: 8px; border: 1px solid #dee2e6;",
            
            # Target Table Name
            fluidRow(
              column(
                width = 7,
                textInput(
                  inputId = ns("gs_table_name"),
                  label = "Active Shop Table Name:",
                  value = "live_shop_sales",
                  width = "100%"
                )
              ),
              column(
                width = 5,
                style = "margin-top: 25px;",
                actionButton(
                  inputId = ns("btn_load_existing"),
                  label = "📂 Load Table",
                  class = "btn-default",
                  style = "width: 100%; font-weight: 600;"
                )
              )
            ),
            
            # 4 Input Modes: Live Counter Entry | Google Sheet | File Upload | Quick Paste
            tabsetPanel(
              id = ns("source_tabs"),
              type = "pills",
              
              # Mode 1: Live Counter / Barcode Scan Entry
              tabPanel(
                title = "⚡ Live Counter",
                div(
                  style = "padding-top: 12px;",
                  fluidRow(
                    column(
                      width = 7,
                      textInput(
                        inputId = ns("pos_item"),
                        label = "Item Name / Barcode Scan:",
                        placeholder = "Scan barcode or type e.g., Chocolate",
                        width = "100%"
                      )
                    ),
                    column(
                      width = 5,
                      selectInput(
                        inputId = ns("pos_category"),
                        label = "Area / Category:",
                        choices = c("Groceries", "Snacks", "Beverages", "Dairy & Bakery", "Household", "Other"),
                        selected = "Snacks",
                        width = "100%"
                      )
                    )
                  ),
                  fluidRow(
                    column(
                      width = 4,
                      numericInput(
                        inputId = ns("pos_orig_price"),
                        label = "Original Cost (₹):",
                        value = 80,
                        min = 0,
                        width = "100%"
                      )
                    ),
                    column(
                      width = 4,
                      numericInput(
                        inputId = ns("pos_sell_price"),
                        label = "Selling Price (₹):",
                        value = 100,
                        min = 0,
                        width = "100%"
                      )
                    ),
                    column(
                      width = 4,
                      numericInput(
                        inputId = ns("pos_qty"),
                        label = "Qty:",
                        value = 1,
                        min = 1,
                        width = "100%"
                      )
                    )
                  ),
                  actionButton(
                    inputId = ns("btn_add_pos_sale"),
                    label = "➕ Record Live Sale",
                    class = "btn-success",
                    style = "width: 100%; font-weight: bold; padding: 9px; font-size: 14px;"
                  )
                )
              ),
              
              # Mode 2: Google Sheet Link
              tabPanel(
                title = "🌐 Google Sheet",
                div(
                  style = "padding-top: 12px;",
                  tags$label("Published CSV Link:", style = "font-weight: bold; font-size: 12px;"),
                  textInput(
                    inputId = ns("gs_url"),
                    label = NULL,
                    placeholder = "https://google.com",
                    width = "100%"
                  ),
                  div(
                    style = "display: flex; gap: 8px;",
                    actionButton(
                      inputId = ns("btn_connect_sync"),
                      label = "⚡ Connect & Sync",
                      class = "btn-success",
                      style = "flex: 1; font-weight: bold;"
                    ),
                    actionButton(
                      inputId = ns("btn_resync_now"),
                      label = "🔄 Re-Sync",
                      class = "btn-primary",
                      style = "font-weight: bold;"
                    )
                  )
                )
              ),
              
              # Mode 3: Local File Upload (Supports up to 200 MB / 1M+ rows)
              tabPanel(
                title = "📁 Upload File",
                div(
                  style = "padding-top: 12px;",
                  fileInput(
                    inputId = ns("local_data_file"),
                    label = "Choose CSV / TSV / TXT File (Up to 200 MB):",
                    accept = c(".csv", ".tsv", ".txt", "text/csv"),
                    width = "100%"
                  ),
                  actionButton(
                    inputId = ns("btn_sync_file"),
                    label = "📥 Import File to Table",
                    class = "btn-success",
                    style = "width: 100%; font-weight: bold;"
                  )
                )
              ),
              
              # Mode 4: Direct Copy-Paste
              tabPanel(
                title = "📋 Quick Paste",
                div(
                  style = "padding-top: 12px;",
                  textAreaInput(
                    inputId = ns("gs_paste_raw"),
                    label = NULL,
                    placeholder = "Copy rows from Excel/Sheets (Ctrl+C) and paste here...",
                    rows = 3,
                    width = "100%"
                  ),
                  actionButton(
                    inputId = ns("btn_sync_pasted"),
                    label = "📥 Sync Pasted Data",
                    class = "btn-info",
                    style = "width: 100%; font-weight: bold;"
                  )
                )
              )
            )
          )
        ),
        
        # Right Panel: Period KPI Scorecards + Category Breakdown + Live Records Table
        column(
          width = 7,
          style = "padding-left: 18px;",
          uiOutput(ns("biz_kpi_cards_ui")),
          uiOutput(ns("category_summary_ui")),
          div(
            style = "background: #ffffff; border: 1px solid #dee2e6; border-radius: 8px; padding: 14px; margin-top: 12px;",
            h4("📋 Live Sales & Synced Records", style = "margin-top: 0; font-weight: 600;"),
            uiOutput(ns("gs_status_banner_ui")),
            DT::dataTableOutput(ns("gs_preview_table"))
          )
        )
      )
    )
  )
}

#' google_sheets Server Function
#'
#' @noRd
mod_google_sheets_server <- function(input, output, session, conn) {
  ns <- session$ns
  
  # Allow large CSV/TSV uploads up to 200 MB (handles 76k+ rows easily)
  options(shiny.maxRequestSize = 200 * 1024^2)
  
  gs_state <- reactiveValues(
    df = NULL,
    last_sync = NULL,
    active_tbl = NULL,
    mapped_cols = list(sell = "", cost = "", qty = "", cat = "", date = ""),
    status_msg = "Use 'Live Counter' on the left to scan/enter sales, or sync a Google Sheet / CSV file.",
    status_type = "info"
  )
  
  action_gs_sync <- reactiveValues(synced_count = 0)
  
  # Automatically detect Revenue, Cost, Qty, Category & Date columns behind the scenes
  auto_detect_cols <- function(df) {
    cols <- names(df)
    low_cols <- tolower(cols)
    is_num <- sapply(df, is.numeric)
    num_cols <- cols[is_num]
    
    sell_match <- cols[grepl("sell|ammina|revenue|amount|total|price", low_cols) & !grepl("cost|orig|buy|purch", low_cols)]
    sel_sell <- if (length(sell_match) > 0) sell_match[1] else if (length(num_cols) > 0) num_cols[1] else ""
    
    cost_match <- cols[grepl("cost|orig|purch|base|mrp|buy_price", low_cols)]
    sel_cost <- if (length(cost_match) > 0) cost_match[1] else ""
    
    qty_match <- cols[grepl("qty|quant|units|count|pieces", low_cols) & is_num]
    sel_qty <- if (length(qty_match) > 0) qty_match[1] else ""
    
    cat_match <- cols[grepl("cat|area|dept|section|type|group", low_cols)]
    sel_cat <- if (length(cat_match) > 0) cat_match[1] else ""
    
    date_match <- cols[grepl("date|day|created", low_cols)]
    sel_date <- if (length(date_match) > 0) date_match[1] else ""
    
    gs_state$mapped_cols <- list(sell = sel_sell, cost = sel_cost, qty = sel_qty, cat = sel_cat, date = sel_date)
  }
  
  # Save dataframe to SQLite and update state
  save_synced_df <- function(fetched_df, tbl_name, silent = FALSE) {
    if (nrow(fetched_df) == 0 && ncol(fetched_df) == 0) {
      stop("The uploaded source appears to be empty.")
    }
    names(fetched_df) <- make.names(names(fetched_df), unique = TRUE)
    RSQLite::dbWriteTable(conn$active_db, tbl_name, fetched_df, overwrite = TRUE)
    
    gs_state$df <- fetched_df
    gs_state$last_sync <- format(Sys.time(), "%I:%M:%S %p")
    gs_state$active_tbl <- tbl_name
    gs_state$status_msg <- sprintf("✅ Active Table '%s' updated (%s total records) at %s.",
                                   tbl_name, format(nrow(fetched_df), big.mark = ","), gs_state$last_sync)
    gs_state$status_type <- "success"
    
    auto_detect_cols(fetched_df)
    action_gs_sync$synced_count <- action_gs_sync$synced_count + 1
    
    if (!silent) {
      showNotification(sprintf("✅ Saved %s records to '%s'!", format(nrow(fetched_df), big.mark = ","), tbl_name),
                       type = "message", duration = 2)
    }
  }
  
  # Load Existing Table from Active SQLite DB
  observeEvent(input$btn_load_existing, {
    if (is.null(conn$active_db)) {
      showNotification("⚠️ Please select a database from the left sidebar first!", type = "error", duration = 3)
      return()
    }
    tbl_name <- gsub("[^a-zA-Z0-9_]", "_", trimws(as.character(input$gs_table_name)))
    if (tbl_name %in% RSQLite::dbListTables(conn$active_db)) {
      df_existing <- RSQLite::dbGetQuery(conn$active_db, sprintf('SELECT * FROM "%s"', tbl_name))
      gs_state$df <- df_existing
      gs_state$active_tbl <- tbl_name
      gs_state$last_sync <- format(Sys.time(), "%I:%M:%S %p")
      gs_state$status_msg <- sprintf("📂 Loaded existing table '%s' (%s records).", tbl_name, format(nrow(df_existing), big.mark = ","))
      gs_state$status_type <- "info"
      auto_detect_cols(df_existing)
    } else {
      showNotification(sprintf("Table '%s' not found yet — add a sale or upload a file to create it!", tbl_name), type = "warning", duration = 3)
    }
  })
  
  # Mode 1: Live Counter / Barcode Scan Sale Entry
  observeEvent(input$btn_add_pos_sale, {
    if (is.null(conn$active_db)) {
      showNotification("⚠️ Please select a database from the left sidebar first!", type = "error", duration = 3)
      return()
    }
    item_val <- trimws(as.character(input$pos_item))
    if (item_val == "") {
      showNotification("⚠️ Scan barcode or enter item name first!", type = "warning", duration = 2)
      return()
    }
    
    tbl_name <- trimws(as.character(input$gs_table_name))
    if (tbl_name == "") tbl_name <- "live_shop_sales"
    tbl_name <- gsub("[^a-zA-Z0-9_]", "_", tbl_name)
    
    orig_p <- ifelse(is.na(input$pos_orig_price), 0, as.numeric(input$pos_orig_price))
    sell_p <- ifelse(is.na(input$pos_sell_price), 0, as.numeric(input$pos_sell_price))
    qty_v  <- ifelse(is.na(input$pos_qty) || input$pos_qty < 1, 1, as.integer(input$pos_qty))
    profit_v <- round((sell_p - orig_p) * qty_v, 2)
    
    new_row <- data.frame(
      Date = format(Sys.Date(), "%Y-%m-%d"),
      Time = format(Sys.time(), "%I:%M:%S %p"),
      Item = item_val,
      Category = as.character(input$pos_category),
      Original_Price = orig_p,
      Selling_Price = sell_p,
      Quantity = qty_v,
      Net_Profit = profit_v,
      stringsAsFactors = FALSE
    )
    
    updated_df <- new_row
    if (tbl_name %in% RSQLite::dbListTables(conn$active_db)) {
      existing_df <- RSQLite::dbGetQuery(conn$active_db, sprintf('SELECT * FROM "%s"', tbl_name))
      if (all(names(new_row) %in% names(existing_df))) {
        missing_cols <- setdiff(names(existing_df), names(new_row))
        for (mc in missing_cols) new_row[[mc]] <- NA
        new_row <- new_row[, names(existing_df), drop = FALSE]
        updated_df <- rbind(new_row, existing_df)
      }
    }
    
    save_synced_df(updated_df, tbl_name, silent = FALSE)
    updateTextInput(session, "pos_item", value = "")
  })
  
  # Mode 2: Google Sheet URL Sync
  perform_sheet_sync <- function(silent = FALSE) {
    if (is.null(conn$active_db)) {
      if (!silent) showNotification("⚠️ Please select a database from the left sidebar first!", type = "error", duration = 3)
      return()
    }
    url_clean <- trimws(as.character(input$gs_url))
    if (!grepl("docs\\.google\\.com/spreadsheets", url_clean)) {
      gs_state$status_msg <- "⚠️ Invalid URL — please paste a Google Sheets link."
      gs_state$status_type <- "danger"
      return()
    }
    
    candidate_urls <- c()
    if (grepl("output=csv|format=csv|tqx=out:csv", url_clean, fixed = FALSE)) {
      candidate_urls <- c(url_clean)
    } else if (grepl("/spreadsheets/d/e/", url_clean, fixed = TRUE)) {
      base_pub <- sub("[?#].*$", "", url_clean)
      base_pub <- sub("/pubhtml$", "/pub", base_pub)
      candidate_urls <- c(paste0(base_pub, "?output=csv"))
    } else if (grepl("/spreadsheets/d/", url_clean, fixed = TRUE)) {
      after_d <- sub(".*?/spreadsheets/d/", "", url_clean)
      sheet_id <- sub("[/?#].*$", "", after_d)
      gid_val <- "0"
      if (grepl("gid=", url_clean, fixed = TRUE)) {
        after_gid <- sub(".*?gid=", "", url_clean)
        gid_extracted <- sub("[^0-9].*$", "", after_gid)
        if (nchar(gid_extracted) > 0) gid_val <- gid_extracted
      }
      candidate_urls <- c(
        sprintf("https://google.com", sheet_id, gid_val),
        sprintf("https://google.com", sheet_id, gid_val)
      )
    }
    
    tbl_name <- gsub("[^a-zA-Z0-9_]", "_", trimws(as.character(input$gs_table_name)))
    if (tbl_name == "") tbl_name <- "live_shop_sales"
    
    tmp_csv <- tempfile(fileext = ".csv")
    on.exit(if (file.exists(tmp_csv)) unlink(tmp_csv), add = TRUE)
    
    tryCatch({
      success_fetch <- FALSE
      for (u in candidate_urls) {
        cmd_res <- suppressWarnings(
          system2("curl", args = c("-s", "-L", "-A", "Mozilla/5.0", "-o", shQuote(tmp_csv), shQuote(u)))
        )
        if (cmd_res == 0 && file.exists(tmp_csv) && file.info(tmp_csv)$size > 0) {
          first_line <- readLines(tmp_csv, n = 1, warn = FALSE)
          if (length(first_line) > 0 && !grepl("<!DOCTYPE html>|<html", first_line, ignore.case = TRUE)) {
            success_fetch <- TRUE
            break
          }
        }
      }
      if (!success_fetch) {
        stop("In Google Sheet: File -> Share -> Publish to web -> Select 'Comma-separated values (.csv)' -> Copy link!")
      }
      fetched_df <- utils::read.csv(tmp_csv, stringsAsFactors = FALSE, check.names = FALSE)
      save_synced_df(fetched_df, tbl_name, silent = silent)
    }, error = function(err) {
      gs_state$status_msg <- paste0("⚠️ Sync Notice — ", err$message)
      gs_state$status_type <- "danger"
    })
  }
  
  observeEvent(input$btn_connect_sync, { perform_sheet_sync(silent = FALSE) })
  observeEvent(input$btn_resync_now, { perform_sheet_sync(silent = FALSE) })
  
  # Mode 3: Local File Upload
  observeEvent(input$btn_sync_file, {
    if (is.null(conn$active_db)) {
      showNotification("⚠️ Please select a database from the left sidebar first!", type = "error", duration = 3)
      return()
    }
    req(input$local_data_file)
    tbl_name <- gsub("[^a-zA-Z0-9_]", "_", trimws(as.character(input$gs_table_name)))
    if (tbl_name == "") tbl_name <- tools::file_path_sans_ext(input$local_data_file$name)
    tryCatch({
      fetched_df <- as.data.frame(data.table::fread(input$local_data_file$datapath, showProgress = FALSE))
      save_synced_df(fetched_df, tbl_name, silent = FALSE)
    }, error = function(err) {
      gs_state$status_msg <- paste0("⚠️ File Upload Error — ", err$message)
      gs_state$status_type <- "danger"
    })
  })
  
  # Mode 4: Quick Paste
  observeEvent(input$btn_sync_pasted, {
    if (is.null(conn$active_db)) {
      showNotification("⚠️ Please select a database from the left sidebar first!", type = "error", duration = 3)
      return()
    }
    raw_txt <- trimws(as.character(input$gs_paste_raw))
    if (raw_txt == "") return()
    tbl_name <- gsub("[^a-zA-Z0-9_]", "_", trimws(as.character(input$gs_table_name)))
    if (tbl_name == "") tbl_name <- "live_shop_sales"
    tryCatch({
      sep_char <- if (grepl("\t", raw_txt, fixed = TRUE)) "\t" else ","
      con_txt <- textConnection(raw_txt)
      on.exit(close(con_txt), add = TRUE)
      fetched_df <- utils::read.delim(con_txt, sep = sep_char, stringsAsFactors = FALSE, check.names = FALSE)
      save_synced_df(fetched_df, tbl_name, silent = FALSE)
    }, error = function(err) {
      gs_state$status_msg <- paste0("⚠️ Paste Error — ", err$message)
      gs_state$status_type <- "danger"
    })
  })
  
 ## Auto-Sync Timer (15s)
  
  observe({
    req(input$auto_sync_toggle)
    invalidateLater(15000, session)
    isolate({
      if (trimws(as.character(input$gs_url)) != "" && !is.null(conn$active_db)) {
        perform_sheet_sync(silent = TRUE)
      }
    })
  })
  
 ## Filter Dataset by Selected Period
  
  filtered_period_df <- reactive({
    df <- gs_state$df
    if (is.null(df) || nrow(df) == 0) return(NULL)
    period <- input$report_period
    date_col <- gs_state$mapped_cols$date
    if (is.null(period) || period == "all" || is.null(date_col) || date_col == "" || !(date_col %in% names(df))) {
      return(df)
    }
    raw_d <- trimws(as.character(df[[date_col]]))
    parsed_dates <- tryCatch(
      as.Date(raw_d, tryFormats = c("%Y-%m-%d", "%d-%m-%Y", "%d/%m/%Y", "%m/%d/%Y")),
      error = function(e) rep(as.Date(NA), length(raw_d))
    )
    if (all(is.na(parsed_dates))) return(df)
    today_dt <- Sys.Date()
    keep_idx <- if (period == "today") {
      !is.na(parsed_dates) & parsed_dates == today_dt
    } else if (period == "week") {
      !is.na(parsed_dates) & parsed_dates >= (today_dt - 6)
    } else if (period == "month") {
      !is.na(parsed_dates) & parsed_dates >= (today_dt - 29)
    } else {
      rep(TRUE, nrow(df))
    }
    df[keep_idx, , drop = FALSE]
  })
  
  ##Compute Period Sales, Cost, Net Profit & Category Breakdown
  
  biz_metrics <- reactive({
    df <- filtered_period_df()
    if (is.null(df) || nrow(df) == 0) {
      return(list(total_rev = 0, total_cost = 0, net_profit = 0, tx_count = 0, has_cost = FALSE, cat_df = NULL))
    }
    mc <- gs_state$mapped_cols
    qty_vec <- rep(1, nrow(df))
    if (!is.null(mc$qty) && mc$qty != "" && mc$qty %in% names(df)) {
      q_num <- suppressWarnings(as.numeric(df[[mc$qty]]))
      q_num[is.na(q_num)] <- 1
      qty_vec <- q_num
    }
    sell_vec <- rep(0, nrow(df))
    if (!is.null(mc$sell) && mc$sell != "" && mc$sell %in% names(df)) {
      s_num <- suppressWarnings(as.numeric(df[[mc$sell]]))
      s_num[is.na(s_num)] <- 0
      sell_vec <- s_num * qty_vec
    }
    has_cost <- FALSE
    cost_vec <- rep(0, nrow(df))
    if (!is.null(mc$cost) && mc$cost != "" && mc$cost %in% names(df)) {
      c_num <- suppressWarnings(as.numeric(df[[mc$cost]]))
      c_num[is.na(c_num)] <- 0
      cost_vec <- c_num * qty_vec
      has_cost <- TRUE
    }
    total_rev <- round(sum(sell_vec, na.rm = TRUE), 2)
    total_cost <- round(sum(cost_vec, na.rm = TRUE), 2)
    net_profit <- if (has_cost) round(total_rev - total_cost, 2) else 0
    cat_df <- NULL
    if (!is.null(mc$cat) && mc$cat != "" && mc$cat %in% names(df)) {
      cats <- as.character(df[[mc$cat]])
      cats[is.na(cats) | trimws(cats) == ""] <- "Uncategorized"
      agg_rev <- tapply(sell_vec, cats, sum, na.rm = TRUE)
      agg_prof <- tapply(sell_vec - cost_vec, cats, sum, na.rm = TRUE)
      cat_df <- data.frame(
        Area = names(agg_rev),
        Sales = round(as.numeric(agg_rev), 2),
        Profit = if (has_cost) round(as.numeric(agg_prof), 2) else NA,
        stringsAsFactors = FALSE
      )
      cat_df <- cat_df[order(cat_df$Sales, decreasing = TRUE), , drop = FALSE]
    }
    list(
      total_rev = total_rev,
      total_cost = total_cost,
      net_profit = net_profit,
      tx_count = nrow(df),
      has_cost = has_cost,
      cat_df = cat_df
    )
  })
  
  ##Render 4 Business KPI Scorecards
  
  output$biz_kpi_cards_ui <- renderUI({
    m <- biz_metrics()
    profit_color <- if (m$net_profit >= 0) "#10B981" else "#EF4444"
    period_lbl <- switch(input$report_period,
                         "today" = "TODAY'S",
                         "week" = "WEEKLY",
                         "month" = "MONTHLY",
                         "ALL-TIME")
    fluidRow(
      column(
        width = 3,
        div(
          style = "background: #ffffff; border-left: 4px solid #3B82F6; border: 1px solid #dee2e6; border-radius: 6px; padding: 10px;",
          tags$small(paste0("💰 ", period_lbl, " SALES"), style = "font-weight: bold; color: #6c757d; font-size: 10px;"),
          h4(paste0("₹", format(m$total_rev, big.mark = ",")), style = "margin: 4px 0 0 0; font-weight: bold; color: #1e293b;")
        )
      ),
      column(
        width = 3,
        div(
          style = "background: #ffffff; border-left: 4px solid #F59E0B; border: 1px solid #dee2e6; border-radius: 6px; padding: 10px;",
          tags$small("🏷️ ORIGINAL COST", style = "font-weight: bold; color: #6c757d; font-size: 10px;"),
          h4(if (m$has_cost) paste0("₹", format(m$total_cost, big.mark = ",")) else "—",
             style = "margin: 4px 0 0 0; font-weight: bold; color: #1e293b;")
        )
      ),
      column(
        width = 3,
        div(
          style = sprintf("background: #ffffff; border-left: 4px solid %s; border: 1px solid #dee2e6; border-radius: 6px; padding: 10px;", profit_color),
          tags$small("📈 NET PROFIT", style = "font-weight: bold; color: #6c757d; font-size: 10px;"),
          h4(if (m$has_cost) paste0("₹", format(m$net_profit, big.mark = ",")) else "—",
             style = sprintf("margin: 4px 0 0 0; font-weight: bold; color: %s;", profit_color))
        )
      ),
      column(
        width = 3,
        div(
          style = "background: #ffffff; border-left: 4px solid #8B5CF6; border: 1px solid #dee2e6; border-radius: 6px; padding: 10px;",
          tags$small("🧾 BILLS / ITEMS", style = "font-weight: bold; color: #6c757d; font-size: 10px;"),
          h4(format(m$tx_count, big.mark = ","), style = "margin: 4px 0 0 0; font-weight: bold; color: #1e293b;")
        )
      )
    )
  })
  
 ## Render Category / Area Summary Pills
  
  output$category_summary_ui <- renderUI({
    m <- biz_metrics()
    req(m$cat_df)
    pills <- lapply(seq_len(min(12, nrow(m$cat_df))), function(i) {
      row_i <- m$cat_df[i, ]
      prof_txt <- if (!is.na(row_i$Profit)) sprintf(" | Profit: ₹%s", format(row_i$Profit, big.mark = ",")) else ""
      tags$span(
        style = "display: inline-block; background: #f1f5f9; border: 1px solid #cbd5e1; color: #0f172a; padding: 4px 10px; margin: 3px 5px 3px 0; border-radius: 14px; font-size: 12px;",
        tags$strong(row_i$Area),
        sprintf(": ₹%s%s", format(row_i$Sales, big.mark = ","), prof_txt)
      )
    })
    div(
      style = "background: #ffffff; border: 1px solid #dee2e6; border-radius: 8px; padding: 10px 14px; margin-top: 10px;",
      tags$small("🏷️ SALES BY AREA / CATEGORY:", style = "font-weight: bold; color: #475569; display: block; margin-bottom: 4px;"),
      div(pills)
    )
  })
  
  ##Status Banner
  
  output$gs_status_banner_ui <- renderUI({
    bg <- if (gs_state$status_type == "success") "#d1fae5" else if (gs_state$status_type == "danger") "#fee2e2" else "#e0f2fe"
    fg <- if (gs_state$status_type == "success") "#065f46" else if (gs_state$status_type == "danger") "#991b1b" else "#075985"
    div(
      style = sprintf("background: %s; color: %s; padding: 8px 12px; border-radius: 6px; font-size: 12px; font-weight: 600; margin-bottom: 10px;", bg, fg),
      gs_state$status_msg
    )
  })
  
##  Preview DataTable
  
  output$gs_preview_table <- DT::renderDataTable({
    df_show <- filtered_period_df()
    req(df_show)
    DT::datatable(
      df_show,
      rownames = FALSE,
      options = list(pageLength = 6, dom = "tp", scrollX = TRUE)
    )
  })
  return(action_gs_sync)
}