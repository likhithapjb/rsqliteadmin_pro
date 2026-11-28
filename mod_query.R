#' query UI Function
#'
#' @description A shiny Module with Sleek Natural Language Command Bar & SQL Editor.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @import RSQLite
#' @importFrom shiny NS
#' @importFrom shinyjqui jqui_resizable
#' @importFrom shinyAce aceEditor updateAceEditor
#' @importFrom DT DTOutput renderDT datatable

mod_query_ui <- function(id) {
  ns <- NS(id)
  tabPanel(
    title = "Query",
    
    ## Custom CSS & Enter-Key Support for Sleek Command Bar
    tags$head(
      tags$style(HTML(paste0("
        #", ns("cmd_bar_box"), " {
          background: linear-gradient(135deg, #1e293b 0%, #0f172a 100%);
          border-radius: 10px;
          padding: 14px 18px;
          margin-bottom: 16px;
          box-shadow: 0 4px 12px rgba(15, 23, 42, 0.15);
          color: #f8fafc;
        }
        #", ns("cmd_bar_box"), " label {
          color: #94a3b8 !important;
          font-size: 11px !important;
          text-transform: uppercase;
          letter-spacing: 0.5px;
          margin-bottom: 4px;
        }
        #", ns("cmd_bar_box"), " .form-control, #", ns("cmd_bar_box"), " .selectize-input {
          background-color: #334155 !important;
          border: 1px solid #475569 !important;
          color: #ffffff !important;
          border-radius: 6px !important;
        }
        #", ns("cmd_bar_box"), " .selectize-dropdown {
          background-color: #1e293b !important;
          color: #ffffff !important;
        }
        #", ns("cmd_bar_box"), " input::placeholder {
          color: #94a3b8 !important;
        }
        .sq-chip-btn {
          background: rgba(255, 255, 255, 0.1) !important;
          color: #e2e8f0 !important;
          border: 1px solid rgba(255, 255, 255, 0.2) !important;
          border-radius: 14px !important;
          padding: 2px 10px !important;
          font-size: 11px !important;
          margin-right: 5px;
          margin-top: 4px;
        }
        .sq-chip-btn:hover {
          background: #38bdf8 !important;
          color: #0f172a !important;
          font-weight: 600;
        }
      "))),
      tags$script(HTML(sprintf("
        $(document).on('keydown', '#%s', function(e) {
          if (e.key === 'Enter' || e.keyCode === 13) {
            e.preventDefault();
            $('#%s').click();
          }
        });
      ", ns("sq_prompt"), ns("sq_ask_run"))))
    ),
    
    column(
      width = 12,
      fluidRow(
        column(
          width = 12,
          h2("Query the Database", style = "margin-top: 10px; margin-bottom: 12px; font-weight: 600;")
        )
      ),
      
      ## 1. Sleek Always-Ready Natural Language Command Bar (Spotlight Style)
      div(
        id = ns("cmd_bar_box"),
        fluidRow(
          column(
            width = 3,
            selectInput(
              inputId = ns("sq_table"),
              label = "Target Table",
              choices = c(),
              width = "100%"
            )
          ),
          column(
            width = 7,
            textInput(
              inputId = ns("sq_prompt"),
              label = "Ask Database in Plain English (Press Enter)",
              placeholder = "e.g., show top 10 rows  |  average Price by Category  |  count rows by Region",
              width = "100%"
            )
          ),
          column(
            width = 2,
            style = "margin-top: 21px;",
            actionButton(
              inputId = ns("sq_ask_run"),
              label = "⚡ Ask & Run",
              class = "btn-info",
              style = "width: 100%; font-weight: bold; border-radius: 6px; height: 34px; color: #0f172a;"
            )
          )
        ),
        ## Quick Clickable Prompt Chips + Schema Columns Hint
        fluidRow(
          column(
            width = 12,
            div(
              style = "display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; margin-top: 2px;",
              div(uiOutput(ns("sq_quick_chips_ui"))),
              div(uiOutput(ns("sq_columns_hint_ui")))
            )
          )
        )
      ),
      
      ## 2. Original Resizable SQL Ace Editor (Auto-Populated by Command Bar or Manual SQL)
      fluidRow(column(
        width = 12,
        shinyjqui::jqui_resizable(
          shinyAce::aceEditor(
            outputId = ns("ace"),
            placeholder = "Enter SQL query here, or use the Smart Command Bar above...",
            mode = "sql",
            height = "180px"
          )
        )
      )),
      
      ## 3. Original Action Buttons
      fluidRow(
        column(
          width = 12,
          actionButton(inputId = ns("execute"),
                       label = "Execute Query"),
          actionButton(inputId = ns("recent_queries"),
                       label = "Recent Queries"),
          actionButton(inputId = ns("save_query"),
                       label = "Save Query"),
          actionButton(inputId = ns("saved_queries"),
                       label = "Show Saved Queries")
        )
      ),
      br(),
      fluidRow(column(width = 12, verbatimTextOutput(
        ns("display_error")
      ))),
      br(),
      fluidRow(uiOutput(ns(
        "query_results_ui"
      ))),
      br()
    )
  )
}

#' query Server Function
#'
#' @noRd

mod_query_server <- function(input, output, session, conn) {
  ns <- session$ns
  
  # Auto-Update Target Table Dropdown When Database Changes
  observe({
    if (!is.null(conn$active_db)) {
      tbls <- RSQLite::dbListTables(conn$active_db)
      sel_tbl <- if (!is.null(conn$active_table) && conn$active_table %in% tbls) {
        conn$active_table
      } else if (length(tbls) > 0) {
        tbls[1]
      } else {
        character(0)
      }
      updateSelectInput(session, "sq_table", choices = tbls, selected = sel_tbl)
    }
  })
  
  # Extract Active Table Schema
  sq_schema <- reactive({
    req(conn$active_db, input$sq_table)
    if (input$sq_table %in% RSQLite::dbListTables(conn$active_db)) {
      sample_df <- RSQLite::dbGetQuery(conn$active_db, sprintf('SELECT * FROM "%s" LIMIT 20', input$sq_table))
      cols <- names(sample_df)
      is_num <- sapply(sample_df, is.numeric)
      list(cols = cols, num_cols = cols[is_num], cat_cols = cols[!is_num])
    } else {
      NULL
    }
  })
  
  # Render Subtle Column Names Hint
  output$sq_columns_hint_ui <- renderUI({
    sch <- sq_schema()
    req(sch)
    cols_preview <- paste(head(sch$cols, 6), collapse = ", ")
    if (length(sch$cols) > 6) cols_preview <- paste0(cols_preview, "...")
    tags$small(
      style = "color: #94a3b8; font-size: 11px;",
      paste0("Columns: ", cols_preview)
    )
  })
  
  # Render Dynamic Clickable Prompt Chips
  output$sq_quick_chips_ui <- renderUI({
    sch <- sq_schema()
    req(sch)
    num_c <- if (length(sch$num_cols) > 0) sch$num_cols[1] else sch$cols[1]
    cat_c <- if (length(sch$cat_cols) > 0) sch$cat_cols[1] else sch$cols[1]
    
    tagList(
      tags$small("Try: ", style = "color: #94a3b8; margin-right: 4px;"),
      actionButton(ns("chip_1"), "Top 10 rows", class = "sq-chip-btn btn-xs"),
      actionButton(ns("chip_2"), paste0("Average ", num_c, " by ", cat_c), class = "sq-chip-btn btn-xs"),
      actionButton(ns("chip_3"), paste0("Count rows by ", cat_c), class = "sq-chip-btn btn-xs")
    )
  })
  
  # Schema-Aware English-to-SQL Compiler with Clear 1-Line Error + Actionable Suggestion
  translate_english_to_sql <- function(prompt_text, tbl_name, sch) {
    txt <- tolower(trimws(prompt_text))
    tbl_q <- sprintf('"%s"', tbl_name)
    cols <- sch$cols
    num_cols <- sch$num_cols
    cols_hint <- paste(head(cols, 5), collapse = ", ")
    
    # Total rows count for strict bounds checking
    total_cnt <- RSQLite::dbGetQuery(conn$active_db, sprintf('SELECT COUNT(*) AS cnt FROM %s', tbl_q))$cnt[1]
    
    # Case 1: Specific Nth Row Request (e.g., "12th row", "5th row", "row 12")
    nth_match <- regmatches(txt, regexec("(?:\\b(\\d+)(?:st|nd|rd|th)?\\s+row\\b|\\brow\\s+(?:number\\s+)?(\\d+)\\b)", txt))[[1]]
    if (length(nth_match) >= 2 && (nth_match[2] != "" || (length(nth_match) >= 3 && nth_match[3] != ""))) {
      row_num <- as.integer(ifelse(nth_match[2] != "", nth_match[2], nth_match[3]))
      if (is.na(row_num) || row_num < 1) {
        return(list(error = "⚠️ Invalid row number — please enter row 1 or higher."))
      }
      if (row_num > total_cnt) {
        return(list(
          error = sprintf("⚠️ Row %d doesn't exist — '%s' only has %d row%s (try row 1 to %d).",
                          row_num, tbl_name, total_cnt, ifelse(total_cnt == 1, "", "s"), total_cnt)
        ))
      }
      sql <- sprintf('SELECT * FROM %s LIMIT 1 OFFSET %d;', tbl_q, row_num - 1)
      return(list(sql = sql, error = NULL))
    }
    
    # Helper to match column names (case-insensitive & space/underscore tolerant)
    ordered_cols <- cols[order(nchar(cols), decreasing = TRUE)]
    find_cols <- function(str_val) {
      found <- c()
      for (cn in ordered_cols) {
        cl <- tolower(cn)
        cs <- gsub("_", " ", cl)
        if (grepl(cl, str_val, fixed = TRUE) || grepl(cs, str_val, fixed = TRUE)) {
          found <- c(found, cn)
        }
      }
      unique(found)
    }
    
    # Case 2: Limit Detection (e.g., "top 12", "first 15", "show 12 rows")
    limit_val <- NULL
    lm <- regmatches(txt, regexec("(?:top|first|limit|show)\\s+(\\d+)", txt))[[1]]
    if (length(lm) >= 2) {
      limit_val <- as.integer(lm[2])
      if (limit_val > total_cnt) {
        return(list(
          error = sprintf("⚠️ Cannot show %d rows — '%s' only has %d row%s total (try 'show top %d rows').",
                          limit_val, tbl_name, total_cnt, ifelse(total_cnt == 1, "", "s"), total_cnt)
        ))
      }
    }
    
    # Case 3: Aggregation Detection
    agg_fn <- NULL
    if (grepl("\\b(average|avg|mean)\\b", txt)) agg_fn <- "AVG"
    else if (grepl("\\b(sum|total)\\b", txt)) agg_fn <- "SUM"
    else if (grepl("\\b(count|how many|number of)\\b", txt)) agg_fn <- "COUNT"
    else if (grepl("\\b(max|maximum|highest)\\b", txt) && !grepl("highest first", txt)) agg_fn <- "MAX"
    else if (grepl("\\b(min|minimum|lowest)\\b", txt) && !grepl("lowest first", txt)) agg_fn <- "MIN"
    
    # Case 4: Group By Detection
    grp_col <- NULL
    if (grepl("\\bby\\b", txt)) {
      after_by <- sub(".*\\bby\\b", "", txt)
      bc <- find_cols(after_by)
      if (length(bc) == 0) {
        return(list(
          error = sprintf("⚠️ Grouping column not found in '%s' — try grouping by: %s.", tbl_name, cols_hint)
        ))
      }
      grp_col <- bc[1]
    }
    
    # Case 5: WHERE Condition Detection
    where_sql <- ""
    if (grepl("\\bwhere\\b", txt)) {
      after_w <- sub(".*\\bwhere\\b", "", txt)
      after_w <- sub("\\b(order by|sort by|top|first|limit|highest|lowest).*$", "", after_w)
      wc <- find_cols(after_w)
      if (length(wc) == 0) {
        return(list(
          error = sprintf("⚠️ Filter column not found in '%s' — try filtering by: %s.", tbl_name, cols_hint)
        ))
      }
      tc <- wc[1]
      op_m <- regmatches(after_w, regexec("(>=|<=|>|<|=|!=)\\s*([0-9.]+)", after_w))[[1]]
      if (length(op_m) >= 3) {
        where_sql <- sprintf('WHERE "%s" %s %s', tc, op_m[2], op_m[3])
      } else if (grepl("greater than|more than|above", after_w)) {
        nm <- regmatches(after_w, regexec("([0-9.]+)", after_w))[[1]]
        if (length(nm) >= 2) where_sql <- sprintf('WHERE "%s" > %s', tc, nm[2])
      } else if (grepl("less than|below|under", after_w)) {
        nm <- regmatches(after_w, regexec("([0-9.]+)", after_w))[[1]]
        if (length(nm) >= 2) where_sql <- sprintf('WHERE "%s" < %s', tc, nm[2])
      } else {
        sm <- regmatches(after_w, regexec("(?:=|is|equals)\\s*['\"]?([a-zA-Z0-9_ -]+)['\"]?", after_w))[[1]]
        if (length(sm) >= 2) {
          where_sql <- sprintf("WHERE LOWER(\"%s\") = '%s'", tc, tolower(trimws(sm[2])))
        } else {
          return(list(
            error = sprintf("⚠️ Incomplete filter on '%s' — try: where %s > 100 or where %s = value.", tc, tc, tc)
          ))
        }
      }
    }
    
    mentioned <- find_cols(txt)
    
    # Case 6: Reject Unrecognized Prompts with Actionable Column Hint
    is_generic_show <- grepl("\\b(all|rows|everything|data|records|preview|sample)\\b", txt)
    if (is.null(agg_fn) && length(mentioned) == 0 && where_sql == "" && is.null(limit_val) && !is_generic_show) {
      return(list(
        error = sprintf("⚠️ Column or keyword not found in '%s' — try using columns like: %s.", tbl_name, cols_hint)
      ))
    }
    
    if (!is.null(agg_fn)) {
      metric_candidates <- setdiff(mentioned, grp_col)
      m_col <- if (length(metric_candidates) > 0) metric_candidates[1] else if (length(num_cols) > 0) num_cols[1] else cols[1]
      agg_expr <- if (agg_fn == "COUNT") {
        "COUNT(*) AS total_count"
      } else {
        sprintf('ROUND(%s("%s"), 2) AS %s_%s', agg_fn, m_col, tolower(agg_fn), gsub(" ", "_", m_col))
      }
      
      if (!is.null(grp_col)) {
        ord <- if (grepl("lowest|asc", txt)) "ORDER BY 2 ASC" else "ORDER BY 2 DESC"
        sql <- paste(sprintf('SELECT "%s", %s FROM %s', grp_col, agg_expr, tbl_q), where_sql, sprintf('GROUP BY "%s"', grp_col), ord)
      } else {
        sql <- paste(sprintf("SELECT %s FROM %s", agg_expr, tbl_q), where_sql)
      }
    } else {
      sel_cols <- if (length(mentioned) > 0 && !is_generic_show) {
        paste(sprintf('"%s"', mentioned), collapse = ", ")
      } else {
        "*"
      }
      ord <- ""
      if (grepl("highest|descending|desc", txt) && length(mentioned) > 0) {
        oc <- if (length(intersect(mentioned, num_cols)) > 0) intersect(mentioned, num_cols)[1] else mentioned[1]
        ord <- sprintf('ORDER BY "%s" DESC', oc)
      } else if (grepl("lowest|ascending|asc", txt) && length(mentioned) > 0) {
        oc <- if (length(intersect(mentioned, num_cols)) > 0) intersect(mentioned, num_cols)[1] else mentioned[1]
        ord <- sprintf('ORDER BY "%s" ASC', oc)
      }
      sql <- paste(sprintf("SELECT %s FROM %s", sel_cols, tbl_q), where_sql, ord)
    }
    
    if (!is.null(limit_val)) {
      sql <- paste(sql, sprintf("LIMIT %d", limit_val))
    } else if (is.null(agg_fn)) {
      sql <- paste(sql, "LIMIT 50")
    }
    
    list(sql = trimws(gsub("\\s+", " ", paste0(sql, ";"))), error = NULL)
  }
  
  # Helper to Run Generated SQL & Show Clear 1-Line Feedback
  run_smart_prompt <- function(prompt_str) {
    req(conn$active_db, input$sq_table)
    res_obj <- translate_english_to_sql(prompt_str, input$sq_table, sq_schema())
    
    if (!is.null(res_obj$error)) {
      info$data <- NULL
      info$error <- res_obj$error
      showNotification(res_obj$error, type = "error", duration = 4)
      return()
    }
    
    sql <- res_obj$sql
    shinyAce::updateAceEditor(session, editorId = "ace", value = sql)
    tryCatch({
      df_out <- RSQLite::dbGetQuery(conn$active_db, sql)
      if (nrow(df_out) == 0) {
        info$data <- NULL
        msg <- sprintf("ℹ️ No matching rows found in '%s' — try adjusting your filter condition.", input$sq_table)
        info$error <- msg
        showNotification(msg, type = "warning", duration = 4)
      } else {
        info$data <- df_out
        info$error <- NULL
        showNotification(sprintf("✅ Success — returned %d row%s from '%s'.", nrow(df_out), ifelse(nrow(df_out) == 1, "", "s"), input$sq_table),
                         type = "message", duration = 3)
      }
    }, error = function(err) {
      info$error <- paste0("⚠️ SQL Error — ", err$message)
    })
  }
  
  # Quick Chip Auto-Run Clicks
  observeEvent(input$chip_1, {
    p <- "show top 10 rows"
    updateTextInput(session, "sq_prompt", value = p)
    run_smart_prompt(p)
  })
  
  observeEvent(input$chip_2, {
    sch <- sq_schema(); req(sch)
    num_c <- if (length(sch$num_cols) > 0) sch$num_cols[1] else sch$cols[1]
    cat_c <- if (length(sch$cat_cols) > 0) sch$cat_cols[1] else sch$cols[1]
    p <- paste0("average ", num_c, " by ", cat_c)
    updateTextInput(session, "sq_prompt", value = p)
    run_smart_prompt(p)
  })
  
  observeEvent(input$chip_3, {
    sch <- sq_schema(); req(sch)
    cat_c <- if (length(sch$cat_cols) > 0) sch$cat_cols[1] else sch$cols[1]
    p <- paste0("count rows by ", cat_c)
    updateTextInput(session, "sq_prompt", value = p)
    run_smart_prompt(p)
  })
  
  # Main Ask & Run Button
  observeEvent(input$sq_ask_run, {
    req(conn$active_db, input$sq_table)
    if (trimws(input$sq_prompt) == "") {
      showNotification("⚠️ Empty prompt — type an English question in the Command Bar first.", type = "warning", duration = 3)
      return()
    }
    run_smart_prompt(input$sq_prompt)
  })
  
  
  # Main Ask & Run Button
  observeEvent(input$sq_ask_run, {
    req(conn$active_db, input$sq_table)
    if (trimws(input$sq_prompt) == "") {
      showNotification("Type an English question in the Command Bar first!", type = "warning", duration = 2)
      return()
    }
    run_smart_prompt(input$sq_prompt)
  })
  
  # ORIGINAL QUERY SERVER LOGIC
  info <- reactiveValues(
    data = NULL,
    error = NULL,
    saved_data = NULL,
    recent_data = NULL
  )
  
  action_query <- reactiveValues(
    data_updated = NULL,
    data_updated_save = NULL,
    data_updated_recent = NULL
  )
  
  conn_save_db <- RSQLite::dbConnect(
    RSQLite::SQLite(),
    system.file(
      "extdata",
      "saved_queries.db",
      package = "rsqliteadmin",
      mustWork = TRUE
    )
  )
  
  conn_recent_db <- RSQLite::dbConnect(
    RSQLite::SQLite(),
    system.file(
      "extdata",
      "recent_queries.db",
      package = "rsqliteadmin",
      mustWork = TRUE
    )
  )
  output$query_results_ui <- renderUI({
    req(info$data)
    column(
      width = 12,
      id = "query_results",
      div(
        style = "background: #ffffff; border: 1px solid #dee2e6; border-radius: 8px; padding: 15px; margin-top: 10px;",
        h4("📊 Query Results", style = "margin-top: 0; font-weight: 600;"),
        DT::DTOutput(ns("query_results"))
      )
    )
  })
  
  
  output$query_results <-
    DT::renderDT(expr = {
      DT::datatable(data = info$data, options = list(scrollX = TRUE))
    })
  
  output$display_error <- renderText({
    info$error
  })
  
  observeEvent(input$execute, {
    if (!is.null(conn$active_db)) {
      query <- input$ace
      query <- gsub("\n", " ", query)
      tryCatch({
        if (isTRUE(grepl("select", query, ignore.case = TRUE))) {
          info$data <- RSQLite::dbGetQuery(conn$active_db, query)
          showNotification(ui = "Query Completed.",
                           duration = 5,
                           type = "message")
          info$error <- NULL
        }
        else{
          RSQLite::dbExecute(conn$active_db, query)
          action_query$data_updated <- input$execute
          showNotification(ui = "Query Completed.",
                           duration = 3,
                           type = "message")
          info$error <- NULL
        }
        active_db_path <- RSQLite::dbGetInfo(conn$active_db)$dbname
        active_db_name <- basename(active_db_path)
        RSQLite::dbExecute(conn_recent_db, recent_query(query, active_db_name))
      },
      error = function(err) {
        info$error <- toString(err)
      })
    }
    else{
      showNotification(ui = "No database selected.",
                       duration = 3,
                       type = "error")
    }
  })
  output$display_saved_queries <- DT::renderDT(expr = {
    DT::datatable(
      data = info$saved_data[, c(-1,-2)],
      rownames = FALSE,
      selection = "single",
      plugins = "ellipsis",
      options = list(columnDefs = list(
        list(
          targets = "_all",
          render = DT::JS("$.fn.dataTable.render.ellipsis(75)")
        )
      ))
    )
  })
  output$display_recent_queries <- DT::renderDT(expr = {
    DT::datatable(
      data = info$recent_data[, c(-1,-2)],
      rownames = FALSE,
      selection = "single",
      plugins = "ellipsis",
      options = list(columnDefs = list(
        list(
          targets = "_all",
          render = DT::JS("$.fn.dataTable.render.ellipsis(75)")
        )
      ))
    )
  })
  observeEvent(input$recent_queries, {
    info$recent_data <- RSQLite::dbGetQuery(conn_recent_db,
                                            recent_data_fetch_query())
    showModal(
      modalDialog(
        size = "l",
        title = "Recent Queries",
        DT::DTOutput(ns("display_recent_queries")),
        shinyAce::aceEditor(
          outputId = ns("ace_recent"),
          placeholder = "",
          mode = "sql",
          height = "200px"
        ),
        actionButton(inputId = ns("execute_recent"),
                     label = "Execute Query")
      )
    )
  })
  observeEvent(input$display_recent_queries_rows_selected, {
    shinyAce::updateAceEditor(
      session = session,
      editorId = "ace_recent",
      value = info$recent_data$Query[input$display_recent_queries_rows_selected]
    )
  })
  observeEvent(input$execute_recent, {
    if (!is.null(conn$active_db)) {
      active_db_path <- RSQLite::dbGetInfo(conn$active_db)$dbname
      active_db_name <- basename(active_db_path)
      if (!identical(info$recent_data$Database[input$display_recent_queries_rows_selected], active_db_name))
        showNotification(ui = "Warning: Currently active database not same as originally saved database.",
                         duration = 3,
                         type = "warning")
      query <- input$ace_recent
      query <- gsub("\n", " ", query)
      tryCatch({
        if (isTRUE(grepl("select", query, ignore.case = TRUE))) {
          info$data <- RSQLite::dbGetQuery(conn$active_db, query)
          showNotification(ui = "Query Completed.",
                           duration = 5,
                           type = "message")
          info$error <- NULL
        }
        else{
          RSQLite::dbExecute(conn$active_db, query)
          action_query$data_updated_recent <- input$execute_recent
          showNotification(ui = "Query Completed.",
                           duration = 3,
                           type = "message")
          info$error <- NULL
        }
      },
      error = function(err) {
        info$error <- toString(err)
      })
      removeModal()
    }
    else{
      showNotification(ui = "No database selected.",
                       duration = 3,
                       type = "error")
    }
  })
  observeEvent(input$saved_queries, {
    info$saved_data <- RSQLite::dbGetQuery(conn_save_db,
                                           data_fetch_query("table",
                                                            100000,
                                                            0))
    showModal(
      modalDialog(
        size = "l",
        title = "Saved Queries",
        DT::DTOutput(ns("display_saved_queries")),
        shinyAce::aceEditor(
          outputId = ns("ace_save"),
          placeholder = "",
          mode = "sql",
          height = "200px"
        ),
        actionButton(inputId = ns("execute_saved"),
                     label = "Execute Query")
      )
    )
  })
  observeEvent(input$display_saved_queries_rows_selected, {
    shinyAce::updateAceEditor(
      session = session,
      editorId = "ace_save",
      value = info$saved_data$Query[input$display_saved_queries_rows_selected]
    )
  })
  observeEvent(input$execute_saved, {
    if (!is.null(conn$active_db)) {
      query <- input$ace_save
      query <- gsub("\n", " ", query)
      tryCatch({
        if (isTRUE(grepl("select", query, ignore.case = TRUE))) {
          info$data <- RSQLite::dbGetQuery(conn$active_db, query)
          showNotification(ui = "Query Completed.",
                           duration = 5,
                           type = "message")
          info$error <- NULL
        }
        else{
          RSQLite::dbExecute(conn$active_db, query)
          action_query$data_updated_save <- input$execute_saved
          showNotification(ui = "Query Completed.",
                           duration = 3,
                           type = "message")
          info$error <- NULL
        }
      },
      error = function(err) {
        info$error <- toString(err)
      })
      removeModal()
    }
    else{
      showNotification(ui = "No database selected.",
                       duration = 3,
                       type = "error")
    }
  })
  observeEvent(input$save_query, {
    showModal(
      modalDialog(
        title = "Save Query",
        textInput(inputId = ns("query_description"), label = "Query Description"),
        actionButton(inputId = ns("confirm_save"), label = "Save")
      )
    )
  })
  observeEvent(input$confirm_save, {
    if (!is.null(conn$active_db)) {
      active_db_path <- RSQLite::dbGetInfo(conn$active_db)$dbname
      active_db_name <- basename(active_db_path)
      RSQLite::dbExecute(
        conn_save_db,
        save_query(input$ace, input$query_description, active_db_name)
      )
      showNotification(ui = "Query Saved.", duration = 3, type = "message")
      removeModal()
    }
  })
  return(action_query)
}