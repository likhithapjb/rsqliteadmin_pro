
RSQLiteAdmin — SQLite Database Manager & Analytics Suite

RSQLiteAdmin is a modular web-based database administration and data analytics application built with R Shiny and the golem framework.
Designed for developers, data analysts, and small business workflows, this upgraded version resolves core dependency and layout bugs from the original repository and adds four practical modules for visualization, data cleaning, rule-based English-to-SQL translation, and live sales tracking.

Key Engineering Bug Fixes

• Fast CSV-to-SQLite Imports (R/mod_import_tables.R): Replaced the deprecated disk.frame chunking workflow with C-backed data.table::fread() and RSQLite::dbWriteTable(..., append = TRUE) across all four column-selection modes, and cleaned up DESCRIPTION and NAMESPACE.
• SQLite File Extension Support (R/fct_helpers.R, R/mod_dashboard_structure.R): Updated directory scanning and database creation regex patterns so .sqlite and .sqlite3 files are discovered and created properly alongside .db files without duplicate extensions.
• Query Results Visibility (inst/app/www/style.css): Fixed vertical scroll background bleeding in .tab-content and .content-wrapper so multi-row query results stay legible against a clean white background.

Added Modules & Features


1. Dual-Mode Visualization Engine (R/mod_graphs.R)

• Automatic and Custom Modes: Switch between automatic chart selection (based on numeric vs. categorical column types) and manual customization.
• Interactive Plotly Charts: Supports Scatter, Line, Bar, Pie, Box, Histogram, and Heatmap plots with custom color palettes, titles, legend toggles, sample size controls, and PNG export.

2. Data Health Profiler & Cleaning (R/mod_data_health.R)

• Table Quality Audit: Scans active SQLite tables for NULL, NA, blank strings, and duplicate rows to calculate a 0–100% completeness score along with column-level diagnostic counts.
• One-Click Cleaning Actions: Remove duplicate rows, impute missing numeric values with column means, or drop incomplete rows directly inside the SQLite database.

3. Rule-Based English-to-SQL Query Bar (R/mod_query.R)

• Schema-Aware Rule Engine: Uses deterministic keyword matching, regex pattern extraction, and active table metadata to translate plain English prompts (such as "average Price by Category", "show top 10 rows where Units_Sold > 500", or "show 3rd row") into valid SQLite queries locally without external APIs.
• Input Validation: Checks requested row positions and column names against the active schema and provides clear feedback when filters return zero matches.

4. Business Sync & Shop POS Tracker (R/mod_google_sheets.R)

• Multiple Data Ingestion Methods: Record counter/barcode sales directly into SQLite, sync published Google Sheets CSV links, upload CSV/TSV/TXT files up to 200 MB via data.table::fread(), or paste tabular data directly.
• Sales & Profit Summaries: Filter records by Today, Last 7 Days, Last 30 Days, or All Time to calculate total sales, cost, net profit, and category breakdowns.

Core Database Administration Features

• Database Management: Create, delete, and switch between .db, .sqlite, and .sqlite3 databases.
• Interactive Table Explorer (R/mod_view_tables.R): Filter rows dynamically, edit cells inline, insert or delete records, and paginate large tables.
• Schema, Triggers, and Export: Inspect column definitions, manage SQLite triggers, save recent queries, and clone or export tables to CSV/TSV.

Project Structure

Show Code
Download diagram SVG

Local Setup

1. Clone the repository:
bash
git clone https://github.com/likhithapjb/rsqliteadmin.git
cd rsqliteadmin
Use code with caution.
2. Install required R packages:
r
install.packages(c(
  "shiny", "shinydashboard", "shinyFiles", "shinyAce", "shinyjqui",
  "RSQLite", "dplyr", "data.table", "plotly", "DT", "fs", "golem", "devtools"
))
Use code with caution.
3. Run the application in RStudio:
r
devtools::load_all()
run_rsqliteadmin()
Use code with caution.
 




