# rsqliteadmin_pro
# 🗄️ RSQLiteAdmin — AI-Ready SQLite Database Manager & Live Business Analytics Suite

**RSQLiteAdmin** is an interactive, modular web-based database administration and real-time analytics platform built with **R Shiny (`golem` framework)**.

Designed for developers, data analysts, and small business owners, this upgraded suite transforms static SQLite database management into an end-to-end operational engine—combining **automated data quality engineering**, **natural language querying**, **live shop POS & Google Sheets ingestion**, and **intelligent visualizations**.

---

## 🗺️ Feature Roadmap & Engineering Milestones

| Milestone | Feature Name | Module | Status | Key Capabilities |
| :--- | :--- | :--- | :--- | :--- |
| **Feature 1** | 📊 **Smart Graph Visualization Engine** | `mod_graphs.R` | ✅ Completed | Dual-mode (`Automatic` & `Customization`) Plotly charts, hex palettes, custom titles, legend toggles & PNG export |
| **Feature 2** | 🩺 **Automated Data Health & Auto-Heal** | `mod_data_health.R` | ✅ Completed | 0–100% quality score, KPI cards, column diagnostics & one-click null/duplicate sanitization |
| **Feature 3** | 🗣️ **Natural Language Smart Query Bar** | `mod_query.R` | ✅ Completed | Spotlight-style English-to-SQL command bar with Enter-key run, schema awareness & actionable bounds validation |
| **Feature 4** | 🏪 **Business Sync & Live Shop POS** | `mod_google_sheets.R` | ✅ Completed | Live counter/barcode billing, Google Sheets CSV sync, 200MB file uploads & Daily/Weekly/Monthly profit KPIs |

---

## ✨ Detailed Feature Breakdown

### 1. 📊 Smart Graph Visualization Engine (`R/mod_graphs.R`)
* **Dual-Mode Visualization:** Instantly toggle between **⚡ Automatic Graph** (type-aware chart inference based on numeric vs. categorical columns) and **🎨 Customization Mode** (full user control).
* **Multi-Chart Support:** Interactive **Scatter, Line, Bar, Pie, Box, Histogram, and Heatmap** visualizations powered by `plotly`.
* **Custom Styling & Controls:** Select curated hex color palettes, edit chart titles dynamically, toggle legends, and control sample sizes (`Random n` vs. `First n` with reproducible seeds).
* **Clean Export Toolbar:** Features a dedicated one-click **PNG Download** button alongside a collapsible **3-Dots (`⋮`)** menu for zoom, pan, and axis reset tools.

---

### 2. 🩺 Automated Data Health & Auto-Heal Profiler (`R/mod_data_health.R`)
* **0–100% Data Health Score:** Scans active SQLite tables for missing values (`NULL`, `NA`, blank strings) and duplicate records to compute an instant health score (`Healthy`, `Needs Attention`, or `Critical`).
* **KPI Summary Scorecards:** Displays Total Records, Missing Values, Duplicate Rows, and overall health status at a glance.
* **Column-by-Column Diagnostic Report:** Interactive `DT` audit table detailing column data types, missing counts, missing percentages, unique counts, and health badges.
* **One-Click Auto-Heal Actions:**
  * 🧹 **Remove Duplicate Rows:** Deduplicates records directly inside the SQLite table.
  * 📊 **Fill Numeric Nulls (Mean):** Imputes missing numeric cells using column means.
  * ✂️ **Drop Incomplete Rows:** Sanitizes datasets prior to reporting or visualization.

---

### 3. 🗣️ Natural Language Smart Query Command Bar (`R/mod_query.R`)
* **Spotlight-Style Command Bar:** Integrated directly above the SQL Ace Editor with **`Enter`-key execution** and one-click dynamic prompt chips.
* **Schema-Aware English-to-SQL Compiler:** Translates plain English questions (e.g., *"average Price by Category"*, *"show top 10 rows where Units_Sold > 500"*, *"show 3rd row"*) into valid SQLite queries without external paid APIs.
* **Smart Validation & Actionable Feedback:** Detects out-of-bounds row requests, missing columns, and zero-match filters—returning clear single-line guidance instead of silent dumps.

---

### 4. 🏪 Live Business Sync & Shop POS Tracker (`R/mod_google_sheets.R`)
* **4-in-1 Data Ingestion:**
  * **⚡ Live Counter / Barcode Scan:** Instant POS billing form to record items, categories (`Groceries`, `Snacks`, `Beverages`, etc.), Original Cost, Selling Price, and Quantity directly into SQLite.
  * **🌐 Google Sheets Live Sync:** Connects to published Google Sheets CSV streams with one-click **Re-Sync** and optional **15-second Auto-Sync**.
  * **📁 Large File Upload:** Supports CSV/TSV/TXT uploads up to **200 MB** (`76,000+` rows) via `data.table::fread`.
  * **📋 Quick Copy-Paste:** Paste tabular cells directly from Excel or Google Sheets.
* **Daily, Weekly & Monthly Profit Analytics:** Filter records by **Today**, **Weekly (7d)**, **Monthly (30d)**, or **All Time** to view live **Total Sales**, **Original Cost**, **Net Profit**, and **Category/Area Revenue Breakdowns**.

---

## 🛠️ Core Database Administration Capabilities
* **Database & Directory Management:** Create, delete, and switch between `.db` / `.sqlite` databases effortlessly.
* **Interactive CRUD Explorer (`View/Edit Tables`):** Multi-column dynamic sliders/dropdowns, inline cell editing, row insertion/deletion, and pagination.
* **Schema, Triggers & Export:** Inspect table structures, manage database triggers, save/re-run recent SQL queries, and clone or export tables.

---

## 🏗️ Project Architecture

```text
RSQLiteAdmin/
├── R/
│   ├── app_ui.R                     # Main dashboard UI & global styling
│   ├── app_server.R                 # Module orchestration & state routing
│   ├── mod_dashboard_structure.R    # Sidebar & header navigation
│   ├── mod_manage_dashboard_body.R  # Dynamic tab routing (Database vs. Table state)
│   ├── mod_graphs.R                 # Feature 1: Dual-mode Plotly visualization engine
│   ├── mod_data_health.R            # Feature 2: Data quality profiler & auto-heal module
│   ├── mod_query.R                  # Feature 3: Natural language command bar & SQL editor
│   ├── mod_google_sheets.R          # Feature 4: Live POS counter, Google Sheets & CSV sync
│   └── ...                          # View/Edit, Structure, Triggers, Summary, Import/Export
├── inst/app/www/                    # Static assets & custom CSS
└── DESCRIPTION                      # Package dependencies
```

---

## 💻 Installation & Local Setup

1. **Clone the repository:**
   ```bash
   git clone https://github.com<your-username>/<your-repo-name>.git
   cd <your-repo-name>
   ```

2. **Install required R packages:**
   ```r
   install.packages(c(
     "shiny", "shinydashboard", "shinyFiles", "shinyAce", "shinyjqui",
     "RSQLite", "dplyr", "data.table", "plotly", "DT", "fs", "golem", "devtools"
   ))
   ```

3. **Launch the application in RStudio:**
   ```r
   devtools::load_all()
   run_app()
   ```

