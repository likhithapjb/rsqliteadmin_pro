#' The application User-Interface
#'
#' @param request Internal parameter for `{shiny}`.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd

app_ui <- function(request) {
  tagList(
    golem_add_external_resources(),
    fluidPage(
      theme = "style.css",
      mod_dashboard_structure_ui("dashboard_structure")
    )
  )
}


# shinythemes::themeSelector()
#' Add external Resources to the Application
#'
#' This function is internally used to add external
#' resources inside the Shiny application.
#'
#' @import shiny
#' @importFrom golem add_resource_path activate_js favicon bundle_resources
#' @noRd

golem_add_external_resources <- function() {
  add_resource_path('www', app_sys('app/www'))
  
  tags$head(
    favicon(),
    bundle_resources(path = app_sys('app/www'),
                     app_title = 'rsqliteadmin'),
    ## Fix dark navy background bleeding on vertical scroll
    tags$style(HTML("
      html, body, .wrapper, .content-wrapper, .right-side, .tab-content,  .container-fluid {
        background-color: #ffffff !important;
        height: auto !important;
        min-height: 100vh !important;
      }
      /* Keep left sidebar dark navy */
      .main-sidebar, .left-side {
        background-color: #222d32 !important;
      }
    "))
  )
}
