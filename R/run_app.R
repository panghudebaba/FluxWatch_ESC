#' Run the FluxWatch Shiny application
#'
#' @param ... Arguments passed to the application.
#'
#' @return A Shiny application.
#' @export

run_app <- function(...) {
  options(shiny.maxRequestSize = 100 * 1024^2)

  shiny::shinyApp(
    ui = app_ui(),
    server = app_server
  )
}
