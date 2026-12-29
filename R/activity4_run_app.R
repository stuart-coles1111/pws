#' Run  App 4
#' Executes app for Activity 4 in Playing With Statistics
#'
#' @examples
#' \dontrun{
#' activity4_run_app()
#' }
#' @export
#'
activity4_run_app <- function() {

    appDir <- system.file("shiny", "app_activity4.R", package = "pws")
    if (appDir == "") {
        stop("Could not find directory pws. Try re-installing.", call. = FALSE)
    }

    shiny::runApp(appDir, display.mode = "normal")
}

