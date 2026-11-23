#' Launch PWS Explorer
#'
#' Opens the PWS Explorer Shiny app directly. To access the main console menu
#' with all the activities, use [pws_lab()] instead.
#'
#' @return Invisibly returns the result of [shiny::runApp()].
#' @export
#' @examples
#' \dontrun{
#' launch_pws_explorer()
#' }
launch_pws_explorer <- function() {
    app_dir <- system.file("shiny", "pws_explorer", package = "pws")
    if (!nzchar(app_dir)) {
        stop("PWS Explorer app not found. Is the pws package installed correctly?")
    }
    shiny::runApp(app_dir)
}

#' Legacy PWS Explorer launcher
#'
#' `launch_stats_lab()` is retained for backwards compatibility and launches
#' PWS Explorer, as it did before the renaming.
#'
#' @rdname launch_pws_explorer
#' @export
launch_stats_lab <- function() {
    launch_pws_explorer()
}
