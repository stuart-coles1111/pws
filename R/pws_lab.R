#' Launch PWS Lab
#'
#' Displays the console menu for the interactive applications accompanying
#' *Playing With Statistics*, including PWS Explorer and the eight activities.
#'
#' @return Invisibly returns `NULL` on exit.
#' @export
#' @examples
#' \dontrun{
#' pws_lab()
#' }

pws_lab <- function() {

    apps <- pws_lab_apps()

    repeat {

        cat("\n")

        cat(
            crayon::bold$blue(
                "=========================================================\n"
            )
        )

        cat(
            crayon::bold$blue(
                "    PWS LAB - Statistical explorations and activities\n"
            )
        )

        cat(
            crayon::bold$blue(
                "=========================================================\n\n"
            )
        )

        choice <- menu(
            names(apps),
            title = "Choose an option"
        )

        if (choice == 0)
            return(invisible(NULL))

        selected <- apps[[choice]]

        if (is.na(selected)) {

            cat(
                crayon::green(
                    "\nGoodbye!\n\n"
                )
            )

            return(invisible(NULL))
        }

        app_dir <- system.file(
            "shiny",
            selected,
            package = "pws"
        )

        if (!nzchar(app_dir) || !dir.exists(app_dir)) {

            cat(
                crayon::red(
                    "App not found: "
                ),
                selected,
                "\n"
            )

            next
        }

        shiny::runApp(app_dir)
    }
}

#' Legacy name for PWS Lab
#'
#' `stats_lab()` is retained as a backwards-compatible alias for [pws_lab()].
#'
#' @rdname pws_lab
#' @export
stats_lab <- function() {
    pws_lab()
}
