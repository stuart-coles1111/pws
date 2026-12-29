#' Activity page heading
#'
#' Creates a heading element for activity pages.
#' @param title Text displayed in the heading.
#' @return A Shiny HTML element.
#' @export


activity_header <- function(title) {

    div(
        class = "main-title",
        h1(title)
    )

}
