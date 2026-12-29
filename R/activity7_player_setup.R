#' Data entry for Activity 7
#'
#' Simplifies data entry for Activity 7 in Chapter 7 of Playing With Statistics
#'
#' @param nplayers Number of players in tournament
#
#'
#' @returns  character vector of names
#' @examples
#' \dontrun{
#' activity7_player_setup(4)  # Console prompts for player names
#' }
#' @export
#'

activity7_player_setup <- function(nplayers = 32) {
    player_vector <- c()
    count <- 0
    while (count < nplayers) {
        count <- count + 1
        player <- readline(prompt = paste0("Name of Player ",count, ": "))
        player_vector <- c(player_vector, player)
    }
    return(player_vector)
}
