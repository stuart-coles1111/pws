#' Premier League match results (1992–2025)
#'
#' A dataset containing match results from the English Premier League,
#' including dates, teams, and goals scored.
#'
#' @format A data frame with the following columns:
#' \describe{
#'   \item{season}{Season in "YYYY-YYYY" format}
#'   \item{date}{Match date}
#'   \item{home_team}{Home team name}
#'   \item{away_team}{Away team name}
#'   \item{home_goals}{Goals scored by home team}
#'   \item{away_goals}{Goals scored by away team}
#'   \item{goal_diff}{Home goals minus away goals}
#'   \item{total_goals}{Total goals scored by both teams}
#' }
#'
#' @details
#' Data derived from the \code{EngSoccerData} package.
#' Original data compiled by Tony Ladson and contributors.
#'
#' @source
#' \code{EngSoccerData} R package.
#'
#' @examples
#' mean(PL_goals$home_goals)
#' mean(PL_goals$total_goals[PL_goals$season == "2023-2024"])
#' hist(PL_goals$goal_diff, col = "lightblue",
#'      xlab = "Home minus away goals", main = "Premier League goal differences")
#' @usage PL_goals
"PL_goals"
