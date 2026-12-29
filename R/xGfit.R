#' Fit an xG model to simulated data
#'
#' Fits a logistic regression model to data simulated by `xGsim()`.
#'
#'
#' @param xG_data a list obtained from running xGsim


#' @return A list with `model`, the fitted logistic regression, and `summary`,
#'   a data frame comparing the true and estimated coefficients.
#' @examples
#' xG_data <- xGsim(n_data = 500, seed = 99)
#' xGfit(xG_data)
#' @export
#'
xGfit <- function(xG_data) {
    xG_data$data$angle_trans <- sin(xG_data$data$angle * pi / 180)
    mod <-
        glm(goal ~ body * distance + angle_trans,
            family = binomial,
            data = xG_data$data)

    summary_mat <-
        data.frame(pars = xG_data$pars, ests = mod$coefficients)
    list(model = mod, summary = summary_mat)
}
