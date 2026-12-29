#' Classic birthday problem
#'
#' Calculate the probability that at least two people in a group share a
#' birthday, assuming 365 equally likely birthdays and independent people.
#'
#' @param nmax Largest group size to consider.
#' @param p_target Probability threshold used to determine the required group size.
#' @return A list containing `plot` (a ggplot), `data` (group sizes and
#'   probabilities), `required_n` (the first group size reaching `p_target`),
#'   and `target_probability`.
#' @examples
#' plot_bp(nmax = 60, p_target = 0.5)
#' @export
#'
plot_bp <- function(nmax = 60, p_target = 0.5){

    bp <- function(n) {
        p <- 1
        if (n > 1) {
            for (i in 1:n)
                p <- p * (365 - i + 1) / 365
        }
        p <- 1 - p
        p
    }

    df <- data.frame(
        N = 1:nmax,
        P = sapply(1:nmax, bp)
    )

    required_n <- min(df$N[df$P >= p_target])

    p <- ggplot2::ggplot(df, ggplot2::aes(N,P)) +
        ggplot2::geom_point(colour="steelblue") +
        ggplot2::geom_hline(yintercept=p_target, colour="red") +
        ggplot2::geom_vline(xintercept=required_n,
                   colour="red",
                   linetype=2)

    list(
        plot = p,
        data = df,
        required_n = required_n,
        target_probability = p_target
    )
}


