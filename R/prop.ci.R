#' Confidence interval for proportions
#'
#' PRodices confidence interval for proportion using approximate process sampling
#'
#' @param count number of successes
#' @param trials number of trials
#' @param alpha level of confidence
#' @param nsim number of simulations
#' @param tails proportion for tails (TRUE/FALSE)
#' @param seed Set seed to enable identical simulation across calls
#' @param ci_lim vector of limits for plotting confidence interval
#'
#' @returns  standard error of proportion and alpha-level confidence intervals (plots as side effect)
#' @examples
#' prop.ci()
#'
#' @export
#'



prop.ci <- function(count = 522, trials = 1000, alpha = 0.95,
                    nsim = 10000, tails = TRUE, seed = NULL,
                    ci_lim = NULL) {

    if (!is.null(seed))
        set.seed(seed)

    p_est <- count / trials

    # Parametric bootstrap: simulate proportions from Binomial(trials, p_est).
    bootstrap_estimates <- rbinom(nsim, size = trials, prob = p_est) / trials

    # Basic bootstrap confidence interval.
    bootstrap_errors <- bootstrap_estimates - p_est

    error_limits <- quantile(
        bootstrap_errors,
        probs = c((1 - alpha) / 2, (1 + alpha) / 2),
        names = FALSE
    )

    ci <- p_est - rev(error_limits)

    # Bootstrap estimate of the standard error.
    s <- sd(bootstrap_estimates)

    # Histogram of bootstrap estimates.
    sim_data <- data.frame(sim_data = bootstrap_estimates)

    f1 <- ggplot2::ggplot(sim_data, ggplot2::aes(x = sim_data)) +
        ggplot2::geom_histogram(
            ggplot2::aes(y = ggplot2::after_stat(density)),
            fill = "lightblue",
            bins = 10,
            colour = "black"
        ) +
        ggplot2::xlab(
            paste0("Proportion of ", ifelse(tails, "Tails", "Heads"))
        ) +
        ggplot2::ylab("Probability density")

    # Confidence interval plot, centred on the observed estimate.
    df <- data.frame(
        x = 1,
        l = ci[1],
        m = p_est,
        u = ci[2]
    )

    f2 <- ggplot2::ggplot(df) +
        ggplot2::geom_errorbar(
            ggplot2::aes(x = x, ymin = l, ymax = u),
            width = 0.1
        ) +
        ggplot2::geom_point(
            ggplot2::aes(x = x, y = m),
            size = 2,
            colour = "steelblue"
        ) +
        ggplot2::theme(
            axis.title.y = ggplot2::element_blank(),
            axis.text.y = ggplot2::element_blank(),
            axis.ticks.y = ggplot2::element_blank(),
            axis.line.y = ggplot2::element_blank()
        ) +
        ggplot2::coord_flip() +
        ggplot2::ylab(latex2exp::TeX("$p$")) +
        ggplot2::xlim(0.5, 1.5)

    if (!is.null(ci_lim))
        f2 <- f2 + ggplot2::ylim(ci_lim)

    gridExtra::grid.arrange(f1, f2, ncol = 2)

    list(se = s, ci = ci)
}

