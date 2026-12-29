var_max_run_length <- function(n) {
    v <- 0
    for (i in 1:n) {
        v <- v + i ^ 2 * (ht_max_run_cdf(n, i) - ht_max_run_cdf(n, i - 1))
    }
    v <- v - mean_max_run_length(n) ^ 2
    v
}
