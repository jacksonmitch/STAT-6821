# Simulate n observations from a normal mixture with fixed group sizes.

simulate_multivariate <- function(n, prop, mu, Sigma) {
  sizes <- round(n * prop)
  group <- rep(seq_along(prop), times = sizes)
  x <- do.call(rbind, lapply(seq_along(prop), function(g) {
    MASS::mvrnorm(sizes[g], mu = mu[[g]], Sigma = Sigma[[g]])
  }))
  list(x = x, group = group)
}
