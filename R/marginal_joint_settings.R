# Settings for the marginal vs joint study (sim/marginal_joint.R).
# Two groups in two variables with unit variances. The four cases differ in
# the correlations and in the direction the means shift. The distance between 
# the means is calibrated so every case has the same best possible error rate 
# using both variables.

source("R/methods.R")

unit_cov <- function(rho) matrix(c(1, rho, rho, 1), nrow = 2)
unit <- function(v) v / sqrt(sum(v^2))

cases <- list(
  "Spherical" = list(Sigma = list(unit_cov(0),   unit_cov(0)), direction = unit(c(1, 1))),
  "Along the line" = list(Sigma = list(unit_cov(0.7), unit_cov(0.7)), direction = unit(c(1, 0.7))),
  "Against the tilt" = list(Sigma = list(unit_cov(0.7), unit_cov(0.7)), direction = unit(c(1, -1))),
  "Different tilts" = list(Sigma = list(unit_cov(0.7), unit_cov(-0.7)), direction = unit(c(1, -1)))
)

separation_levels <- c("0.1%" = 0.001, "1%" = 0.01, "5%" = 0.05, "10%" = 0.10)

sample_sizes <- c(200, 500)
small_shares <- c(0.5, 0.2)

group_means <- function(d, direction) {
  list(-d / 2 * direction, d / 2 * direction)
}

# Best possible error rate for equal groups, estimated by simulation.
# This was generated using claude

bayes_error <- function(d, case, n_mc = 1e6) {
  set.seed(1)
  z1 <- matrix(rnorm(2 * n_mc), ncol = 2)
  z2 <- matrix(rnorm(2 * n_mc), ncol = 2)
  Sigma <- case$Sigma
  mu <- group_means(d, case$direction)
  x <- rbind(sweep(z1 %*% chol(Sigma[[1]]), 2, mu[[1]], "+"),
             sweep(z2 %*% chol(Sigma[[2]]), 2, mu[[2]], "+"))
  truth <- rep(1:2, each = n_mc)
  mean(oracle_labels(x, c(0.5, 0.5), mu, Sigma) != truth)
}


calibrate_distance <- function(case, target) {
  uniroot(function(d) bayes_error(d, case) - target,
          interval = c(0.5, 10), tol = 1e-3)$root
}


marginal_joint_grid <- function() {
  grid <- expand.grid(small = small_shares, n = sample_sizes,
                      separation = names(separation_levels),
                      case = names(cases), stringsAsFactors = FALSE)

  grid$distance <- NA
  for (case in names(cases)) {
    for (sep in names(separation_levels)) {
      d <- calibrate_distance(cases[[case]], separation_levels[[sep]])
      grid$distance[grid$case == case & grid$separation == sep] <- d
    }
  }

  grid[, c("case", "separation", "distance", "n", "small")]
}

# Group proportions, means and covariance matrices for one setting
make_setting <- function(case, distance, small) {
  this_case <- cases[[case]]
  list(prop  = c(1 - small, small),
       mu    = group_means(distance, this_case$direction),
       Sigma = this_case$Sigma)
}
