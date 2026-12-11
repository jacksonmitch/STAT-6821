# Marginal vs joint study for the report. In every setting of
# R/marginal_joint_settings.R, each method is run on x1 only, x2 only and
# both variables with K = 2, along with the Bayes rule for that input.
# BIC also chooses G from 1 to 4 to see whether the groups are found at all.

source("R/simulate.R")
source("R/methods.R")
source("R/marginal_joint_settings.R")

grid <- marginal_joint_grid()
saveRDS(grid, "results/marginal_joint_settings.rds")

set.seed(6821)

n_reps <- 250
K <- 2

inputs <- list("x1 only" = 1, "x2 only" = 2, "Joint" = 1:2)

results  <- list()
chosen_g <- list()
for (i in seq_len(nrow(grid))) {
  setting <- make_setting(grid$case[i], grid$distance[i], grid$small[i])
  for (rep in 1:n_reps) {
    dat <- simulate_multivariate(grid$n[i], setting$prop, setting$mu,
                                 setting$Sigma)

    for (input in names(inputs)) {
      cols <- inputs[[input]]
      x <- dat$x[, cols, drop = FALSE]

      # True parameters for the variables used, for the Bayes rule
      mu_in <- lapply(setting$mu, function(m) m[cols])
      Sigma_in <- lapply(setting$Sigma, function(S) S[cols, cols, drop = FALSE])

      labels <- cluster_all(x, K)
      labels[["Oracle"]] <- oracle_labels(x, setting$prop, mu_in, Sigma_in)

      scores <- score_methods(labels, dat$group)
      results[[length(results) + 1]] <- data.frame(grid[i, ], rep, input,
                                                   scores, row.names = NULL)

      fit <- Mclust(x, G = 1:4, modelNames = mixture_models(ncol(x)))
      chosen_g[[length(chosen_g) + 1]] <- data.frame(grid[i, ], rep, input,
                                                     G = fit$G,
                                                     row.names = NULL)
    }
  }
}
results  <- do.call(rbind, results)
chosen_g <- do.call(rbind, chosen_g)

saveRDS(results,  "results/marginal_joint.rds")
saveRDS(chosen_g, "results/marginal_joint_g.rds")
