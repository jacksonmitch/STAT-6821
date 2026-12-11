# Clustering methods compared in the simulations

library(mclust)

mixture_models <- function(p) {
  if (p == 1) c("E", "V") else c("EII", "EEE", "VVV")
}

# Fit every method with K clusters
cluster_all <- function(x, K) {
  d <- dist(x)
  labels <- list(
    "Single" = cutree(hclust(d, method = "single"), k = K),
    "Complete" = cutree(hclust(d, method = "complete"), k = K),
    "Average" = cutree(hclust(d, method = "average"), k = K),
    "Ward" = cutree(hclust(d, method = "ward.D2"), k = K),
    "k-means" = kmeans(x, centers = K, nstart = 25)$cluster
  )

  models <- mixture_models(ncol(x))
  for (m in models) {
    fit <- Mclust(x, G = K, modelNames = m)
    labels[[paste("Mclust", m)]] <- fit$classification
  }

  # BIC chooses the covariance structure
  labels[["Mclust BIC"]] <- Mclust(x, G = K, modelNames = models)$classification
  labels
}

# Bayes rule, the best possible allocation
oracle_labels <- function(x, prop, mu, Sigma) {
  dens <- sapply(seq_along(prop), function(g) {
    prop[g] * dmvnorm(x, mean = mu[[g]], sigma = Sigma[[g]])
  })
  max.col(dens)
}

# ARI and misclassification rate 
score_methods <- function(labels, truth) {
  data.frame(
    method = names(labels),
    ari = sapply(labels, adjustedRandIndex, y = truth),
    error = sapply(labels, function(l) classError(l, truth)$errorRate),
    row.names = NULL
  )
}
