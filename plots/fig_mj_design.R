# Figure 1: one simulated data set for each case at the largest and smallest
# separation, with the true regression line of x2 on x1 in each group.

source("R/simulate.R")
source("R/plot_theme.R")
source("R/marginal_joint_settings.R")

grid <- readRDS("results/marginal_joint_settings.rds")
shown <- subset(grid, n == 500 & small == 0.5 & separation %in% c("0.1%", "10%"))

# Case titles with the simplest covariance structure that contains the truth
case_titles <- c(
  "Spherical"        = "Uncorrelated (EII)\nρ = 0, shift (1, 1)",
  "Along the line"   = "Shift with correlation (EEE)\nρ = 0.7, shift (1, 0.7)",
  "Against the tilt" = "Shift against correlation (EEE)\nρ = 0.7, shift (1, −1)",
  "Different tilts"  = "Opposite correlations (VVV)\nρ = 0.7 and −0.7, shift (1, −1)"
)

set.seed(1)

points <- list()
lines <- list()
for (i in seq_len(nrow(shown))) {
  s <- make_setting(shown$case[i], shown$distance[i], shown$small[i])
  dat <- simulate_multivariate(500, s$prop, s$mu, s$Sigma)
  points[[i]] <- data.frame(x1 = dat$x[, 1], x2 = dat$x[, 2],
                            group = factor(dat$group),
                            case = shown$case[i],
                            separation = shown$separation[i])
  # Regression of x2 on x1: slope rho_g, through the group mean
  slope <- sapply(s$Sigma, function(S) S[1, 2])
  lines[[i]] <- data.frame(group = factor(1:2),
                           slope = slope,
                           intercept = sapply(s$mu, `[`, 2) -
                             slope * sapply(s$mu, `[`, 1),
                           case = shown$case[i],
                           separation = shown$separation[i])
}
points <- do.call(rbind, points)
lines <- do.call(rbind, lines)

label_facets <- function(d) {
  d$case <- factor(case_titles[d$case], levels = case_titles)
  d$separation <- factor(paste0("Error ", d$separation),
                         levels = c("Error 0.1%", "Error 10%"))
  d
}
points <- label_facets(points)
lines <- label_facets(lines)

p <- ggplot(points, aes(x1, x2, colour = group)) +
  geom_point(size = 0.5, alpha = 0.5) +
  geom_abline(data = lines,
              aes(slope = slope, intercept = intercept, colour = group,
                  linetype = group), linewidth = 0.9) +
  facet_grid(separation ~ case) +
  scale_colour_manual(values = group_colours) +
  scale_linetype_manual(values = c("1" = "solid", "2" = "22")) +
  coord_equal(xlim = c(-5, 5), ylim = c(-5, 5)) +
  labs(x = expression(x[1]), y = expression(x[2])) +
  theme_paper() +
  theme(legend.position = "none",
        strip.text   = element_text(size = 10),
        strip.text.y = element_text(angle = -90))

save_paper_figure(p, "mj_design.pdf", width = 10, height = 5.6)
