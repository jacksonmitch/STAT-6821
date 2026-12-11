# Figure 3: how often BIC (G = 1 to 4) finds two groups from the marginal
# distribution of x1 and from both variables. Equal groups.

source("R/plot_theme.R")

g <- readRDS("results/marginal_joint_g.rds")
g <- subset(g, input != "x2 only" & small == 0.5)
g$found <- g$G == 2

share <- aggregate(found ~ case + separation + input + n, data = g, FUN = mean)
share$case <- factor(mj_case_labels[share$case], levels = mj_case_labels)
share$separation <- factor(mj_separation_labels[share$separation],
                           levels = mj_separation_labels)
share$input <- factor(share$input, levels = c("x1 only", "Joint"),
                      labels = c("Marginal (x1)", "Joint (x1, x2)"))
share$n <- factor(paste("n =", share$n), levels = c("n = 200", "n = 500"))

input_colours <- c("Marginal (x1)"  = highlight_colours[["red"]],
                   "Joint (x1, x2)" = highlight_colours[["teal"]])

p <- ggplot(share, aes(separation, 100 * found, colour = input, linetype = n,
                       shape = n, group = interaction(input, n))) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.5) +
  facet_wrap(~ case, nrow = 1) +
  scale_colour_manual(values = input_colours) +
  scale_linetype_manual(values = c("n = 200" = "dashed", "n = 500" = "solid")) +
  scale_y_continuous(limits = c(0, 100)) +
  labs(x = "Best possible error rate using both variables (%)",
       y = "Data sets with G = 2 (%)", colour = "Clustering",
       linetype = NULL, shape = NULL) +
  theme_paper() +
  theme(strip.text = element_text(size = 12),
        axis.title.y = element_text(size = 12))

save_paper_figure(p, "mj_detection.pdf", width = 10, height = 3.8)
