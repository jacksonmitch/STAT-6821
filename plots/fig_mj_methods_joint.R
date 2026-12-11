# Figure 2: mean ARI of every method using both variables, with reference
# rows for the marginal BIC mixture on x1 and the best possible ARI.
# n = 500, equal groups.

source("R/plot_theme.R")

r <- readRDS("results/marginal_joint.rds")
r <- subset(r, n == 500 & small == 0.5)

joint_methods <- c("Single", "Complete", "Average", "Ward", "k-means",
                   "Mclust EII", "Mclust EEE", "Mclust VVV", "Mclust BIC")
joint_labels <- c("Single", "Complete", "Average", "Ward", "k-means",
                  "Mixture EII", "Mixture EEE", "Mixture VVV", "Mixture (BIC)")

joint <- subset(r, input == "Joint" & method %in% joint_methods)
joint$row <- joint_labels[match(joint$method, joint_methods)]
joint$panel <- "Joint (x1, x2)"

x1_ref <- subset(r, input == "x1 only" & method == "Mclust BIC")
x1_ref$row <- "Mixture (BIC), marginal x1"
best <- subset(r, input == "Joint" & method == "Oracle")
best$row <- "Best possible"
refs <- rbind(x1_ref, best)
refs$panel <- "Reference"

both <- rbind(joint, refs)
avg <- aggregate(ari ~ case + separation + row + panel, data = both, FUN = mean)
avg$case <- factor(mj_case_labels[avg$case], levels = mj_case_labels)
avg$separation <- factor(mj_separation_labels[avg$separation],
                         levels = mj_separation_labels)
row_order <- c(joint_labels, "Mixture (BIC), marginal x1", "Best possible")
avg$row <- factor(avg$row, levels = rev(row_order))
avg$panel <- factor(avg$panel, levels = c("Joint (x1, x2)", "Reference"))

p <- ggplot(avg, aes(separation, row, fill = ari)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  geom_text(aes(label = format_ari(ari), colour = ari > 0.6), size = 3) +
  facet_grid(panel ~ case, scales = "free_y", space = "free_y") +
  scale_fill_gradient(low = "#f2f6fc", high = "#1d4f91", limits = c(0, 1)) +
  scale_colour_manual(values = c("FALSE" = "black", "TRUE" = "white"),
                      guide = "none") +
  labs(x = "Best possible error rate using both variables (%)", y = NULL,
       fill = "Mean ARI") +
  theme_paper() +
  theme(panel.grid = element_blank(),
        strip.text = element_text(size = 9.5),
        strip.text.y = element_text(angle = -90, size = 10),
        axis.text.y = element_text(size = 10),
        legend.position = "right",
        legend.key.height = unit(1.2, "cm"))

save_paper_figure(p, "mj_methods_joint.pdf", width = 10, height = 4.6)
