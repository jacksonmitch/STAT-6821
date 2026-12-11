library(ggplot2)

group_colours <- c("1" = "#2a78d6", "2" = "#eb6834", "3" = "#1baf7a")

highlight_colours <- c(red = "#d62828", green = "#2a9d48", teal = "#00838f")

format_ari <- function(ari) {
  ari <- round(ari, 2)
  ari[ari == 0] <- 0
  sprintf("%.2f", ari)
}

theme_paper <- function() {
  theme_bw(base_size = 14) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "grey88"),
      panel.border = element_rect(colour = "grey60", fill = NA),
      axis.ticks = element_line(colour = "grey60"),
      strip.background = element_rect(fill = "grey92", colour = "grey60"),
      strip.text = element_text(size = 14, face = "bold"),
      legend.position = "bottom",
      plot.background = element_rect(fill = "white", colour = NA)
    )
}

save_paper_figure <- function(plot, file, width = 10, height = 4.8) {
  ggsave(file.path("figures", "paper", file), plot, width = width,
         height = height, device = cairo_pdf)
}

mj_case_labels <- c("Spherical" = "Uncorrelated",
                    "Along the line" = "Shift with correlation",
                    "Against the tilt" = "Shift against correlation",
                    "Different tilts" = "Opposite correlations")

mj_separation_labels <- c("0.1%" = "0.1", "1%" = "1", "5%" = "5", "10%" = "10")
