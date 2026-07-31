args <- commandArgs(trailingOnly = FALSE)
script_arg <- grep("^--file=", args, value = TRUE)
script_dir <- if (length(script_arg)) dirname(normalizePath(sub("^--file=", "", script_arg[1]))) else getwd()

project_lib <- normalizePath(file.path(script_dir, "..", "r-library"), mustWork = FALSE)
if (dir.exists(project_lib)) .libPaths(c(project_lib, .libPaths()))

library(ggplot2)
library(cowplot)

d <- read.csv(file.path(script_dir, "R025_2025_fertilizer_yield_data.csv"),
              check.names = FALSE)
d$Treatment <- factor(
  d$Treatment,
  levels = c("Farmer practice", "Precision recommendation")
)

means <- aggregate(cbind(Total_N_kg_ha, Grain_yield_dt_ha) ~ Treatment, d, mean)
n_farmer <- means$Total_N_kg_ha[means$Treatment == "Farmer practice"]
n_precision <- means$Total_N_kg_ha[means$Treatment == "Precision recommendation"]
y_farmer <- means$Grain_yield_dt_ha[means$Treatment == "Farmer practice"]
y_precision <- means$Grain_yield_dt_ha[means$Treatment == "Precision recommendation"]
n_reduction <- 100 * (n_farmer - n_precision) / n_farmer
y_change <- 100 * (y_precision - y_farmer) / y_farmer

cols <- c("Farmer practice" = "#D55E00", "Precision recommendation" = "#0072B2")
base_theme <- theme_classic(base_size = 17) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 15),
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 15),
    plot.title = element_text(size = 19, face = "bold"),
    plot.subtitle = element_text(size = 15),
    plot.margin = margin(12, 14, 8, 8)
  )

make_panel <- function(value, ylabel, title, subtitle, ylim) {
  summary_d <- aggregate(d[[value]], list(Treatment = d$Treatment),
                         function(x) c(mean = mean(x), se = sd(x) / sqrt(length(x))))
  summary_d <- data.frame(
    Treatment = summary_d$Treatment,
    mean = summary_d$x[, "mean"],
    se = summary_d$x[, "se"]
  )

  ggplot(d, aes(x = Treatment, y = .data[[value]], group = Cultivar)) +
    geom_line(color = "grey70", linewidth = 0.65) +
    geom_point(aes(color = Treatment), size = 3.5, alpha = 0.85) +
    geom_errorbar(
      data = summary_d,
      aes(x = Treatment, y = mean, ymin = mean - se, ymax = mean + se, group = NULL),
      inherit.aes = FALSE, width = 0.10, linewidth = 0.9, color = "black"
    ) +
    geom_point(
      data = summary_d,
      aes(x = Treatment, y = mean, group = NULL),
      inherit.aes = FALSE, shape = 23, size = 5.2, stroke = 1.1,
      fill = "white", color = "black"
    ) +
    scale_color_manual(values = cols) +
    scale_x_discrete(labels = c("Farmer\npractice", "Precision\nrecommendation")) +
    scale_y_continuous(limits = ylim, expand = expansion(mult = c(0.03, 0.08))) +
    labs(x = NULL, y = ylabel, title = title, subtitle = subtitle, color = NULL) +
    guides(color = "none") +
    base_theme
}

p_n <- make_panel(
  "Total_N_kg_ha",
  expression("Total N applied (kg N ha"^{-1}*")"),
  "(a) Nitrogen fertilizer input",
  sprintf("Mean: %.1f vs %.1f kg N ha-1  |  %.1f%% reduction",
          n_farmer, n_precision, n_reduction),
  c(135, 225)
)

p_y <- make_panel(
  "Grain_yield_dt_ha",
  expression("Grain yield (dt ha"^{-1}*"; 86% DM)"),
  "(b) Grain yield",
  sprintf("Mean: %.2f vs %.2f dt ha-1  |  %.1f%% change",
          y_farmer, y_precision, y_change),
  c(38, 82)
)

fig <- plot_grid(p_n, p_y, nrow = 1, align = "hv")
title <- ggdraw() +
  draw_label(
    "Precision recommendation reduced N input while maintaining grain yield",
    fontface = "bold", size = 19, x = 0.5, hjust = 0.5
  )
out <- plot_grid(title, fig, ncol = 1, rel_heights = c(0.10, 0.90))

ggsave(file.path(script_dir, "R025_2025_fertilizer_yield_comparison.png"),
       out, width = 11.69, height = 6.8, units = "in", dpi = 300,
       device = png, type = "quartz", bg = "white")
ggsave(file.path(script_dir, "R025_2025_fertilizer_yield_comparison.pdf"),
       out, width = 11.69, height = 6.8, units = "in",
       device = pdf, bg = "white")

cat(sprintf("N reduction: %.3f%%; yield change: %.3f%%\n",
            n_reduction, y_change))
