# Swimbladder geometry and predicted TS (Fig. 9) ----

library(ggplot2)
library(tidyr)
library(patchwork)

# Data -----------------------------------------------------------------------
fish <- read.csv("data/scripts/figure_09_outlines.csv")
shapes <- read.csv("data/scripts/figure_09_comparison.csv")
curves <- read.csv("data/scripts/figure_09_predictions.csv")
curves <- pivot_longer(curves, ends_with("_dB"), names_to = "model", values_to = "TS")
curves$model <- factor(curves$model, levels = unique(curves$model),
                       labels = c("Profile (BEM)", "Prolate spheroid (modal)",
                                  "Sphere (modal)", "Scoulding et al. (2015)"))

species <- unique(fish$species)
headings <- paste0("**", letters[1:4], "** &nbsp; *", species, "*")
fish$species <- factor(fish$species, levels = species, labels = headings)
shapes$species <- factor(shapes$species, levels = species)
curves$species <- factor(curves$species, levels = species)

# Theme ----------------------------------------------------------------------
colors <- c("#132e40", "#d05a13", "#2476b4", "#934270")
line_types <- c("solid", "43", "13", "6313")
anatomy_theme <- theme_void(base_size = 15) +
  theme(panel.spacing = unit(14, "pt"), strip.background = element_blank())

# Fish and swimbladders ------------------------------------------------------
body_plot <- ggplot(fish, aes(x, y, group = part)) +
  geom_polygon(fill = NA, color = colors[1], linewidth = 0.6) +
  facet_wrap(~species, nrow = 1) +
  coord_fixed(xlim = c(-1, 1), ylim = c(-0.52, 0.52), expand = FALSE) +
  anatomy_theme + theme(strip.text = ggtext::element_markdown(size = 15))

bladder_plot <- ggplot(shapes, aes(x_mm, y_mm)) +
  geom_path(data = subset(shapes, part != "label"),
            aes(group = part, color = part, linetype = part), linewidth = 0.65, show.legend = FALSE) +
  geom_text(data = subset(shapes, part == "label"), aes(label = label), parse = TRUE, size = 14 / .pt) +
  scale_color_manual(values = c(profile = colors[1], prolate = colors[2], sphere = colors[3],
                                 scale = "black", arc = "gray40", axis = "gray65", horizontal = "gray65")) +
  scale_linetype_manual(values = c(profile = "solid", prolate = "43", sphere = "13",
                                   scale = "solid", arc = "solid", axis = "solid", horizontal = "solid")) +
  facet_wrap(~species, nrow = 1) +
  coord_fixed(xlim = c(-2.5, 2.95), ylim = c(-1.64, 1.64), expand = FALSE) +
  anatomy_theme + theme(strip.text = element_blank(), legend.position = "none")

# Broadside predictions ------------------------------------------------------
ts_plot <- ggplot(curves, aes(frequency_Hz / 1000, TS, color = model, linetype = model)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~species, nrow = 1) +
  scale_color_manual(values = colors) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(breaks = seq(50, 200, 50)) +
  labs(x = "Frequency (kHz)", y = expression(italic(TS)~"("*dB~re~1~m^2*")")) +
  theme_bw(base_size = 16) +
  theme(panel.grid = element_blank(), panel.spacing = unit(14, "pt"),
        axis.text = element_text(color = "black", size = 14),
        strip.text = element_blank(), legend.position = "top",
        legend.title = element_blank(), legend.key.width = unit(36, "pt"))

# Manuscript figure ----------------------------------------------------------
figure <- (body_plot / bladder_plot / ts_plot) +
  plot_layout(heights = c(0.53, 0.61, 0.94), guides = "collect") &
  theme(legend.position = "top", legend.box.spacing = unit(3, "pt"))

ggsave("figures/figure_09.png", figure, width = 14, height = 8.2, dpi = 300, bg = "white")
