# Swimbladder inclination (Fig. 3). Angles are relative to the body axis.
library(ggplot2)

fish <- read.csv("data/scripts/figure_03_inclination.csv")
fish$row <- rev(seq_len(nrow(fish)))
# Abbreviate repeated genera without merging the three D. theta series.
genus <- sub(" .*", "", fish$species)
fish$label <- fish$species
fish$label[duplicated(genus)] <- sub("^(.).* ", "\\1. ", fish$species[duplicated(genus)])

# Keep study series separate. A single radiograph supplies only an angle.
series <- subset(fish, n > 1)
single <- subset(fish, n == 1)

inclination <- ggplot(fish, aes(y = row)) +
  geom_hline(aes(yintercept = row), color = "gray80") +
  geom_errorbar(data = series, orientation = "y", width = 0.33, linewidth = 1.5,
                aes(xmin = min_deg, xmax = max_deg, color = "Range")) +
  geom_segment(data = series, linewidth = 4.25,
               aes(x = mean_deg - sd_deg, xend = mean_deg + sd_deg,
                   yend = row, color = "Mean ± SD")) +
  geom_point(data = series, aes(x = mean_deg), shape = 21, size = 4,
             fill = "gray50", stroke = 1.15) +
  geom_point(data = single, aes(x = individual_deg, color = "Single specimen"),
             shape = 18, size = 5.4) +
  scale_color_manual(values = c("Range" = "#687681", "Mean ± SD" = "#176B93",
                                 "Single specimen" = "#BF5919"),
                      breaks = c("Range", "Mean ± SD", "Single specimen")) +
  scale_x_continuous(breaks = seq(0, 45, 5), limits = c(0, 45), expand = expansion(0.015)) +
  scale_y_continuous(breaks = fish$row, labels = fish$label, expand = expansion(add = 0.6)) +
  labs(x = "Swimbladder inclination relative to the body axis (°)", y = NULL, color = NULL) +
  theme_bw(base_size = 15.35) +
  theme(panel.grid = element_blank(), legend.position = "top",
        axis.text = element_text(color = "black", size = 16),
        axis.text.y = element_text(face = "italic"), legend.margin = margin(0),
        legend.box.spacing = unit(2, "pt"), plot.margin = margin(5.5, 20, 5.5, 5.5))

ggsave("figures/figure_03.png", inclination, width = 12, height = 8.3, dpi = 300, bg = "white")
