# Body height and swimbladder volume (Fig. 2).
library(dplyr)
library(ggplot2)
library(patchwork)

fits <- read.csv("data/scripts/figure_02_allometry_fits.csv", fileEncoding = "UTF-8")
colors <- read.csv("data/scripts/figure_02_allometry_colors.csv")

# Average alternative fits within a study before giving studies equal weight
# within a species. Preserve the full standard length range in millimeters.
study <- fits |>
  group_by(panel, family, species, source_id) |>
  summarize(alpha = mean(alpha), beta = mean(beta), x_min = min(x_min), x_max = max(x_max),
            .groups = "drop")
taxa <- study |>
  group_by(panel, family, species) |>
  summarize(alpha = mean(alpha), beta = mean(beta), x_min = min(x_min), x_max = max(x_max),
            .groups = "drop")

# Larval and unidentified series contribute only to family means.
genera <- taxa |>
  filter(!grepl("larvae| spp\\.| sp\\.", species)) |>
  mutate(level = "Genus mean", species = sub(" .*", "", species))
families <- mutate(taxa, level = "Family mean", species = family)

# The intercept and slope refer to natural logarithms. Evaluate the mean
# relationship at 301 lengths spanning the contributing studies.
curves <- bind_rows(genera, families) |>
  group_by(panel, family, species, level) |>
  reframe(length_mm = exp(seq(log(min(x_min)), log(max(x_max)), length.out = 301)),
          value = exp(mean(alpha) + mean(beta) * log(length_mm))) |>
  left_join(colors, by = c("panel", "family", "species", "level")) |>
  mutate(level = factor(level, levels = c("Genus mean", "Family mean")))

# The two panels share the family colors and the line widths for rank.
key <- distinct(colors, family, family_color) |> arrange(family)
height <- subset(curves, panel == "body_height")
volume <- subset(curves, panel == "swimbladder_volume")

allometry_panel <- function(data, opacity) {
  ggplot(data, aes(length_mm, value, group = species, color = color)) +
    geom_path(data = subset(data, level == "Genus mean"), aes(linewidth = "Genus"),
              alpha = opacity, show.legend = c(color = FALSE, linewidth = TRUE)) +
    geom_path(data = subset(data, level == "Family mean"), aes(linewidth = "Family"),
              show.legend = c(color = TRUE, linewidth = TRUE)) +
    scale_x_continuous("Fish standard length (mm)", transform = "log2",
                       breaks = scales::breaks_log(n = 6, base = 2)(range(data$length_mm))) +
    scale_color_identity(guide = "legend", limits = unique(c(colors$color, key$family_color)),
                          breaks = key$family_color, labels = key$family) +
    scale_linewidth_manual(values = c(Genus = 0.5, Family = 1.9), breaks = c("Genus", "Family")) +
    guides(linewidth = guide_legend(order = 1, nrow = 1,
                                   override.aes = list(color = "gray35", alpha = c(0.22, 1))),
           color = guide_legend(order = 2, ncol = 5,
                                override.aes = list(linewidth = 1.25, alpha = 1)))
}

body <- allometry_panel(height, 0.33) +
  scale_y_continuous("Body height (mm)", breaks = scales::breaks_pretty(n = 6), limits = c(0, NA)) +
  coord_cartesian(xlim = c(5, 300), ylim = c(0, 55), expand = FALSE) +
  annotation_logticks(sides = "b", base = 2)

bladder <- allometry_panel(volume, 0.22) +
  scale_y_continuous(expression(Swimbladder~volume~(mm^3)), transform = "log2",
                     breaks = c(0.25, 2, 16, 128, 1024), labels = scales::label_number(accuracy = 0.01)) +
  coord_cartesian(xlim = c(5, 200), ylim = c(0.03, 1024), expand = FALSE) +
  annotation_logticks(sides = "bl", base = 2)

figure <- (body | bladder) + plot_layout(guides = "collect") + plot_annotation(tag_levels = "a") &
  theme_bw(base_size = 12) &
  theme(text = element_text(size = 15.35), axis.text = element_text(size = 16, color = "black"),
        panel.grid = element_blank(), legend.position = "top", legend.box = "vertical",
        legend.title = element_blank(), legend.text = element_text(size = 15),
        legend.key.spacing.y = unit(0, "pt"), legend.key.spacing.x = unit(2, "pt"),
        legend.spacing.y = unit(2, "pt"), legend.margin = margin(0),
        legend.box.spacing = unit(5, "pt"), plot.margin = margin(5.5, 20, 5.5, 5.5))

ggsave("figures/figure_02.png", figure, width = 13, height = 7.5, dpi = 300, bg = "white")
