# Predicted TS by frequency and angle from broadside (Fig. 8).
library(ggplot2)
library(ggh4x)
library(patchwork)
curves <- read.csv("data/scripts/figure_08_predictions.csv")
states <- c("Gas-filled swimbladder", "Lipid-filled swimbladder", "Swimbladderless")
curves$state <- factor(curves$state, levels = states)
curves$depth <- factor(curves$depth_m, levels = c(50, 500, NA), exclude = NULL,
                       labels = c("50 m", "500 m", "No gas"))

colors <- c("Cyclothone braueri" = "#167100", "Benthosema glaciale" = "#105190",
             "Pollichthys mauli" = "#A78750", "Stenobrachius leucopsarus" = "#53A0E0",
             "Stenobrachius nannochir" = "#315DC4", "Stomias boa" = "#FACD09",
             "Notoscopelus japonicus" = "#4293DA")
species_labels <- expression(italic(C.~braueri), italic(B.~glaciale), italic(P.~mauli),
                             italic(S.~leucopsarus), italic(S.~nannochir),
                             italic(S.~boa), italic(N.~japonicus))

style <- theme_bw(base_size = 12, base_family = "sans") +
  theme(
    text = element_text(size = 15.35, color = "black"),
    axis.text = element_text(size = 18, color = "black"),
    legend.text = element_text(size = 15),
    panel.grid = element_blank(),
    legend.key.spacing.y = unit(0, "pt"),
    legend.key.spacing.x = unit(2, "pt"),
    legend.position = "top",
    legend.box = "vertical",
    legend.title = element_text(size = 15),
    legend.spacing.y = unit(2, "pt"),
    legend.margin = margin(0),
    legend.box.spacing = unit(2, "pt"),
    strip.background = element_blank(),
    strip.text = element_text(face = "bold", size = 18),
    plot.title = element_text(face = "bold", size = 20),
    plot.margin = margin(t = 5.5, r = 20, b = 5.5, l = 5.5, unit = "pt")
  ) +
  theme(strip.text.y.left = element_text(angle = 90, face = "bold"),
        strip.background = element_rect(fill = "#EDF1F3", color = NA),
        strip.placement = "outside", panel.spacing = unit(2, "pt"),
        plot.title = element_text(hjust = 0.5))

# Align the three anatomical rows. Print the side strips only once.
column_plot <- function(data, tags, heading) {
  data$heading <- heading
  labels <- data.frame(state = factor(states, levels = states), tag = tags)
  # Give the two rows without gas a common TS scale within each column.
  bounds <- expand.grid(state = factor(states[2:3], levels = states),
                        TS_dB = range(data$TS_dB[data$state != states[1]]))
  p <- ggplot(data, aes(y = TS_dB, color = species, linewidth = depth,
                        group = interaction(species, depth))) +
    facet_grid2(rows = vars(state), cols = vars(heading), scales = "free_y",
                switch = "y", axes = "x", remove_labels = "x") +
    geom_blank(data = bounds, aes(y = TS_dB), inherit.aes = FALSE) +
    geom_line(show.legend = TRUE) +
    geom_text(data = labels, aes(label = tag), x = -Inf, y = Inf, inherit.aes = FALSE,
              hjust = -1, vjust = 1.35, fontface = "bold", size = 15.35 / .pt) +
    scale_y_continuous(expand = expansion(mult = c(0.05, 0.16))) +
    scale_color_manual(values = colors, limits = names(colors), labels = species_labels) +
    scale_linewidth_manual(values = c("50 m" = 1.7, "500 m" = 0.65, "No gas" = 1.7),
                          limits = c("50 m", "500 m", "No gas"), breaks = c("50 m", "500 m")) +
    labs(y = NULL, color = NULL, linewidth = "Depth") +
    guides(color = guide_legend(order = 1, nrow = 1, override.aes = list(linewidth = 1.7)),
           linewidth = guide_legend(order = 2, theme = theme(legend.key.width = unit(38, "pt")))) +
    style +
    theme(panel.spacing.y = unit(0, "pt"),
          plot.margin = margin(5.5, 1, 5.5, 1),
          axis.ticks.length = unit(-3, "pt"),
          axis.text.y = element_text(margin = margin(r = 3)),
          axis.text.x = element_text(margin = margin(t = 4)),
          axis.title.y = element_text(margin = margin(l = 6, r = 3)),
          strip.background.x = element_blank(),
          strip.text.x = element_text(size = 15.35, face = "bold"))
  p
}

upper_kHz <- max(curves$frequency_Hz[curves$axis == "frequency"]) / 1000
broadside <- column_plot(subset(curves, axis == "frequency"), c("a", "d", "g"),
                         "Broadside") +
  aes(x = frequency_Hz / 1000) +
  scale_x_log10(breaks = c(1, 10, 38, 120, upper_kHz), limits = c(1, upper_kHz)) +
  annotation_logticks(sides = "b", base = 10) +
  theme(axis.text.x = element_text(size = 16)) +
  labs(x = "Frequency (kHz)", y = expression(italic(TS)~"("*dB~re~1~m^2*")"))

angle_plot <- function(f, tags) {
  data <- subset(curves, axis == "angle" & frequency_Hz == f)
  column_plot(data, tags, paste(f / 1000, "kHz")) +
    theme(strip.text.y.left = element_blank(), strip.switch.pad.grid = unit(0, "pt")) +
    aes(x = angle_deg) +
    scale_x_continuous(breaks = seq(-45, 45, 15)) +
    labs(x = "Angle from broadside (\u00b0)")
}

angle_38 <- angle_plot(38000, c("b", "e", "h"))
angle_120 <- angle_plot(120000, c("c", "f", "i"))
figure <- (broadside | angle_38 | angle_120) +
  plot_layout(guides = "collect") & theme(legend.position = "top", legend.box = "vertical")

# Place the anatomical labels to the left of the shared TS title.
grDevices::pdf(NULL)
panels <- patchworkGrob(figure)
invisible(grDevices::dev.off())
ts_title <- which(panels$layout$name == "ylab-l-1")
strip <- grep("^strip-l", panels$layout$name)[1]
columns <- panels$layout$l[c(ts_title, strip)]
panels$widths[columns] <- panels$widths[rev(columns)]
panels$layout[c(ts_title, strip), c("l", "r")] <- panels$layout[c(strip, ts_title), c("l", "r")]
figure <- wrap_elements(full = panels)

ggsave("figures/figure_08.png", figure, width = 14, height = 11.6, dpi = 300, bg = "white")
