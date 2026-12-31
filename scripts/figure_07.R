# Observed postures and model angle distributions (Fig. 7).
library(ggplot2)
library(patchwork)

field <- read.csv("data/scripts/figure_07_posture.csv")
model <- read.csv("data/scripts/figure_07_orientation_parameters.csv")
field$label <- factor(field$label, levels = rev(unique(field$label)))
model$label <- factor(model$label, levels = rev(unique(model$label)))

style <- theme_bw(base_size = 15) +
  theme(panel.grid = element_blank(), axis.text = element_text(color = "black", size = 15),
        axis.text.y = ggtext::element_markdown(size = 13.5),
        legend.position = "top", legend.title = element_blank(),
        legend.margin = margin(0), legend.box.spacing = unit(0, "pt"),
        legend.key.height = unit(16, "pt"), legend.text = element_text(size = 13),
        strip.background = element_blank(), strip.text = element_text(hjust = 0, face = "bold", size = 15),
        plot.title = element_text(face = "bold", size = 18), panel.spacing.y = unit(2, "pt"))

# The three activity reports give rounded percentages. The remainder
# has no breakdown by posture, so retain the separate gray category.
fills <- c(Vertical = "#8256A0", "Head-down" = "#176B93", Horizontal = "#81909C",
           "Head-up" = "#D8752B", "Vertical and inactive" = "#207767", "Other observations" = "#D8DCE0")
field$posture <- factor(field$posture, levels = names(fills))
selected <- subset(field, posture == "Vertical and inactive" |
                     (id == "ORI008" & posture == "Head-down") |
                     (id == "ORI011" & posture == "Head-up"))
selected$center <- selected$percent / 2
selected$center[selected$id == "ORI011"] <- 100 - selected$center[selected$id == "ORI011"]

observed <- ggplot(field, aes(percent, label, fill = posture)) +
  geom_col(width = 0.65, position = position_stack(reverse = TRUE)) +
  geom_text(data = selected, aes(x = center, label = paste0(round(percent, 2), "%"),
                                 color = posture == "Head-up"), size = 13, size.unit = "pt", show.legend = FALSE) +
  scale_color_manual(values = c("FALSE" = "white", "TRUE" = "black")) +
  facet_wrap(~section, ncol = 1, scales = "free_y", space = "free_y") +
  scale_fill_manual(values = fills, breaks = names(fills)[c(1, 3, 2, 4, 5, 6)]) +
  scale_y_discrete(expand = expansion(add = 0.75)) +
  scale_x_continuous(limits = c(0, 100), breaks = c(0, 50, 100), expand = expansion(c(0, 0.025))) +
  guides(fill = guide_legend(nrow = 3, byrow = TRUE)) +
  labs(title = expression(bolditalic("In situ")~bold(observations)), x = "Reported proportion (%)", y = NULL) +
  style +
  ggh4x::force_panelsizes(rows = unit(as.numeric(table(field$section)) * 0.175, "in"))

# Draw one distribution SD on either side of each mean. Distinguish
# body pitch from the incidence and swimbladder tilt conventions.
basis_colors <- c("Assumed" = "#BF812D", "Inferred from backscatter" = "#01665E")
angles <- ggplot(model, aes(mean, label, shape = basis)) +
  geom_vline(xintercept = 0, color = "#BBC5CD", linewidth = 0.3) +
  geom_segment(aes(x = mean - sd, xend = mean + sd, yend = label, color = basis), linewidth = 1.7) +
  geom_point(aes(fill = basis), size = 3.6) +
  facet_wrap(~reference, ncol = 1, scales = "free_y", space = "free_y") +
  scale_x_continuous(limits = c(-35, 90), breaks = c(-30, 0, 30, 60, 90)) +
  scale_color_manual(values = basis_colors) +
  scale_fill_manual(values = basis_colors) +
  scale_shape_manual(values = c("Assumed" = 21, "Inferred from backscatter" = 25)) +
  labs(title = "Model parameters", x = "Mean ± distribution SD (°)", y = NULL) +
  style + theme(legend.direction = "vertical", legend.key.width = unit(1, "cm"))

figure <- (observed | angles) & theme(plot.margin = margin(5, 10, 5, 5))

ggsave("figures/figure_07.png", figure, width = 12, height = 8, dpi = 300, bg = "white")
