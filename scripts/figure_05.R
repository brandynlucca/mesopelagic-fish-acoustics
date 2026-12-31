# Material properties (Fig. 5).
library(dplyr)
library(ggplot2)
library(patchwork)

properties <- read.csv("data/scripts/figure_05_material_properties.csv")
gravity <- read.csv("data/scripts/figure_05_specific_gravity.csv")

# Only point estimates belong in the scatterplot. Draw reported ranges
# and strict upper bounds separately on the specific gravity axis.
points <- gravity |>
  filter(type == "point") |>
  mutate(property = "gravity", value = lo, material = "Body", evidence = "Measured / converted")
density <- bind_rows(subset(properties, property %in% c("density", "g")), points)
sound <- subset(properties, property %in% c("speed", "h"))

# The labels g and h denote density contrast and sound speed contrast.
titles <- c(density = "bold('Density (kg m⁻³)')", g = "bolditalic(g)",
            gravity = "bold('Specific gravity')", speed = "bold('Sound speed (m s⁻¹)')",
            h = "bolditalic(h)")
colors <- c(Body = "#176B93", Flesh = "#D8752B", Lipid = "#218B72", "Other tissue" = "#8256A0")

property_row <- function(data, title) {
  families <- sort(setdiff(data$family, "Mixed/unidentified"))
  data$family <- factor(data$family, levels = rev(c(families, "Mixed/unidentified")))
  data$property <- factor(data$property, levels = names(titles))
  reference <- subset(data, property %in% c("g", "h")) |> distinct(property)

  ggplot(data, aes(value, family)) +
    geom_hline(data = distinct(data, family), aes(yintercept = family), color = "gray80") +
    geom_vline(data = reference, aes(xintercept = 1), color = "#89959E",
               linetype = "dashed", linewidth = 1.6) +
    geom_point(aes(fill = material, shape = evidence), size = 2.8, alpha = 0.85, stroke = 1,
               position = position_jitter(width = 0, height = 0.17, seed = 17)) +
    facet_wrap(~property, nrow = 1, scales = "free_x", strip.position = "bottom",
               labeller = as_labeller(titles, label_parsed)) +
    scale_fill_manual(values = colors) +
    scale_shape_manual(values = c("Measured / converted" = 21, Adopted = 25),
                       breaks = c("Measured / converted", "Adopted"),
                       labels = c("Measured/derived", "Adopted")) +
    scale_x_continuous(breaks = scales::breaks_pretty(3),
                       labels = function(x) format(round(x, 2), trim = TRUE)) +
    guides(fill = guide_legend(order = 1, override.aes = list(shape = 21)),
           shape = guide_legend(order = 2)) +
    labs(title = title, x = NULL, y = NULL) +
    theme_bw(base_size = 16) +
    theme(panel.grid = element_blank(), legend.position = "top", legend.title = element_blank(),
          legend.margin = margin(0), legend.box.spacing = unit(0, "pt"),
          axis.text = element_text(size = 16, color = "black"),
          strip.placement = "outside", strip.background = element_blank(),
          strip.text = element_text(size = 16), plot.title = element_text(face = "bold"))
}

a <- property_row(density, "a  Density")
b <- property_row(sound, "b  Sound speed") + theme(legend.position = "none")

intervals <- subset(gravity, type != "point")
intervals$property <- factor("gravity", levels = names(titles))
intervals$row <- match(intervals$family, levels(a$data$family)) + seq(-0.17, 0.17, length.out = nrow(intervals))
a <- a +
  geom_segment(data = subset(intervals, type == "range"), aes(x = lo, xend = hi, y = row, yend = row),
               color = colors["Body"], linewidth = 0.55) +
  geom_segment(data = subset(intervals, type == "bound"), aes(x = hi, xend = hi - 0.002, y = row, yend = row),
               color = colors["Body"], linewidth = 0.55, arrow = arrow(length = unit(1.4, "mm")))

# Reserve the last column of the lower row to keep panel widths equal.
lower <- (b | plot_spacer()) + plot_layout(widths = c(2, 1))
figure <- a / lower + plot_layout(heights = c(22, 6))
ggsave("figures/figure_05.png", figure, width = 14, height = 9.78, dpi = 228, bg = "white")
