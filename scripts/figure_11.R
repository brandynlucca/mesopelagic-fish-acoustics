# Conversion of backscatter to biomass (Fig. 11).
library(ggplot2)
library(patchwork)

# The grid stores dimensionless biomass factors. The reference ellipsoid
# has elongation and slenderness of 5 with zero mean tilt and a 15° SD.
grid <- read.csv("data/scripts/figure_11_biomass_conversion.csv")
shape <- subset(grid, series == "Morphology")
tilt <- subset(grid, series == "Orientation")
material <- subset(grid, series == "Material properties and gas fraction")
material$percent <- 100 * material$gas_fraction

# Zero gas belongs on the axis. Generate ticks in percent, then transform
# the tick positions with the same pseudo-log scale as the biomass grid.
gas_scale <- scales::transform_pseudo_log(sigma = 0.1, base = 10)
gas_axis <- scale_y_continuous("Gas-bearing fish (%)", transform = gas_scale,
                               breaks = c(0, 0.1, 0.5, 1, 5, 10, 50, 100),
                               labels = c("0", "0.1", "0.5", "1", "5", "10", "50", "100"))
gas_ticks <- annotation_logticks(sides = "l", base = 10, scaled = FALSE)
gas_ticks$geom <- ggproto(NULL, GeomLogticks,
  draw_panel = function(data, panel_params, coord, ...) {
    mapped <- ggproto(NULL, coord, transform = function(data, params) {
      data$y <- gas_scale$transform(data$y)
      coord$transform(data, panel_params)
    })
    GeomLogticks$draw_panel(data, list(y.range = c(-1, 2)), mapped,
                            sides = "l", base = 10, scaled = FALSE)
  })

# Use the same colors for biomass factors in both comparisons.
fill <- scale_fill_gradientn(
  colors = c("#174A87", "#4285BE", "#8BC3E2", "#F8F8F8", "#FCD5BA",
              "#F58D69", "#CD3E3E", "#A32038", "#751232", "#430728"),
  values = scales::rescale(log2(c(1/128, 0.125, 0.5, 1, 1.2, 1.8, 4, 8, 32, 128))),
  transform = "log2", limits = c(1/128, 128),
  breaks = c(0.01, 0.02, 0.05, 0.1, 0.25, 0.5, 1, 2, 4, 8, 16, 32, 64, 128),
  labels = function(x) paste0(x, "×"),
  guide = guide_colorbar(title.position = "top", barwidth = unit(28, "cm"), barheight = unit(0.46, "cm")))

style <- theme_bw(base_size = 15.35) +
  theme(panel.grid = element_blank(), axis.text = element_text(size = 18, color = "black"),
        plot.title = element_text(face = "bold", size = 20), plot.title.position = "plot",
        legend.position = "bottom", legend.title = element_text(hjust = 0.5),
        legend.text = element_text(size = 15), legend.margin = margin(0), legend.box.spacing = unit(3, "pt"),
        plot.margin = margin(6, 22, 5, 6))

# Work in the original coordinates for contours. Position each label
# on the nearest contour vertex to a chosen location inside the panel.
isolines <- function(x, y, z, at) {
  paths <- contourLines(unique(x), unique(y), matrix(z, nrow = length(unique(x))), levels = at$level)
  lines <- do.call(rbind, lapply(seq_along(paths), function(i) {
    path <- paths[[i]]
    data.frame(x = path$x, y = path$y, level = path$level, id = i)
  }))
  labels <- do.call(rbind, lapply(seq_len(nrow(at)), function(i) {
    line <- subset(lines, level == at$level[i])
    distance <- ((line$x - at$x[i]) / diff(range(x)))^2 + ((line$y - at$y[i]) / diff(range(y)))^2
    line[which.min(distance), ]
  }))
  list(geom_path(data = lines, aes(x, y, group = id, linewidth = level == 1), inherit.aes = FALSE),
       scale_linewidth_manual(values = c("FALSE" = 0.5, "TRUE" = 1.2), guide = "none"),
       geom_label(data = labels, aes(x, y, label = paste0(level, "×")), inherit.aes = FALSE,
                  size = 4.3, linewidth = 0, label.padding = unit(0.1, "lines")))
}

# The first two grids have evenly spaced coordinates. Draw the reference
# contour heavier than the other biomass factors.
shape_labels <- data.frame(level = c(0.05, 0.1, 0.25, 0.5, 1, 2, 4, 8, 16, 32),
                           x = c(9.42, 7.65, 8, 8.5, 7.5, 4.4, 3, 2.5, 1.8, 1.6),
                           y = c(1.32, 1.71, 3.4, 6, 8, 7, 7, 8, 7.5, 9.28))
a <- ggplot(shape, aes(elongation, slenderness)) +
  geom_raster(aes(fill = biomass_factor)) +
  with(shape, isolines(elongation, slenderness, biomass_factor, shape_labels)) +
  annotate("point", x = 5, y = 5, size = 3.7) +
  scale_x_continuous(breaks = c(1, 2, 4, 6, 8, 10)) +
  scale_y_continuous(breaks = c(1, 2, 4, 6, 8, 10)) +
  coord_cartesian(xlim = c(1, 10), ylim = c(1, 10), expand = FALSE) +
  labs(title = "a  Morphology", x = "Elongation (length / height)", y = "Slenderness (length / width)")

tilt_labels <- data.frame(level = c(0.5, 1, 1.5, 2, 4, 8, 16),
                          x = c(3, 7, 13, 22, 25, 26, 28), y = c(3, 12, 20, 24, 11, 6, 3))
b <- ggplot(tilt, aes(tilt_center_deg, tilt_sd_deg)) +
  geom_raster(aes(fill = biomass_factor)) +
  with(tilt, isolines(tilt_center_deg, tilt_sd_deg, biomass_factor, tilt_labels)) +
  scale_x_continuous(breaks = seq(0, 30, 5)) +
  scale_y_continuous(breaks = seq(0, 30, 5)) +
  coord_cartesian(xlim = c(0, 30), ylim = c(0, 30), expand = FALSE) +
  labs(title = "b  Orientation", x = "Mean tilt (°)", y = "Tilt SD (degrees)")

# The body contribution scales with squared relative material contrast.
# The added gas contribution is 99 times the reference body cross section.
limits <- range(material$relative_material_contrast)
levels_c <- c(0.02, 0.05, 0.1, 0.25, 0.5, 1, 2)
paths <- do.call(rbind, lapply(levels_c, function(level) {
  x <- seq(limits[1], min(limits[2], sqrt(1 / level)), length.out = 501)
  data.frame(x, y = pmax(0, 100 * (1 / level - x^2) / 99), level)
}))
labels <- data.frame(level = levels_c, x = c(1.36, 1.36, 1.36, 1.36, 1.08, 0.82, 0.53))
labels$y <- with(labels, 100 * (1 / level - x^2) / 99)
c_panel <- ggplot(material, aes(relative_material_contrast, percent)) +
  geom_raster(aes(fill = biomass_factor)) +
  geom_path(data = paths, aes(x, y, group = level, linewidth = level == 1)) +
  scale_linewidth_manual(values = c("FALSE" = 0.5, "TRUE" = 1.2), guide = "none") +
  geom_label(data = labels, aes(x, y, label = paste0(level, "×")), size = 4.3,
             linewidth = 0, label.padding = unit(0.1, "lines")) +
  scale_x_continuous(breaks = seq(0.5, 1.5, 0.25)) + gas_axis + gas_ticks +
  coord_cartesian(xlim = limits, ylim = c(0, 100), expand = FALSE) +
  labs(title = "c  Material properties and gas fraction", x = "Relative body material properties")

figure <- (a | b | c_panel) + plot_layout(guides = "collect") &
  fill & style & labs(fill = "Relative biomass change")
ggsave("figures/figure_11.png", figure, width = 15, height = 5.95, dpi = 350, bg = "white")
