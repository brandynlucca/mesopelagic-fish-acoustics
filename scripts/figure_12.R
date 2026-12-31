# Sampling variability (Fig. 12). Saved factors are the 95th percentiles
# for the same integer echo counts and proportions of gas-bearing fish.
library(ggplot2)
library(patchwork)

sampling <- read.csv("data/scripts/figure_12_echo_sampling.csv")
counts <- unique(sampling$echo_samples)
percent <- 100 * sampling$gas_fraction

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
  guide = guide_colorbar(title.position = "top", barwidth = unit(24, "cm"), barheight = unit(0.46, "cm")))

style <- theme_bw(base_size = 15.35) +
  theme(panel.grid = element_blank(), axis.text = element_text(size = 18, color = "black"),
        plot.title = element_text(face = "bold", size = 20), plot.title.position = "panel",
        legend.position = "bottom", legend.title = element_text(hjust = 0.5),
        legend.text = element_text(size = 15), legend.margin = margin(0), legend.box.spacing = unit(3, "pt"),
        plot.margin = margin(6, 30, 5, 6))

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
  list(geom_path(data = lines, aes(x, y, group = id), linewidth = 0.5, inherit.aes = FALSE),
       geom_label(data = labels, aes(x, y, label = paste0(level, "×")), inherit.aes = FALSE,
                  size = 4.3, linewidth = 0, label.padding = unit(0.1, "lines")))
}

# Interpolate only the background colors onto a regular log grid.
# The contours use the calculated values at the original sample counts.
sampling_panel <- function(values, title, at) {
  log_count <- seq(1, 4, length.out = 241)
  grid <- expand.grid(n = 10^log_count, gas = unique(percent))
  factors <- matrix(values, nrow = length(counts))
  grid$factor <- as.vector(apply(factors, 2, function(z) approx(log10(counts), z, xout = log_count)$y))

  ggplot(grid, aes(n, gas)) +
    geom_raster(aes(fill = factor)) +
    isolines(sampling$echo_samples, percent, values, at) +
    scale_x_log10(breaks = c(10, 100, 1000, 10000), labels = scales::label_comma()) +
    annotation_logticks(sides = "b", base = 10) + gas_axis + gas_ticks +
    coord_cartesian(xlim = range(counts), ylim = c(0, 100), expand = FALSE) +
    labs(title = title, x = "Independent echo samples", fill = "95th percentile of relative biomass change") +
    fill + style
}

left <- data.frame(level = c(1.05, 1.1, 1.25, 1.5, 2), x = c(2800, 900, 180, 60, 20), y = c(6, 5, 5, 5, 2))
right <- data.frame(level = c(1.05, 1.1, 1.25, 1.5, 2, 3, 4),
                    x = c(4200, 1400, 1700, 550, 200, 55, 20), y = c(35, 22, 3, 2, 1, 1, 1))
a <- sampling_panel(sampling$interspersed, "a  Interspersed", left)
b <- sampling_panel(sampling$separate_patches, "b  Separate patches", right)
figure <- (a | b) + plot_layout(guides = "collect") & theme(legend.position = "bottom")

ggsave("figures/figure_12.png", figure, width = 11.25, height = 6.45, dpi = 350, bg = "white")
