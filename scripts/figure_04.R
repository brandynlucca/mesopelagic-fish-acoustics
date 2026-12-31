# Swimbladder states by family (Fig. 4).
library(dplyr)
library(ggplot2)

fish <- read.csv("data/scripts/figure_04_swimbladder_states.csv")

# A comma separates distinct reported states. Gas-lipid denotes simultaneous
# gas and lipid in a bladder. Count every species once.
fish$states[grepl(",", fish$states)] <- "mixed"
fish$state <- match(fish$states, c("gas", "lipid", "gas-lipid", "absent", "mixed"))

# Arrange families alphabetically in three columns, read down then across.
families <- count(fish, family)
index <- seq_len(nrow(families)) - 1
rows <- ceiling(nrow(families) / 3)
families$block <- index %/% rows + 1
families$row <- rows - index %% rows

cells <- count(fish, family, state, name = "species") |>
  left_join(families, by = "family") |>
  mutate(fraction = species / n, x = 3.74 + 0.82 * state)
headers <- data.frame(x = 3.74 + 0.82 * (1:5), label = c("Gas", "Lipid", "Both", "Absent", "Mixed"))

matrix_plot <- ggplot() +
  geom_rect(data = subset(families, row %% 2 == 1),
            aes(xmin = 0, xmax = 8.25, ymin = row - 0.48, ymax = row + 0.48), fill = "#F6F7F9") +
  geom_tile(data = cells, aes(x, row, fill = fraction), width = 0.78, height = 0.91) +
  geom_text(data = families, aes(0.02, row, label = family), hjust = 0, size = 5, color = "#17212B") +
  geom_text(data = families, aes(3.73, row, label = n), fontface = "bold", size = 5, color = "#263442") +
  geom_text(data = cells, aes(x, row, label = species, color = fraction >= 0.63), size = 5) +
  scale_color_manual(values = c("FALSE" = "#112A3B", "TRUE" = "white"), guide = "none") +
  annotate("text", x = 0.02, y = rows + 2.3, label = "Family", hjust = 0, fontface = "bold", size = 5) +
  annotate("text", x = 3.73, y = rows + 2.3, label = "n", fontface = "italic", size = 5) +
  geom_text(data = headers, aes(x, rows + 2.3, label = label), angle = 60, fontface = "bold", size = 4.5) +
  geom_hline(yintercept = c(0.45, rows + 0.63), linewidth = 0.21, color = "#8A97A5") +
  facet_wrap(~block, nrow = 1) +
  coord_cartesian(xlim = c(0, 8.35), ylim = c(0.3, rows + 3.6), expand = FALSE) +
  scale_fill_gradientn("Fraction within family", limits = c(0, 1),
                       colors = c("#F0F4F8", "#C6DCEB", "#86B6D3", "#427DA8", "#164C76"),
                       guide = guide_colorbar(title.position = "top", barwidth = unit(7, "cm"),
                                               barheight = unit(0.25, "cm"))) +
  theme_void(base_size = 15) +
  theme(strip.text = element_blank(), panel.spacing = unit(0.1, "in"),
        legend.position = "top", legend.title = element_text(hjust = 0.5),
        legend.margin = margin(0), plot.margin = margin(6, 5, 5, 5))

ggsave("figures/figure_04.png", matrix_plot, width = 14, height = 11.2, dpi = 240, bg = "white")
