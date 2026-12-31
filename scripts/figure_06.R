# Lipid composition by tissue (Fig. 6).
library(ggplot2)

lipids <- read.csv("data/scripts/figure_06_lipid_classes.csv")
lipids$family <- factor(lipids$family, levels = rev(sort(unique(lipids$family))))

# Keep combined wax and steryl ester assays separate from wax esters alone.
classes <- c("Wax esters", "Wax + steryl esters", "Triacylglycerols", "Phospholipids")
lipids$lipid_class <- factor(lipids$lipid_class, levels = classes)
tissues <- c("Whole body" = "#176B93", "Muscle / flesh" = "#D8752B", "Other tissue" = "#8256A0")

# Jitter only vertically to preserve the percentage of total extracted lipid.
figure <- ggplot(lipids, aes(value, family)) +
  geom_hline(data = unique(lipids["family"]), aes(yintercept = family), color = "gray80") +
  geom_point(aes(fill = tissue, shape = evidence), size = 2.8, alpha = 0.72, stroke = 1,
             position = position_jitter(width = 0, height = 0.19, seed = 21)) +
  facet_wrap(~lipid_class, nrow = 1) +
  scale_x_continuous(limits = c(0, 100), breaks = c(0, 50, 100), expand = expansion(c(0.03, 0.04))) +
  scale_fill_manual(values = tissues) +
  scale_shape_manual(values = c(Reported = 21, Estimated = 25)) +
  guides(fill = guide_legend(order = 2, override.aes = list(shape = 21)),
         shape = guide_legend(order = 1)) +
  labs(x = "Lipid class (% of total extracted lipid)", y = NULL) +
  theme_bw(base_size = 16) +
  theme(panel.grid = element_blank(), axis.text = element_text(size = 16, color = "black"),
        legend.position = "top", legend.box = "vertical", legend.title = element_blank(),
        legend.spacing.y = unit(0, "pt"), legend.margin = margin(0), legend.box.spacing = unit(0, "pt"),
        strip.background = element_blank(), strip.text = element_text(face = "bold", size = 17),
        panel.spacing.x = unit(12, "pt"), plot.margin = margin(6, 20, 6, 6))

ggsave("figures/figure_06.png", figure, width = 12, height = 9, dpi = 300, bg = "white")
