install.packages("ggplot2")
install.packages("dplyr")
library(ggplot2)
library(dplyr)
df <- data.frame(
  Ligand = factor(c(
    rep("179", 10),
    rep("275", 10),
    rep("295", 10),
    rep("332", 10),
    rep("400", 10)
  ), levels = c("179", "275", "295", "332", "400")),
Affinity = c(
    # 179
    -8.7, -7.8, -7.8, -7.7, -7.4, -7.3, -7.1, -7.0, -7.0, -6.9,
    # 275
    -8.8, -8.6, -8.6, -8.6, -8.2, -7.9, -7.6, -7.4, -7.4, -7.3,
    # 295
    -8.7, -8.5, -8.5, -8.5, -8.4, -8.1, -8.1, -7.6, -7.5, -7.4,
    # 332
    -8.5, -8.4, -8.4, -8.4, -8.2, -8.0, -7.9, -7.7, -7.5, -7.4,
    # 400
    -8.6, -8.0, -7.9, -7.7, -7.7, -7.7, -7.6, -7.6, -7.5, -7.5
  )
)
my_colors <- c(
  "179" = "#c6deea",   # light blue
  "275" = "#efd999",   # light yellow
  "295" = "#c8e0a8",   # light green
  "332" = "#efb3b3",   # light pink/red
  "400" = "#d8c0ef"    # light purple
)
p <- ggplot(df, aes(x = Ligand, y = Affinity, fill = Ligand)) +
  geom_boxplot(width = 0.5, alpha = 0.75, outlier.shape = NA, color = "black") +
  geom_jitter(aes(color = Ligand), width = 0.08, size = 2.5, alpha = 0.9) +
  scale_fill_manual(values = my_colors) +
  scale_color_manual(values = c(
    "179" = "#2b83ba",
    "275" = "#d95f02",
    "295" = "#33a02c",
    "332" = "#e31a1c",
    "400" = "#6a3d9a"
  )) +
  labs(
    title = "Docking Affinity Distribution (Top 10 poses per Ligand)",
    x = "Lead Ligands",
    y = "AutoDock Vina Affinity (kcal/mol)"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 18),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(face = "bold"),
    legend.position = "none"
  )

print(p)
ggsave(
  "C:/Users/melam/OneDrive/Documents/Nirmal/2025-26/VirtualScreening/Graphs/docking_affinity_boxplot_final.png",
  plot = p,
  width = 12,
  height = 6,
  dpi = 600
)