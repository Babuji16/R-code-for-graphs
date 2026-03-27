install.packages(c("ggplot2", "reshape2", "gridExtra", "grid"))
library(ggplot2)
library(reshape2)
library(gridExtra)
library(grid)
df <- data.frame(
  Ligand = c("179", "275", "295", "332", "400"),
  EZH2 = c(-8.7, -8.8, -8.7, -8.5, -8.6),
  Albumin = c(-8.6, -9.1, -9.3, -8.8, -8.0),
  AGP = c(-7.8, -8.5, -8.2, -8.6, -8.4),
  stringsAsFactors = FALSE
)
df$`(EZH2-Albumin)` <- round(df$EZH2 - df$Albumin, 1)
df$`(EZH2-AGP)` <- round(df$EZH2 - df$AGP, 1)
heat_df <- melt(
  df[, c("Ligand", "EZH2", "Albumin", "AGP")],
  id.vars = "Ligand",
  variable.name = "Target",
  value.name = "Affinity"
)
heat_df$Ligand <- factor(heat_df$Ligand, levels = c("179", "275", "295", "332", "400"))
heat_df$Target <- factor(heat_df$Target, levels = c("EZH2", "Albumin", "AGP"))
p_heat <- ggplot(heat_df, aes(x = Target, y = Ligand, fill = Affinity)) +
  geom_tile(color = NA) +
  geom_text(aes(label = sprintf("%.1f", Affinity)), color = "black", size = 5) +
  scale_fill_gradientn(
    colours = c("#440154", "#3b528b", "#21918c", "#5ec962", "#fde725"),
    limits = c(-9.3, -7.8),
    name = "Affinity (kcal/mol)"
  ) +
  labs(
    title = "Secondary Validation Screening (Plasma Proteins:\nAlbumin & AGP)",
    x = "Protein target / counter-screen",
    y = "Ligand model"
  ) +
  theme_minimal(base_size = 16) +
  theme(
    plot.title = element_text(size = 22, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 15),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12),
    panel.grid = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )
table_df <- data.frame(
  Ligands = df$Ligand,
  `EZH2 (Kcal/mol)` = df$EZH2,
  `Albumin (Kcal/mol)` = df$Albumin,
  `AGP (Kcal/mol)` = df$AGP,
  `(EZH2-Albumin)` = df$`(EZH2-Albumin)`,
  `(EZH2-AGP)` = df$`(EZH2-AGP)`,
  check.names = FALSE
)
tbl <- tableGrob(
  table_df,
  rows = NULL,
  theme = ttheme_minimal(
    core = list(
      fg_params = list(fontsize = 12),
      bg_params = list(fill = rep("white", nrow(table_df)), col = "gray85")
    ),
    colhead = list(
      fg_params = list(fontsize = 12, fontface = "bold"),
      bg_params = list(fill = "#d9ead3", col = "gray85")
    )
  )
)
out_dir <- "C:/Users/melam/OneDrive/Documents/Nirmal/2025-26/VirtualScreening/Graphs"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

heat_file <- file.path(out_dir, "secondary_validation_heatmap.png")
table_file <- file.path(out_dir, "secondary_validation_table.png")
combo_file <- file.path(out_dir, "secondary_validation_heatmap_and_table.png")
ggsave(
  filename = heat_file,
  plot = p_heat,
  width = 11,
  height = 7,
  dpi = 600,
  bg = "white"
)
png(table_file, width = 1800, height = 700, res = 200, bg = "white")
grid.newpage()
grid.draw(tbl)
dev.off()
png(combo_file, width = 1800, height = 1400, res = 200, bg = "white")
grid.arrange(
  p_heat,
  tbl,
  ncol = 1,
  heights = c(2.2, 1.3)
)
dev.off()
cat("Saved files:\n")
cat(heat_file, "\n")
cat(table_file, "\n")
cat(combo_file, "\n")
print(p_heat)
