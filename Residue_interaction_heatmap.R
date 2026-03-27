install.packages(c("ggplot2", "reshape2"))
library(ggplot2)
library(reshape2)
compounds <- c("400", "C1", "C2", "C3", "C4", "C5", "F1", "F2", "F4", "F5")
residues  <- c("GLN507", "MET701", "TYR111", "ARG685", "SER712", "TRP113")
interaction_matrix <- matrix(c(
  # GLN507 MET701 TYR111 ARG685 SER712 TRP113
     1,     1,     0,     0,     0,     0,   # 400
     0,     0,     1,     0,     0,     0,   # C1
     0,     0,     1,     1,     0,     0,   # C2
     0,     0,     0,     1,     0,     0,   # C3
     0,     0,     0,     0,     1,     0,   # C4
     0,     0,     1,     1,     0,     0,   # C5
     0,     0,     1,     1,     0,     0,   # F1
     0,     0,     1,     1,     0,     0,   # F2
     0,     0,     1,     1,     0,     0,   # F4
     0,     0,     1,     1,     1,     1    # F5
), 
nrow = length(compounds), 
byrow = TRUE)
rownames(interaction_matrix) <- compounds
colnames(interaction_matrix) <- residues
heatmap_df <- melt(interaction_matrix)
colnames(heatmap_df) <- c("Compound", "Residue", "Interaction")
heatmap_df$Compound <- factor(heatmap_df$Compound, levels = compounds)
heatmap_df$Residue  <- factor(heatmap_df$Residue, levels = residues)
p <- ggplot(heatmap_df, aes(x = Residue, y = Compound, fill = Interaction)) +
  geom_tile(color = NA) +
  scale_fill_viridis_c(
    option = "viridis",
    limits = c(0, 1),
    breaks = seq(0, 1, by = 0.2),
    name = "Interaction Presence"
  ) +
  scale_y_discrete(limits = rev(compounds)) +   # puts "400" at top like your figure
  labs(
    title = "Residue Interaction Heatmap",
    x = NULL,
    y = NULL
  ) +
  theme_minimal(base_size = 16) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "plain", size = 20),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 14),
    axis.text.y = element_text(size = 14),
    panel.grid = element_blank(),
    axis.ticks = element_line(color = "black"),
    legend.title = element_text(size = 15),
    legend.text = element_text(size = 12)
  )

print(p)

output_file <- "C:\Users\melam\OneDrive\Documents\Nirmal\2025-26\VirtualScreening/residue_interaction_heatmap.png"

ggsave(
  filename = output_file,
  plot = p,
  width = 8,
  height = 9,
  dpi = 300,
  bg = "white"
)

cat("Saved to:", output_file, "\n")