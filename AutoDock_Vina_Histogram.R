install.packages(c("readtext", "stringr", "dplyr", "ggplot2", "cowplot"))
library(readtext)
library(stringr)
library(dplyr)
library(ggplot2)
library(cowplot)
file_path <- "C:/Users/melam/OneDrive/Documents/Nirmal/2025-26/VirtualScreening/vautodock vina results for 5229 small molecues.docx"
doc <- readtext(file_path)
txt <- doc$text
lines <- unlist(strsplit(txt, "\n"))
score_lines <- lines[str_detect(lines, "^\\s*-?\\d+\\.\\d+\\s*:")]

scores_df <- data.frame(
  raw_line = score_lines,
  score = as.numeric(str_extract(score_lines, "-?\\d+\\.\\d+")),
  file_name = str_trim(str_replace(score_lines, "^\\s*-?\\d+\\.\\d+\\s*:\\s*", "")),
  stringsAsFactors = FALSE
)
scores_df <- scores_df %>%
  mutate(model_id = str_extract(file_name, "(?<=MODEL)\\d+")) %>%
  mutate(model_id = as.integer(model_id))
scores_df <- scores_df %>%
  filter(!is.na(model_id)) %>%
  group_by(model_id) %>%
  slice_min(order_by = score, n = 1, with_ties = FALSE) %>%
  ungroup()
true_n <- 5229
lead_ids <- c(275, 179, 295, 332, 400)

lead_df <- scores_df %>%
  filter(model_id %in% lead_ids) %>%
  arrange(score)

print(lead_df)
lead_text <- paste0(
  "Selected leads (best pose)\n",
  paste0(
    lead_df$model_id, ": ",
    sprintf("%.1f", lead_df$score),
    " kcal/mol",
    collapse = "\n"
  )
)
main_plot <- ggplot(scores_df, aes(x = score)) +
  geom_histogram(
    binwidth = 0.25,
    fill = "#1FA6BF",
    color = "white",
    alpha = 0.95
  ) +
  geom_vline(
    data = lead_df,
    aes(xintercept = score),
    linetype = "dashed",
    color = "gray30",
    linewidth = 0.8
  ) +
  annotate(
    "text",
    x = -8.9,
    y = 780,
    hjust = 0,
    size = 7,
    fontface = "bold",
    label = paste0("AutoDock Vina - Best Affinity Distribution (N = ", true_n, ")")
  ) +
  annotate(
    "text",
    x = -8.9,
    y = 735,
    hjust = 0,
    size = 4.8,
    label = paste0("n = ", format(true_n, big.mark = ","), " ligands screened")
  ) +
  annotate(
    "label",
    x = -0.15,
    y = 760,
    hjust = 1,
    vjust = 1,
    size = 3.8,
    label = lead_text,
    fill = "white",
    color = "black",
    linewidth = 0.4
  ) +
  scale_x_continuous(
    limits = c(-9.2, 0.4),
    breaks = seq(-8, 0, by = 2)
  ) +
  scale_y_continuous(
    limits = c(0, 800),
    expand = c(0, 0)
  ) +
  labs(
    x = "Best docking affinity (kcal/mol)",
    y = "Number of ligands"
  ) +
  theme_bw(base_size = 18) +
  theme(
    panel.grid.major = element_line(color = "gray88"),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1),
    plot.title = element_blank()
  )
zoom_xmin <- -9.15
zoom_xmax <- -8.35

lead_df_inset <- lead_df %>%
  arrange(score) %>%
  mutate(
    y_line_top = c(3.2, 3.4, 3.6, 3.85, 4.0),
    label_x = c(-8.85, -8.72, -8.71, -8.59, -8.50),
    label_y = c(3.3, 3.45, 3.65, 3.9, 4.05)
  )

inset_plot <- ggplot(scores_df, aes(x = score)) +
  geom_histogram(
    binwidth = 0.25,
    fill = "#1FA6BF",
    color = "white",
    alpha = 0.95
  ) +
  geom_vline(
    data = lead_df_inset,
    aes(xintercept = score),
    linetype = "dashed",
    color = "gray20",
    linewidth = 0.8
  ) +
  geom_segment(
    data = lead_df_inset,
    aes(
      x = label_x, y = label_y,
      xend = score, yend = y_line_top
    ),
    linewidth = 0.4,
    color = "gray20"
  ) +
  geom_text(
    data = lead_df_inset,
    aes(x = label_x, y = label_y, label = model_id),
    size = 3.5,
    fontface = "bold"
  ) +
  coord_cartesian(xlim = c(zoom_xmin, zoom_xmax), ylim = c(0, 4.1), expand = FALSE) +
  labs(title = "Zoom: selected region") +
  theme_bw(base_size = 10) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 10),
    panel.grid.major = element_line(color = "gray88"),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 1)
  )

final_plot <- ggdraw() +
  draw_plot(main_plot, 0, 0, 1, 1) +
  draw_plot(inset_plot, x = 0.10, y = 0.43, width = 0.36, height = 0.36)

print(final_plot)
ggsave(
  "C:/Users/melam/OneDrive/Documents/Nirmal/2025-26/VirtualScreening/EZH2_affinity_distribution_inset.png",
  final_plot,
  width = 13,
  height = 8,
  dpi = 300
)
