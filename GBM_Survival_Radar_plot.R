out_file <- "C:/Users/melam/OneDrive/Documents/Nirmal/2025-26/VirtualScreening/Graphs/gbm_survival_radar_final.png"

dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
draw_radar <- function(labels, values, title,
                       max_val = 40,
                       grid_vals = c(10, 20, 30, 40),
                       line_col = "#2b7bbb",
                       fill_col = rgb(43, 123, 187, 80, maxColorValue = 255),
                       bg_col = "#f2f2f2") {
  
  n <- length(labels)
  
  # Angles: start at top, go clockwise
  angles <- seq(pi/2, pi/2 - 2*pi, length.out = n + 1)[1:n]
  
  # Plot region
  plot.new()
  plot.window(xlim = c(-1.35, 1.35), ylim = c(-1.25, 1.35), asp = 1)
  rect(-2, -2, 2, 2, col = bg_col, border = NA)
  for (g in grid_vals) {
    r <- g / max_val
    theta <- seq(0, 2*pi, length.out = 300)
    lines(r * cos(theta), r * sin(theta), col = "gray75", lwd = 1)
  }
for (a in angles) {
    segments(0, 0, cos(a), sin(a), col = "gray75", lwd = 1)
  }
 lab_r <- 1.12
  for (i in seq_along(labels)) {
    x <- lab_r * cos(angles[i])
    y <- lab_r * sin(angles[i])
    text(x, y, labels[i], cex = 1.8, font = 2)
  }
 tick_x <- 0.92
  for (g in grid_vals) {
    text(tick_x, g / max_val, paste0(g, "%"), cex = 1.2, font = 2, pos = 4)
  }
rvals <- values / max_val
  x <- rvals * cos(angles)
  y <- rvals * sin(angles)
  
  polygon(c(x, x[1]), c(y, y[1]), col = fill_col, border = line_col, lwd = 3)
  points(x, y, pch = 16, cex = 1.2, col = line_col)
  for (i in seq_along(values)) {
    xr <- (rvals[i] + 0.10) * cos(angles[i])
    yr <- (rvals[i] + 0.10) * sin(angles[i])
     if (n == 5) {
      if (labels[i] == "1Y")  { xr <- xr + 0.08; yr <- yr + 0.03 }
      if (labels[i] == "2Y")  { xr <- xr - 0.05; yr <- yr + 0.02 }
      if (labels[i] == "3Y")  { xr <- xr - 0.05; yr <- yr - 0.02 }
      if (labels[i] == "4Y")  { xr <- xr + 0.02; yr <- yr - 0.05 }
      if (labels[i] == "5Y")  { xr <- xr + 0.08; yr <- yr + 0.01 }
    }
    
    if (n == 3) {
      if (labels[i] == "20-44") { xr <- xr + 0.08; yr <- yr + 0.02 }
      if (labels[i] == "45-54") { xr <- xr - 0.06; yr <- yr + 0.01 }
      if (labels[i] == "55-64") { xr <- xr + 0.06; yr <- yr - 0.01 }
    }
    
    text(xr, yr, paste0(values[i], "%"), cex = 1.4, font = 2)
  }
title(title, cex.main = 2.6, font.main = 2, line = 1)
}
png(out_file, width = 1800, height = 800, res = 200, bg = "#f2f2f2")

par(mfrow = c(1, 2), mar = c(2, 2, 4, 2), bg = "#f2f2f2")
draw_radar(
  labels = c("1Y", "2Y", "3Y", "4Y", "5Y"),
  values = c(35, 13.7, 8, 5.8, 4.7),
  title = "GBM Survival by Time"
)
draw_radar(
  labels = c("20-44", "45-54", "55-64"),
  values = c(19, 8, 5),
  title = "GBM Survival by Age Group"
)

dev.off()
cat("Saved to:\n", out_file, "\n")
cat("File exists:", file.exists(out_file), "\n")