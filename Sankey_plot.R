install.packages("networkD3")
install.packages("htmlwidgets")
library(networkD3)
library(htmlwidgets)
nodes <- data.frame(
  name = c(
    # ZINC20 bins
    "0-500", "501-1000", "1001-1500", "1501-2000",
    "2001-2500", "2501-3000", "3001-4000", "4501-5229",
    
    # Top 5 lead ligands
    "179", "275", "295", "332", "400",
    
    # Selected lead
    "Selected Lead (400)",
    
    # Chemical-altered C-series
    "C1", "C2", "C3", "C4", "C5",
    
    # Fragment-based F-series
    "F1", "F2", "F3", "F4", "F5",
    
    # Final candidates
    "Final C1", "Final F2", "Final F4"
  ),
group = c(
    rep("zinc", 8),
    rep("top5", 5),
    "selected",
    rep("cseries", 5),
    rep("fseries", 5),
    rep("final", 3)
  ),
  stringsAsFactors = FALSE
)
links <- data.frame(
  source = c(

    0,0,0,0,0,
    1,1,1,1,1,
    2,2,2,2,2,
    3,3,3,3,3,
    4,4,4,4,4,
    5,5,5,5,5,
    6,6,6,6,6,
    7,7,7,7,7,
    8,9,10,11,12,
    13,13,13,13,13,
13,13,13,13,13,
14,15,16,17,18,
19,20,21,22,23
),
  target = c(
8,9,10,11,12,
    8,9,10,11,12,
    8,9,10,11,12,
    8,9,10,11,12,
    8,9,10,11,12,
    8,9,10,11,12,
    8,9,10,11,12,
    8,9,10,11,12,
13,13,13,13,13,
14,15,16,17,18,
 19,20,21,22,23,
24,25,26,24,26,
 24,25,25,26,26
  ),
 value = c(
 rep(1, 40),
 2,2,2,2,3,
 1,1,1,1,1,
1,1,1,1,1,
1,1,1,1,1,
 1,1,1,1,1
  ),
  group = c(
    rep("blueflow", 40),
    rep("grayflow", 5),
    rep("orangeflow", 5),
    rep("greenflow", 5),
    rep("purpleflow", 10)
  ),
  stringsAsFactors = FALSE
)
my_color <- '
d3.scaleOrdinal()
  .domain(["zinc", "top5", "selected", "cseries", "fseries", "final",
           "blueflow", "grayflow", "orangeflow", "greenflow", "purpleflow"])
  .range(["#2F80ED", "#1F1F1F", "#1F1F1F", "#C97A00", "#20BF6B", "#5F27CD",
          "#9CC7FF", "#A0A0A0", "#D48806", "#2FBF71", "#B08CFF"])
'
p <- sankeyNetwork(
  Links = links,
  Nodes = nodes,
  Source = "source",
  Target = "target",
  Value = "value",
  NodeID = "name",
  NodeGroup = "group",
  LinkGroup = "group",
  colourScale = my_color,
  fontSize = 18,
  nodeWidth = 30,
  nodePadding = 18,
  sinksRight = TRUE
)
p
out_dir <- "C:/Users/melam/OneDrive/Documents/Nirmal/2025-26/VirtualScreening/Graphs"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_file <- file.path(out_dir, "sankey_lead_optimization.html")

saveWidget(
  widget = p,
  file = out_file,
  selfcontained = FALSE
)
cat("Saved to:\n", out_file, "\n")
cat("File exists:", file.exists(out_file), "\n")
browseURL(out_file)