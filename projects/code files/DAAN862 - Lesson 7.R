# ============================================================
# FARC TFMC Network Analysis — Lesson 7
# ============================================================
# Combines Communication + Superior-Subordinate ties,
# finds the main component, computes normalized outdegree
# centrality, and plots the network.
# ============================================================

# ---- Packages -----------------------------------------------
library(igraph)
library(readxl)

# ---- Load Data ----------------------------------------------
# Set path to your Excel file
xlsx_path <- file.choose()
#xlsx_path <- "846_Lesson_7_FARC_TFMC_Network__5_.xlsx"

read_matrix <- function(path, sheet) {
  df  <- read_excel(path, sheet = sheet)
  mat <- as.matrix(df[, -1])
  mat[is.na(mat)] <- 0
  storage.mode(mat) <- "integer"
  list(nodes = as.integer(df[[1]]), mat = mat)
}

comm <- read_matrix(xlsx_path, "3 COMMUNICATION")
sup  <- read_matrix(xlsx_path, "12 SUPERIOR-SUBORDINATE")

# ---- Build Influence Network --------------------------------
# Union of both matrices (communication + superior-subordinate)
influence <- pmin(comm$mat + sup$mat, 1)

# Convert to edge list
idx   <- which(influence > 0, arr.ind = TRUE)
edges <- data.frame(
  from = comm$nodes[idx[, 1]],
  to   = comm$nodes[idx[, 2]]
)

g <- graph_from_data_frame(edges, directed = TRUE)

cat("Full network:", vcount(g), "actors,", ecount(g), "edges\n")

# ---- Main Component -----------------------------------------
comp       <- components(g, mode = "weak")
main_nodes <- V(g)$name[comp$membership == which.max(comp$csize)]
g_main     <- induced_subgraph(g, main_nodes)

cat("Main component:", vcount(g_main), "actors,", ecount(g_main), "edges\n")
cat("Number of components:", comp$no, "\n")
cat("Component sizes:", paste(sort(comp$csize, decreasing = TRUE), collapse = ", "), "\n")

# ---- Normalized Outdegree Centrality ------------------------
n      <- vcount(g_main)
outdeg <- degree(g_main, mode = "out")
norm   <- outdeg / (n - 1)

results <- data.frame(
  Actor          = as.integer(V(g_main)$name),
  Outdegree      = outdeg,
  Norm_Outdegree = round(norm, 4)
)
results <- results[order(-results$Norm_Outdegree), ]

cat("\nNormalized Outdegree Centrality (main component):\n")
print(results, row.names = FALSE)

# ---- Plot ---------------------------------------------------
node_size  <- 3 + norm * 120
node_color <- ifelse(norm >= 0.20, "#E63946",
                     ifelse(norm >= 0.12, "#F4A261",
                            ifelse(norm >= 0.08, "#E9C46A",
                                   ifelse(norm >  0,    "#57CC99",
                                          "#6C757D"))))

labels <- ifelse(norm > 0, V(g_main)$name, "")

set.seed(42)
layout <- layout_with_fr(g_main)

png("FARC_TFMC_Influence_Network.png", width = 1400, height = 1000, res = 120)

par(bg = "#0d0d1a", mar = c(2, 1, 3, 1))

plot(
  g_main,
  layout             = layout,
  vertex.size        = node_size,
  vertex.color       = node_color,
  vertex.label       = labels,
  vertex.label.color = "white",
  vertex.label.cex   = 0.7,
  vertex.frame.color = "#FFFFFF44",
  edge.color         = "#AAAAAA88",
  edge.arrow.size    = 0.4,
  edge.width         = 0.8,
  main               = ""
)

title(
  main     = "FARC TFMC Influence Network — Main Component",
  sub      = "Node size = Normalized Outdegree Centrality  |  Highest: Node 41 (C = 0.238)",
  col.main = "white", col.sub = "#AAAAAA", cex.main = 1.2, cex.sub = 0.85
)

legend(
  "bottomleft",
  legend   = c("Highest (>=0.20)", "High (0.12-0.19)", "Moderate (0.08-0.11)",
               "Low (>0)", "Zero"),
  col      = c("#E63946", "#F4A261", "#E9C46A", "#57CC99", "#6C757D"),
  pch      = 19, pt.cex = 1.4, cex = 0.8,
  text.col = "white", bg = "#1a1a2e", box.col = "#444444"
)

dev.off()
cat("\nPlot saved to: FARC_TFMC_Influence_Network.png\n")