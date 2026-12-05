dir.create("analysis", showWarnings = FALSE)
dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)

sink("analysis/phase2_log.txt", split = TRUE)

library(igraph)
library(dplyr)

# ------------------------------------------------------------
# Load Objects
# ------------------------------------------------------------

g_top10 <- readRDS("data/processed/graph_top10.rds")

cat("Backbone nodes & edges:",
    vcount(g_top10),
    ecount(g_top10),
    "\n")

if (file.exists("data/processed/nodes_df.rds")) {
  nodes_df <- readRDS("data/processed/nodes_df.rds")
  cat("Loaded nodes_df.rds with rows:",
      nrow(nodes_df),
      "\n")
} else {
  stop("nodes_df.rds not found.")
}

# ------------------------------------------------------------
# Strength Analysis
# ------------------------------------------------------------

E(g_top10)$inv_weight <- 1 / E(g_top10)$weight

strength_top10 <- strength(
  g_top10,
  weights = E(g_top10)$weight
)

cat("\n--- Strength (Top-10 Backbone) ---\n")
print(summary(strength_top10))

top10_ids <- names(
  head(sort(strength_top10, decreasing = TRUE), 10)
)

cat("\n--- Top 10 Backbone Nodes by Strength ---\n")

print(
  nodes_df %>%
    filter(FIPS %in% top10_ids) %>%
    select(
      FIPS,
      State,
      County_Name,
      RUCC_2023
    )
)

# ------------------------------------------------------------
# Betweenness Validation
# ------------------------------------------------------------

cat("\n--- Betweenness Timing (Top-10 Backbone) ---\n")

timing_top10 <- system.time({
  btw_top10 <- betweenness(
    g_top10,
    weights = E(g_top10)$inv_weight
  )
})

print(timing_top10)
print(summary(btw_top10))

cat(
  "Backbone betweenness elapsed (sec):",
  timing_top10["elapsed"],
  "\n"
)

# ------------------------------------------------------------
# Full Graph Community Detection
# ------------------------------------------------------------

if (exists("g_full")) {
  
  cat("\n--- Full Graph Pipeline Checks ---\n")
  
  if (!("inv_weight" %in% edge_attr_names(g_full))) {
    E(g_full)$inv_weight <- 1 / E(g_full)$weight
  }
  
  cat(
    "Has inv_weight on g_full?:",
    "inv_weight" %in% edge_attr_names(g_full),
    "\n"
  )
  
  set.seed(2026)
  
  timing_louvain <- system.time({
    comm_full <- cluster_louvain(
      g_full,
      weights = E(g_full)$weight
    )
  })
  
  print(timing_louvain)
  
  cat(
    "Louvain (seed 2026) - modularity:",
    modularity(comm_full),
    "| communities:",
    length(unique(membership(comm_full))),
    "\n"
  )
  
  set.seed(7)
  
  comm_check <- cluster_louvain(
    g_full,
    weights = E(g_full)$weight
  )
  
  cat(
    "Louvain (seed 7) - modularity:",
    modularity(comm_check),
    "| communities:",
    length(unique(membership(comm_check))),
    "\n"
  )
  
} else {
  
  cat("\n--- Full Graph Pipeline Checks ---\n")
  
  cat(
    "Skipped: g_full not loaded. Run Build_graphs.R first.\n"
  )
}

# ------------------------------------------------------------
# Notes
# ------------------------------------------------------------

cat("\n--- Full-Graph Betweenness Note ---\n")

cat(
  "NOTE (from prior manual run): full-graph exact betweenness was interrupted after an extended run.\n"
)

sink()