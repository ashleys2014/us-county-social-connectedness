dir.create("analysis", showWarnings = FALSE)
sink("analysis/graph_build_log.txt")

library(igraph)
library(tidygraph)
library(dplyr)

# Build matched node table (3,204 counties/county equivalents)
sci_ids <- unique(c(sci$user_region, sci$friend_region))

nodes_df <- rucc %>%
  filter(FIPS %in% sci_ids) %>%
  select(FIPS, State, County_Name, RUCC_2023, Description) %>%
  distinct(FIPS, .keep_all = TRUE)

# Quick sanity check before building graphs
nrow(nodes_df) 
# 1. Build Top-10 Union backbone graph
g_top10 <- graph_from_data_frame(
  d = filtered_edges,
  directed = FALSE,
  vertices = nodes_df
)

tg_top10 <- as_tbl_graph(g_top10)
saveRDS(g_top10, "data/processed/graph_top10.rds")
saveRDS(nodes_df, "data/processed/nodes_df.rds")

# 2. Inspect Top-10 Union structure
cat("\n--- Top-10 Union Graph Checks ---\n")
cat("Nodes:", vcount(g_top10), "\n")
cat("Edges:", ecount(g_top10), "\n")
cat("Connected?:", is_connected(g_top10), "\n")
cat("Number of components:", count_components(g_top10), "\n")
cat("Largest component size:", max(components(g_top10)$csize), "\n")
cat("Density:", round(edge_density(g_top10), 6), "\n")

# 3. Build & inspect Full Weighted graph (feasibility/memory check)
t0 <- Sys.time()
g_full <- graph_from_data_frame(
  d = edges,
  directed = FALSE,
  vertices = nodes_df
)
saveRDS(g_full, "data/processed/graph_full.rds")
build_time <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2)

cat("\n--- Full Graph Checks ---\n")
cat("Build time (sec):", build_time, "\n")
cat("Object size (MB):", round(as.numeric(object.size(g_full)) / 1024^2, 2), "\n")
cat("Nodes:", vcount(g_full), "\n")
cat("Edges:", ecount(g_full), "\n")
cat("Connected?:", is_connected(g_full), "\n")
cat("Number of components:", count_components(g_full), "\n")
cat("Density:", round(edge_density(g_full), 6), "\n")

sum(degree(g_top10) == 0) # verify isolated nodes
head(V(g_top10)$name)
all(c(filtered_edges$from, filtered_edges$to) %in% V(g_top10)$name) # confirm names match edge endpoints

sink()