library(igraph)
library(dplyr)
library(tibble)

# Ensure required graph and community objects are loaded
if (!exists("g_top10")) {
  g_top10 <- readRDS("data/processed/graph_top10.rds")
}
if (!exists("counties_comm")) {
  counties_comm <- readRDS("data/processed/counties_comm.rds")
}
if (!exists("strength_top10")) {
  strength_top10 <- strength(g_top10, weights = E(g_top10)$weight)
}
if (!("inv_weight" %in% edge_attr_names(g_top10))) {
  E(g_top10)$inv_weight <- 1 / E(g_top10)$weight
}

# ------------------------------------------------------------------------------
# 1. Alignment Check & Centrality Calculations
# ------------------------------------------------------------------------------
cat("Alignment identical (V(g_top10)$name vs names(strength_top10)):",
    identical(V(g_top10)$name, names(strength_top10)), "\n")

# Full-graph strength (primary) vs. backbone weighted betweenness (1/weight)
strength_full <- strength(g_full, weights = E(g_full)$weight)
btw_top10     <- betweenness(g_top10, weights = E(g_top10)$inv_weight)

metrics <- tibble(
  FIPS                 = as.character(V(g_top10)$name),
  strength_full        = as.numeric(strength_full[V(g_top10)$name]),
  strength_backbone    = as.numeric(strength_top10[V(g_top10)$name]),
  betweenness_backbone = as.numeric(btw_top10)
) %>%
  left_join(
    counties_comm %>%
      mutate(FIPS = as.character(FIPS)) %>%
      select(FIPS, State, County_Name, RUCC_2023, community_2026),
    by = "FIPS"
  )

# Add ranks across all three centrality measures
metrics_ranked <- metrics %>%
  arrange(desc(strength_full)) %>%
  mutate(rank_str_full = row_number()) %>%
  arrange(desc(strength_backbone)) %>%
  mutate(rank_str_bb = row_number()) %>%
  arrange(desc(betweenness_backbone)) %>%
  mutate(rank_btw_bb = row_number())

top_strength <- metrics_ranked %>% arrange(rank_str_full) %>% slice_head(n = 10)
top_betw     <- metrics_ranked %>% arrange(rank_btw_bb) %>% slice_head(n = 10)

# ------------------------------------------------------------------------------
# 2. Strength vs. Weighted Betweenness Comparison
# ------------------------------------------------------------------------------
cat("Spearman (strength_full vs betweenness_backbone):",
    cor(metrics$strength_full, metrics$betweenness_backbone, method = "spearman"), "\n")
cat("Top-10 overlap:", length(intersect(top_strength$FIPS, top_betw$FIPS)), "\n")

cat("\n--- Top 10 Counties by Full-Network Strength ---\n")
print(
  top_strength %>%
    select(rank_str_full, rank_str_bb, rank_btw_bb, FIPS, County_Name, State,
           RUCC_2023, community_2026, strength_full, betweenness_backbone),
  n = 10, width = Inf
)

cat("\n--- Top 10 Bridge Counties by Weighted Betweenness (Backbone) ---\n")
print(
  top_betw %>%
    select(rank_btw_bb, rank_str_full, rank_str_bb, FIPS, County_Name, State,
           RUCC_2023, community_2026, betweenness_backbone, strength_full),
  n = 10, width = Inf
)

# ------------------------------------------------------------------------------
# 3. RUCC, State & Community Profiles (Top 10 & Top 25 Bridge Counties)
# ------------------------------------------------------------------------------
cat("\n--- Top 10 Strength (Full Network) RUCC ---\n")
print(top_strength %>% count(RUCC_2023, sort = TRUE))

cat("\n--- Top 10 Betweenness (Backbone) RUCC ---\n")
print(top_betw %>% count(RUCC_2023, sort = TRUE))

cat("\n--- State & Community Counts: Top 10 Bridge Counties ---\n")
print(top_betw %>% count(State, sort = TRUE))
print(top_betw %>% count(community_2026, sort = TRUE))

cat("\n--- Broader Check: Top 25 Bridge Counties RUCC, State & Community ---\n")
top25_btw <- metrics_ranked %>% arrange(rank_btw_bb) %>% slice_head(n = 25)
print(top25_btw %>% count(RUCC_2023, sort = TRUE))
print(top25_btw %>% count(State, sort = TRUE))
print(top25_btw %>% count(community_2026, sort = TRUE))

# ------------------------------------------------------------------------------
# 4. Cross-Community Backbone Edge Check (Top 10 Bridge Counties)
# ------------------------------------------------------------------------------
# Distinguishes direct cross-community backbone neighbors from internal paths
comm_lookup    <- setNames(counties_comm$community_2026, as.character(counties_comm$FIPS))
top10_btw_fips <- top_betw$FIPS

bridge_comm_check <- lapply(top10_btw_fips, function(f) {
  nbrs      <- names(neighbors(g_top10, f))
  nbr_comms <- comm_lookup[nbrs]
  own_comm  <- comm_lookup[f]
  
  tibble(
    FIPS                 = f,
    own_comm             = own_comm,
    backbone_deg         = length(nbrs),
    n_distinct_nbr_comms = n_distinct(nbr_comms),
    n_cross_comm_edges   = sum(nbr_comms != own_comm),
    nbr_comm_list        = paste(sort(unique(nbr_comms)), collapse = ", ")
  )
}) %>%
  bind_rows() %>%
  left_join(top_betw %>% select(FIPS, County_Name, State, rank_btw_bb), by = "FIPS") %>%
  select(rank_btw_bb, County_Name, State, own_comm, backbone_deg,
         n_cross_comm_edges, n_distinct_nbr_comms, nbr_comm_list)

cat("\n--- Cross-Community Backbone Edges of Top 10 Bridge Counties ---\n")
print(bridge_comm_check, n = 10, width = Inf)

# ------------------------------------------------------------------------------
# 5. Save Phase 4 Outputs
# ------------------------------------------------------------------------------
dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)

saveRDS(metrics_ranked, "data/processed/bridge_metrics.rds")
saveRDS(top_strength,   "data/processed/top10_strength.rds")
saveRDS(top_betw,       "data/processed/top10_betweenness.rds")