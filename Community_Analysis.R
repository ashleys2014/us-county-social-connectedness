library(igraph)
library(dplyr)
library(tidyr)

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
nodes_df <- readRDS("data/processed/nodes_df.rds")

# Ensure g_full is available before running Louvain
if (!exists("g_full")) {
  stop("g_full not found in environment. Load or build g_full before running Phase 3.")
}

# Primary Louvain community detection (seed 2026, raw SCI weights)
if (!exists("comm_2026")) {
  set.seed(2026)
  comm_2026 <- cluster_louvain(g_full, weights = E(g_full)$weight)
} else {
  cat("Reusing comm_2026 from memory.\n")
}

# ------------------------------------------------------------
# 1. Community Assignments Table
# ------------------------------------------------------------
comm_map <- tibble(
  FIPS = as.character(V(g_full)$name),
  community_2026 = as.integer(membership(comm_2026))
)

counties_comm <- nodes_df %>%
  mutate(FIPS = as.character(FIPS)) %>%
  left_join(comm_map, by = "FIPS")

cat("Missing community assignments:", sum(is.na(counties_comm$community_2026)), "\n")

# ------------------------------------------------------------
# 2. Community Size Distribution
# ------------------------------------------------------------
comm_sizes <- counties_comm %>%
  count(community_2026, name = "n_counties") %>%
  mutate(pct_counties = round(100 * n_counties / sum(n_counties), 2)) %>%
  arrange(desc(n_counties))

cat("\n--- Community Size Rankings (Seed 2026) ---\n")
print(comm_sizes, n = Inf)

# ------------------------------------------------------------
# 3. Community Structure Evaluation (Modularity & Seed Stability)
# ------------------------------------------------------------
if (!exists("comm_7")) {
  set.seed(7)
  comm_7 <- cluster_louvain(g_full, weights = E(g_full)$weight)
}

cat("\n--- Louvain Structure & Stability ---\n")
cat("Seed 2026 | Communities:", length(unique(membership(comm_2026))),
    "| Modularity:", round(modularity(comm_2026), 6), "\n")
cat("Seed 7    | Communities:", length(unique(membership(comm_7))),
    "| Modularity:", round(modularity(comm_7), 6), "\n")
cat("NMI (seed 2026 vs seed 7):", round(compare(comm_2026, comm_7, method = "nmi"), 6), "\n")

# ------------------------------------------------------------
# 4. Communities vs. RUCC Categories
# ------------------------------------------------------------
metro_by_comm <- counties_comm %>%
  mutate(metro = RUCC_2023 <= 3) %>%
  group_by(community_2026) %>%
  summarise(
    counties = n(),
    pct_metro = round(100 * mean(metro), 1),
    .groups = "drop"
  ) %>%
  arrange(desc(counties))

cat("\n--- Metro Share by Community ---\n")
print(metro_by_comm, n = Inf)

comm_rucc_counts <- counties_comm %>%
  count(community_2026, RUCC_2023) %>%
  pivot_wider(
    names_from = RUCC_2023,
    values_from = n,
    names_prefix = "RUCC_",
    values_fill = 0
  ) %>%
  left_join(comm_sizes %>% select(community_2026, n_counties), by = "community_2026") %>%
  arrange(desc(n_counties)) %>%
  select(community_2026, n_counties, starts_with("RUCC_"))

cat("\n--- Community x RUCC Counts ---\n")
print(comm_rucc_counts, n = Inf, width = Inf)

comm_rucc_pct <- counties_comm %>%
  count(community_2026, RUCC_2023) %>%
  group_by(community_2026) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  select(-n) %>%
  pivot_wider(
    names_from = RUCC_2023,
    values_from = pct,
    names_prefix = "pct_R",
    values_fill = 0
  )

comm_rucc_summary <- counties_comm %>%
  group_by(community_2026) %>%
  summarise(
    n_counties = n(),
    pct_metro = round(100 * mean(RUCC_2023 <= 3), 1),
    pct_rural_8_9 = round(100 * mean(RUCC_2023 >= 8), 1),
    mean_rucc = round(mean(RUCC_2023), 2),
    median_rucc = median(RUCC_2023),
    .groups = "drop"
  ) %>%
  left_join(comm_rucc_pct, by = "community_2026") %>%
  arrange(desc(n_counties))

cat("\n--- Community x RUCC Row Percentages & Urbanization Summary ---\n")
print(comm_rucc_summary, n = Inf, width = Inf)

# Focus check: Community 8 vs. overall dataset
comm8_rucc <- counties_comm %>%
  filter(community_2026 == 8) %>%
  count(RUCC_2023, name = "comm8_n") %>%
  mutate(comm8_pct = round(100 * comm8_n / sum(comm8_n), 1))

overall_rucc <- counties_comm %>%
  count(RUCC_2023, name = "total_n") %>%
  mutate(total_pct = round(100 * total_n / sum(total_n), 1))

comm8_comparison <- overall_rucc %>%
  left_join(comm8_rucc, by = "RUCC_2023") %>%
  mutate(
    comm8_n = tidyr::replace_na(comm8_n, 0L),
    comm8_pct = tidyr::replace_na(comm8_pct, 0)
  )

cat("\n--- Community 8 RUCC Breakdown vs. Overall Dataset ---\n")
print(comm8_comparison, n = Inf)

# ------------------------------------------------------------
# 5. Geographic Investigation (State Composition per Community)
# ------------------------------------------------------------
comm_geo_summary <- counties_comm %>%
  group_by(community_2026) %>%
  summarise(
    n_counties = n(),
    n_states = n_distinct(State),
    top_states = {
      st_counts <- sort(table(State), decreasing = TRUE)
      top_k <- head(st_counts, 5)
      paste0(names(top_k), " (", as.integer(top_k), ")", collapse = ", ")
    },
    top_state_share = round(100 * max(table(State)) / n(), 1),
    .groups = "drop"
  ) %>%
  arrange(desc(n_counties))

cat("\n--- Community Geographic / State Breakdown ---\n")
print(comm_geo_summary, n = Inf, width = Inf)

# Optional: Save community assignment table for later phases
saveRDS(counties_comm, "data/processed/counties_comm.rds")