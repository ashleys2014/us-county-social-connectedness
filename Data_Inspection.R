
# -------------------------------------------------------------------
# 1. Setup and data loading
# -------------------------------------------------------------------

library(data.table)
library(tidyverse)

# Load the U.S. county-level Social Connectedness Index.
# Keep geographic identifiers as character values to preserve FIPS codes.
sci <- fread(
  "data/us_counties.csv",
  colClasses = list(
    character = c(
      "user_country",
      "friend_country",
      "user_region",
      "friend_region"
    ),
    numeric = "scaled_sci"
  )
)

# Load the USDA 2023 Rural-Urban Continuum Codes.
rucc_raw <- read_csv(
  "data/Ruralurbancontinuumcodes2023.csv",
  col_types = cols(
    FIPS = col_character(),
    State = col_character(),
    County_Name = col_character(),
    Attribute = col_character(),
    Value = col_character()
  )
)

# Reshape RUCC data to one row per county.
rucc <- rucc_raw %>%
  pivot_wider(
    names_from = Attribute,
    values_from = Value
  ) %>%
  mutate(
    Population_2020 = as.numeric(Population_2020),
    RUCC_2023 = as.integer(RUCC_2023)
  )


# -------------------------------------------------------------------
# 2. Initial dataset inspection
# -------------------------------------------------------------------

cat("\n--- SCI dataset overview ---\n")
cat("Rows:", nrow(sci), "\n")
cat("Columns:", ncol(sci), "\n")
cat(
  "Unique county identifiers:",
  uniqueN(c(sci$user_region, sci$friend_region)),
  "\n"
)

print(names(sci))
print(head(sci))
print(summary(sci$scaled_sci))

cat("\n--- RUCC dataset overview ---\n")
cat("County/county-equivalent records:", nrow(rucc), "\n")
cat("RUCC categories represented:\n")
print(sort(unique(na.omit(rucc$RUCC_2023))))


# -------------------------------------------------------------------
# 3. Validate SCI network structure
# -------------------------------------------------------------------

# Count unique counties and self-loops.
n_counties <- uniqueN(c(sci$user_region, sci$friend_region))
n_self_loops <- sum(sci$user_region == sci$friend_region)

# Each non-self pair should appear twice in the directed source file:
# once in each direction. This gives the expected undirected edge count.
n_undirected_edges_expected <- (nrow(sci) - n_self_loops) / 2

cat("\n--- SCI network structure ---\n")
cat("Unique counties:", n_counties, "\n")
cat("Self-loops:", n_self_loops, "\n")
cat("Expected unique undirected edges:", n_undirected_edges_expected, "\n")

# Verify that every non-self county pair has exactly two records
# and that the reciprocal SCI values match.
# This full-data validation can take a couple of minutes.
sci_pairs <- sci[user_region != friend_region]

sci_pairs[, `:=`(
  from = pmin(user_region, friend_region),
  to = pmax(user_region, friend_region)
)]

pair_counts <- sci_pairs[, .N, by = .(from, to)]

reciprocal_check <- sci_pairs[
  ,
  .(n_values = uniqueN(scaled_sci)),
  by = .(from, to)
]

cat("\n--- Reciprocal-pair validation ---\n")
cat("Pairs with exactly 2 records:", sum(pair_counts$N == 2), "\n")
cat("Pairs with unexpected record counts:", sum(pair_counts$N != 2), "\n")
cat("Pairs with matching SCI values:", sum(reciprocal_check$n_values == 1), "\n")
cat("Pairs with mismatched SCI values:", sum(reciprocal_check$n_values > 1), "\n")

# Calculate the number of possible undirected pairs and network density.
n_possible_edges <- n_counties * (n_counties - 1) / 2

cat("\n--- Network completeness check ---\n")
cat("Possible undirected pairs:", n_possible_edges, "\n")
cat("Observed unique undirected pairs (expected):", n_undirected_edges_expected, "\n")
cat(
  "Network density:",
  round(n_undirected_edges_expected / n_possible_edges, 6),
  "\n"
)


# -------------------------------------------------------------------
# 4. Match SCI counties to USDA RUCC classifications
# -------------------------------------------------------------------

# Extract the unique county FIPS identifiers from SCI.
sci_ids <- unique(c(sci$user_region, sci$friend_region))

# Extract county FIPS identifiers from RUCC.
rucc_ids <- rucc$FIPS

# Count SCI counties that have a corresponding RUCC record.
matched_counties <- sum(sci_ids %in% rucc_ids)

# Identify RUCC records that do not appear in SCI.
unmatched_rucc_ids <- setdiff(rucc_ids, sci_ids)

cat("\n--- SCI and RUCC matching ---\n")
cat("SCI counties:", length(sci_ids), "\n")
cat("RUCC records:", nrow(rucc), "\n")
cat("SCI counties with a RUCC match:", matched_counties, "\n")
cat("RUCC records not represented in SCI:", length(unmatched_rucc_ids), "\n")

# Display the unmatched RUCC records for inspection.
unmatched_rucc <- rucc %>%
  filter(FIPS %in% unmatched_rucc_ids) %>%
  select(FIPS, State, County_Name, RUCC_2023, Description)

cat("\n--- Unmatched RUCC records ---\n")
print(unmatched_rucc, n = Inf)

# Summarize unmatched records by state or area.
cat("\n--- Unmatched records by state/area ---\n")
unmatched_by_state <- unmatched_rucc %>%
  count(State, sort = TRUE)

print(unmatched_by_state, n = Inf)


# -------------------------------------------------------------------
# 5. Construct the undirected SCI edge list
# -------------------------------------------------------------------

# Remove self-loops and collapse reciprocal records into one row
# per undirected county pair. Reciprocal values were checked above.
edges <- sci[user_region != friend_region,
             .(
               weight = scaled_sci[1]
             ),
             by = .(
               from = pmin(user_region, friend_region),
               to = pmax(user_region, friend_region)
             )
]

cat("\n--- Undirected edge list ---\n")
cat("Unique undirected edges:", nrow(edges), "\n")
cat("Total SCI edge weight:", sum(edges$weight), "\n")


# -------------------------------------------------------------------
# 6. Create the top-10 union visualization network
# -------------------------------------------------------------------

# Represent each undirected edge from both endpoints so each county
# can rank its own connections.
endpoint_edges <- rbindlist(list(
  edges[, .(node = from, neighbor = to, weight)],
  edges[, .(node = to, neighbor = from, weight)]
))

# Retain each county's 10 strongest connections.
# Ties are resolved by neighboring FIPS code in ascending order.
top10 <- endpoint_edges[
  ,
  head(.SD[order(-weight, neighbor)], 10),
  by = node
]

# Apply the union rule: retain an undirected edge if either endpoint
# selected the other among its ten strongest connections.
top10_pairs <- unique(top10[
  ,
  .(
    from = pmin(node, neighbor),
    to = pmax(node, neighbor)
  )
])

# Join selected pairs back to the original edge list to preserve SCI weights.
filtered_edges <- merge(
  top10_pairs,
  edges,
  by = c("from", "to")
)

# Summarize the filtered visualization network.
filtered_nodes <- unique(c(filtered_edges$from, filtered_edges$to))

n_filtered_nodes <- length(filtered_nodes)
n_filtered_edges <- nrow(filtered_edges)

edge_retention_pct <- n_filtered_edges / nrow(edges) * 100
weight_retention_pct <- sum(filtered_edges$weight) / sum(edges$weight) * 100
average_degree <- 2 * n_filtered_edges / n_filtered_nodes

cat("\n--- Top-10 union filter results ---\n")
cat("Original nodes:", n_counties, "\n")
cat("Original edges:", nrow(edges), "\n")
cat("Filtered nodes:", n_filtered_nodes, "\n")
cat("Filtered edges:", n_filtered_edges, "\n")
cat("Percentage of edges retained:", round(edge_retention_pct, 2), "%\n")
cat(
  "Percentage of total SCI edge weight retained:",
  round(weight_retention_pct, 2),
  "%\n"
)
cat("Average degree in filtered network:", round(average_degree, 2), "\n")
