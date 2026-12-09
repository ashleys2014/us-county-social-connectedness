library(dplyr)
library(ggplot2)
library(sf)
library(tigris)
library(ggrepel)

options(tigris_use_cache = TRUE)

dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 1. Load analytical outputs
# ------------------------------------------------------------------------------

format_fips <- function(x) {
  sprintf("%05d", as.integer(as.character(x)))
}

counties_comm <- readRDS("data/processed/counties_comm.rds") %>%
  mutate(FIPS = format_fips(FIPS)) %>%
  distinct(FIPS, .keep_all = TRUE)

bridge_metrics <- readRDS("data/processed/bridge_metrics.rds") %>%
  mutate(FIPS = format_fips(FIPS)) %>%
  distinct(FIPS, .keep_all = TRUE)

top10_str <- readRDS("data/processed/top10_strength.rds") %>%
  mutate(FIPS = format_fips(FIPS))

top10_btw <- readRDS("data/processed/top10_betweenness.rds") %>%
  mutate(FIPS = format_fips(FIPS))

# ------------------------------------------------------------------------------
# 2. Retrieve county polygons and join community assignments
# ------------------------------------------------------------------------------

us_counties <- tigris::counties(
  cb = TRUE,
  resolution = "20m",
  year = 2022
) %>%
  mutate(FIPS = format_fips(GEOID)) %>%
  tigris::shift_geometry()

map_df <- us_counties %>%
  left_join(
    counties_comm %>% select(FIPS, community_2026),
    by = "FIPS"
  )

# ------------------------------------------------------------------------------
# 3. Community assignment map
#    Louvain communities from the full SCI network
# ------------------------------------------------------------------------------

# Prerequisites created in the community-analysis section/script:
#   map_comm_clean, fill_palette, and comm_2026
# These are retained as project objects; this script does not recreate the
# community solution or its display palette.

p_comm_clean <- ggplot(map_comm_clean) +
  geom_sf(
    aes(fill = comm_display),
    color = "white",
    linewidth = 0.03
  ) +
  scale_fill_manual(
    values = fill_palette,
    na.value = "#BFBFBF"
  ) +
  labs(
    title = "Louvain Community Structure Across U.S. Counties",
    subtitle = paste0(
      "Full SCI network | 3,204 county and county-equivalent nodes | Modularity = ",
      round(igraph::modularity(comm_2026), 3)
    ),
    caption = stringr::str_wrap(
      paste(
        "The 25 grey polygons are U.S. county equivalents absent from the SCI network and therefore have no community assignment;",
        "they span multiple RUCC categories, including Kalawao County, HI (RUCC 3).",
        "The map shows 3,197 of 3,204 SCI nodes with matching polygons; the remaining 7 territorial SCI nodes",
        "(American Samoa: 2; Guam: 1; Northern Mariana Islands: 1; U.S. Virgin Islands: 3) lack matching polygons in the TIGER mapping layer and are not shown."
      ),
      width = 135
    ),
    fill = "Community"
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10),
    plot.caption = element_text(
      size = 8.2,
      hjust = 0,
      lineheight = 1.15,
      margin = ggplot2::margin(t = 8, b = 6)
    ),
    plot.margin = ggplot2::margin(t = 10, r = 14, b = 14, l = 10)
  )

print(p_comm_clean)

ggplot2::ggsave(
  "outputs/figures/Community_Map.png",
  p_comm_clean,
  width = 12,
  height = 8.5,
  dpi = 300
)

# ------------------------------------------------------------------------------
# 4. Bridge county map
#    Top-10 weighted-betweenness counties on the Top-10 Union backbone
# ------------------------------------------------------------------------------

# Three verified counties with direct cross-community backbone connections.
direct_bridge_fips <- c("29087", "31147", "31133") # Holt, MO; Richardson and Pawnee, NE

direct_bridge_check <- bridge_metrics %>%
  filter(FIPS %in% direct_bridge_fips) %>%
  select(FIPS, County_Name, State, community_2026)

print(direct_bridge_check)

# TIGER includes Puerto Rico but does not provide matching polygons for
# American Samoa, Guam, the Northern Mariana Islands, or the U.S. Virgin Islands.
excluded_territories <- c("AS", "GU", "MP", "VI")

us_states <- tigris::states(
  cb = TRUE,
  resolution = "20m",
  year = 2022
) %>%
  filter(!STUSPS %in% excluded_territories)

map_bridge_raw <- us_counties %>%
  filter(!STUSPS %in% excluded_territories) %>%
  left_join(
    bridge_metrics %>% select(FIPS, community_2026),
    by = "FIPS"
  ) %>%
  mutate(
    bridge_role_raw = case_when(
      FIPS %in% direct_bridge_fips ~ "direct_bridge",
      is.na(community_2026) ~ "not_in_sci",
      FIPS %in% top10_btw$FIPS ~ "internal_bridge",
      TRUE ~ "other_sci"
    )
  )

# Calculate legend counts from the mapped data rather than hard-coding them.
bridge_counts <- map_bridge_raw %>%
  count(bridge_role_raw, name = "n")

count_for <- function(role) {
  n <- bridge_counts$n[match(role, bridge_counts$bridge_role_raw)]
  if (length(n) == 0L || is.na(n)) 0L else n
}

n_direct <- count_for("direct_bridge")
n_internal <- count_for("internal_bridge")
n_other <- count_for("other_sci")
n_not_sci <- count_for("not_in_sci")

lbl_direct <- paste0("Direct Cross-Community Bridge (", n_direct, ")")
lbl_internal <- paste0("Internal Community Bridge (", n_internal, ")")
lbl_other <- paste0("Other SCI Node (", format(n_other, big.mark = ","), ")")
lbl_not_sci <- paste0("Not in SCI Network (", n_not_sci, ")")

map_bridge_zoom <- map_bridge_raw %>%
  mutate(
    bridge_role = case_when(
      bridge_role_raw == "direct_bridge" ~ lbl_direct,
      bridge_role_raw == "internal_bridge" ~ lbl_internal,
      bridge_role_raw == "other_sci" ~ lbl_other,
      TRUE ~ lbl_not_sci
    ),
    bridge_role = factor(
      bridge_role,
      levels = c(lbl_direct, lbl_internal, lbl_other, lbl_not_sci)
    )
  ) %>%
  tigris::shift_geometry()

us_states_zoom <- us_states %>%
  tigris::shift_geometry()

# Geographic extent around Missouri, Nebraska, Iowa, and Kansas.
bbox_ll <- sf::st_as_sfc(
  sf::st_bbox(
    c(xmin = -103, xmax = -89, ymin = 36, ymax = 44),
    crs = sf::st_crs(4326)
  )
) %>%
  sf::st_transform(sf::st_crs(map_bridge_zoom))

bbox_xy <- sf::st_bbox(bbox_ll)

direct_labels <- map_bridge_zoom %>%
  filter(FIPS %in% direct_bridge_fips) %>%
  mutate(
    label_txt = paste0(NAME, ", ", STUSPS),
    coords = sf::st_coordinates(sf::st_point_on_surface(geometry)),
    X = coords[, 1],
    Y = coords[, 2]
  )

palette_bridge <- stats::setNames(
  c("#D95F02", "#1B9E77", "#EFEFEF", "#BFBFBF"),
  c(lbl_direct, lbl_internal, lbl_other, lbl_not_sci)
)

p_bridge <- ggplot(map_bridge_zoom) +
  geom_sf(
    aes(fill = bridge_role),
    color = "white",
    linewidth = 0.08
  ) +
  geom_sf(
    data = us_states_zoom,
    fill = NA,
    color = "#555555",
    linewidth = 0.45
  ) +
  ggrepel::geom_label_repel(
    data = direct_labels,
    aes(x = X, y = Y, label = label_txt),
    size = 3.2,
    fontface = "bold",
    fill = scales::alpha("white", 0.92),
    box.padding = 0.45,
    point.padding = 0.25,
    min.segment.length = 0,
    seed = 2026
  ) +
  scale_fill_manual(values = palette_bridge) +
  coord_sf(
    xlim = c(bbox_xy["xmin"], bbox_xy["xmax"]),
    ylim = c(bbox_xy["ymin"], bbox_xy["ymax"]),
    expand = FALSE
  ) +
  labs(
    title = "Top-10 Bridge Counties by Weighted Betweenness (Backbone)",
    subtitle = "Inverse-SCI shortest paths on the Top-10 Union backbone",
    caption = paste(
      stringr::str_wrap(
        paste(
          "Betweenness values are calculated on the Top-10 Union backbone, not the full SCI network.",
          "The backbone retains approximately 57.91% of total edge weight using 0.38% of the original edges.",
          "The map shows 3,197 of 3,204 SCI nodes with matching polygons; 7 territorial nodes lack matching TIGER polygons and are not shown (American Samoa: 2; Guam: 1; Northern Mariana Islands: 1; U.S. Virgin Islands: 3)."
        ),
        width = 115
      ),
      stringr::str_wrap(
        paste0(
          "The ", n_direct,
          " counties with direct cross-community backbone connections are labeled (Holt, MO; Richardson, NE; Pawnee, NE). ",
          "The remaining Top-10 counties represent within-community paths."
        ),
        width = 115
      ),
      sep = "\n"
    ),
    fill = NULL
  ) +
  theme_void() +
  theme(
    legend.position = "bottom",
    legend.direction = "vertical",
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10),
    plot.caption = element_text(
      size = 8.2,
      hjust = 0,
      lineheight = 1.15,
      margin = margin(t = 8, r = 10, b = 4)
    ),
    plot.margin = margin(t = 10, r = 16, b = 10, l = 10)
  )

print(p_bridge)

ggsave(
  "outputs/figures/Bridge_Counties_Map.png",
  p_bridge,
  width = 11,
  height = 8,
  dpi = 300
)

# ------------------------------------------------------------------------------
# 5. High-strength county map
#    Top-10 strength counties from the full SCI network
# ------------------------------------------------------------------------------

top10_str_fips <- top10_str$FIPS

map_strength_raw <- us_counties %>%
  dplyr::filter(!STUSPS %in% c("AS", "GU", "MP", "VI")) %>%
  dplyr::left_join(
    bridge_metrics %>% dplyr::select(FIPS, community_2026),
    by = "FIPS"
  ) %>%
  dplyr::mutate(
    str_role_raw = dplyr::case_when(
      FIPS %in% top10_str_fips ~ "top10_strength",
      is.na(community_2026)    ~ "not_in_sci",
      TRUE                     ~ "other_sci"
    )
  )

n_top_str <- sum(map_strength_raw$str_role_raw == "top10_strength")
n_other_s <- sum(map_strength_raw$str_role_raw == "other_sci")
n_not_s   <- sum(map_strength_raw$str_role_raw == "not_in_sci")

lbl_top_str <- paste0("Top-10 Full-Network Strength (", n_top_str, ")")
lbl_other_s <- paste0("Other SCI Node (", format(n_other_s, big.mark = ","), ")")
lbl_not_s   <- paste0("Not in SCI Network (", n_not_s, ")")

map_strength_plot <- map_strength_raw %>%
  dplyr::mutate(
    str_role = dplyr::case_when(
      str_role_raw == "top10_strength" ~ lbl_top_str,
      str_role_raw == "other_sci"      ~ lbl_other_s,
      TRUE                             ~ lbl_not_s
    ),
    str_role = factor(str_role, levels = c(lbl_top_str, lbl_other_s, lbl_not_s))
  ) %>%
  tigris::shift_geometry()

us_states_nat <- tigris::states(cb = TRUE, resolution = "20m", year = 2022) %>%
  dplyr::filter(!STUSPS %in% c("AS", "GU", "MP", "PR", "VI")) %>%
  tigris::shift_geometry()

str_labels <- map_strength_plot %>%
  dplyr::filter(FIPS %in% top10_str_fips) %>%
  dplyr::mutate(
    label_txt = paste0(NAME, ", ", STUSPS),
    coords = sf::st_coordinates(sf::st_point_on_surface(geometry)),
    X = coords[, 1],
    Y = coords[, 2]
  )

palette_strength <- stats::setNames(
  c("#7570B3", "#EFEFEF", "#BFBFBF"),
  c(lbl_top_str, lbl_other_s, lbl_not_s)
)

p_strength <- ggplot2::ggplot(map_strength_plot) +
  ggplot2::geom_sf(ggplot2::aes(fill = str_role), color = "white", linewidth = 0.04) +
  ggplot2::geom_sf(data = us_states_nat, fill = NA, color = "#666666", linewidth = 0.25) +
  ggrepel::geom_label_repel(
    data = str_labels,
    ggplot2::aes(x = X, y = Y, label = label_txt),
    size = 2.7,
    fontface = "bold",
    fill = scales::alpha("white", 0.9),
    box.padding = 0.35,
    point.padding = 0.2,
    min.segment.length = 0,
    max.overlaps = 20,
    seed = 2026
  ) +
  ggplot2::scale_fill_manual(values = palette_strength) +
  ggplot2::labs(
    title = "Top-10 Counties by Full-Network Weighted Degree (Strength)",
    subtitle = "Full SCI network | Concentrated across Great Plains counties",
    caption = paste(
      stringr::str_wrap(
        paste0(
          "Strength is computed as the sum of raw SCI edge weights across all incident edges in the full 3,204-node network. ",
          "The map shows 3,197 of 3,204 SCI nodes with matching polygons; the remaining 7 territorial SCI nodes ",
          "(American Samoa: 2; Guam: 1; Northern Mariana Islands: 1; U.S. Virgin Islands: 3) lack matching TIGER polygons and are not shown. ",
          "The 25 grey polygons are U.S. county equivalents absent from SCI."
        ),
        width = 135
      ),
      sep = "\n"
    ),
    fill = NULL
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    legend.position = "bottom",
    legend.direction = "vertical",
    plot.title = ggplot2::element_text(face = "bold", size = 14),
    plot.subtitle = ggplot2::element_text(size = 10),
    plot.caption = ggplot2::element_text(size = 8.2, hjust = 0, lineheight = 1.15, margin = ggplot2::margin(t = 8, b = 6)),
    plot.margin = ggplot2::margin(t = 10, r = 14, b = 14, l = 10)
  )

print(p_strength)
ggplot2::ggsave("outputs/figures/03_strength_counties_map.png", p_strength, width = 12, height = 8, dpi = 300)

# ------------------------------------------------------------------------------
# 6. Coverage checks
# ------------------------------------------------------------------------------

# The 7 SCI nodes without polygons in the TIGER layer.
sci_without_polygon <- setdiff(bridge_metrics$FIPS, us_counties$FIPS)

cat("SCI nodes without a matching TIGER polygon:", length(sci_without_polygon), "\n")
print(sci_without_polygon)

cat("\nBridge-map category counts:\n")
print(table(map_bridge_raw$bridge_role_raw))

cat("\nBridge-map polygon total:", nrow(map_bridge_raw), "\n")
cat(
  "SCI nodes represented on bridge map:",
  sum(map_bridge_raw$bridge_role_raw != "not_in_sci"),
  "\n"
)

# County/county-equivalent polygons present in the mapping layer but without
# a community assignment in the SCI network.
na_polys <- map_df %>%
  filter(is.na(community_2026)) %>%
  sf::st_drop_geometry() %>%
  select(FIPS, GEOID, NAME, STATEFP, STUSPS)

print(tibble::as_tibble(na_polys), n = 50, width = Inf)
