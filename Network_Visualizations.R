library(igraph)
library(ggraph)
library(tidygraph)
library(ggplot2)
library(dplyr)
library(stringr)
library(ggrepel)

# Ensure output directory exists so ggsave never fails on a missing folder
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 0. Shared Layout & Palette Setup on g_top10
# ------------------------------------------------------------------------------
comm_palette_14 <- c(
  "1"  = "#C8372D",
  "2"  = "#3B78B8",
  "3"  = "#56A868",
  "4"  = "#7E57A6",
  "5"  = "#E67E22",
  "6"  = "#7A4928",
  "7"  = "#E884B8",
  "8"  = "#4BA886",
  "9"  = "#87C243",
  "10" = "#E3B92B",
  "11" = "#8879C4",
  "12" = "#D9438E",
  "13" = "#2E6B9E",
  "14" = "#B85627"
)

n_v_top10 <- igraph::vcount(g_top10)
n_e_top10 <- igraph::ecount(g_top10)

# Attach community_2026 onto g_top10 if not already present
if (is.null(igraph::V(g_top10)$community_2026)) {
  stopifnot(exists("comm_2026"))
  comm_lookup <- stats::setNames(comm_2026$membership, comm_2026$names)
  igraph::V(g_top10)$community_2026 <- unname(comm_lookup[igraph::V(g_top10)$name])
}

# Deterministic layout computed ONCE so Vis 1 and Vis 2 share coordinates
set.seed(2026)
lay_backbone <- ggraph::create_layout(g_top10, layout = "fr")

# Attach helpful node attributes to the layout data frame
lay_backbone$comm_chr <- as.character(igraph::V(g_top10)$community_2026)
lay_backbone$comm_fct <- factor(
  lay_backbone$comm_chr,
  levels = as.character(1:14)
)
lay_backbone$fips <- igraph::V(g_top10)$name

direct_labels_df <- tibble::tibble(
  fips = c("29087", "31147", "31133"),
  fallback_label = c("Holt, MO", "Richardson, NE", "Pawnee, NE")
)

lay_backbone <- lay_backbone %>%
  dplyr::left_join(direct_labels_df, by = "fips") %>%
  dplyr::mutate(
    county_label = dplyr::coalesce(
      paste0(County_Name, ", ", State),
      fallback_label
    )
  ) %>%
  dplyr::select(-fallback_label)

# ------------------------------------------------------------------------------
# 1. Visualization 1: Community-Colored Backbone Network
# ------------------------------------------------------------------------------
p_vis1_comm <- ggraph::ggraph(lay_backbone) +
  ggraph::geom_edge_link(
    alpha = 0.08,
    linewidth = 0.25,
    color = "#999999"
  ) +
  ggraph::geom_node_point(
    ggplot2::aes(color = comm_fct),
    size = 1.6,
    alpha = 0.9
  ) +
  ggplot2::scale_color_manual(
    values = comm_palette_14,
    drop = FALSE,
    name = "Community"
  ) +
  ggplot2::guides(
    color = ggplot2::guide_legend(override.aes = list(size = 3.5, alpha = 1))
  ) +
  ggplot2::labs(
    title = "Louvain Community Structure in the Top-10 Union Backbone",
    subtitle = paste0(
      "Backbone network: ", format(n_v_top10, big.mark = ","), " backbone nodes, ",
      format(n_e_top10, big.mark = ","), " edges | Colored by community_2026"
    ),
    caption = stringr::str_wrap(
      paste0(
        "Backbone nodes are positioned using a force-directed layout on the Top-10 Union backbone (~57.91% of total edge weight across 0.38% of edges) ",
        "and colored by Louvain community assignment (community_2026). Visual clustering reflects structural cohesion within the backbone."
      ),
      width = 135
    )
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    plot.background = ggplot2::element_rect(fill = "white", color = NA),
    panel.background = ggplot2::element_rect(fill = "white", color = NA),
    legend.background = ggplot2::element_rect(fill = "white", color = NA),
    legend.position = "right",
    plot.title = ggplot2::element_text(face = "bold", size = 14, color = "#111111"),
    plot.subtitle = ggplot2::element_text(size = 10, color = "#333333"),
    legend.title = ggplot2::element_text(color = "#111111"),
    legend.text = ggplot2::element_text(color = "#222222"),
    plot.caption = ggplot2::element_text(
      size = 8.5,
      color = "#333333",
      hjust = 0,
      lineheight = 1.2,
      margin = ggplot2::margin(t = 10, b = 8)
    ),
    plot.margin = ggplot2::margin(t = 12, r = 16, b = 18, l = 12)
  )

# Export directly to PNG without printing to the RStudio pane
ggplot2::ggsave(
  "outputs/figures/04_backbone_communities.png",
  plot = p_vis1_comm,
  width = 12,
  height = 8.8,
  dpi = 300,
  bg = "white"
)

# ------------------------------------------------------------------------------
# 2. Visualization 2: Top-10 Bridge Counties in the Backbone Network
# ------------------------------------------------------------------------------
direct_bridge_fips <- c("29087", "31147", "31133") # Holt MO, Richardson NE, Pawnee NE

# Safely pull Top-10 betweenness FIPS codes whether top10_btw or btw_top10 is used
top10_btw_fips <- if (exists("top10_btw") && is.data.frame(top10_btw) && "FIPS" %in% names(top10_btw)) {
  as.character(top10_btw$FIPS)
} else if (exists("top10_btw") && !is.null(names(top10_btw))) {
  as.character(names(top10_btw))
} else if (exists("btw_top10") && !is.null(names(btw_top10))) {
  as.character(names(sort(btw_top10, decreasing = TRUE))[seq_len(min(10, length(btw_top10)))])
} else {
  stop("Neither 'top10_btw' nor named 'btw_top10' was found in the environment.")
}

lay_bridge_net <- lay_backbone %>%
  dplyr::mutate(
    bridge_tier_raw = dplyr::case_when(
      fips %in% direct_bridge_fips ~ "direct_cross",
      fips %in% top10_btw_fips     ~ "internal_top10",
      TRUE                         ~ "other_node"
    )
  )

n_dir_net <- sum(lay_bridge_net$bridge_tier_raw == "direct_cross")
n_int_net <- sum(lay_bridge_net$bridge_tier_raw == "internal_top10")
n_oth_net <- sum(lay_bridge_net$bridge_tier_raw == "other_node")

lbl_dir_net <- paste0("Direct Cross-Community Bridge (", n_dir_net, ")")
lbl_int_net <- paste0("Internal Top-10 Bridge (", n_int_net, ")")
lbl_oth_net <- paste0("Other Backbone Node (", format(n_oth_net, big.mark = ","), ")")

lay_bridge_net <- lay_bridge_net %>%
  dplyr::mutate(
    bridge_tier = dplyr::case_when(
      bridge_tier_raw == "direct_cross" ~ lbl_dir_net,
      bridge_tier_raw == "internal_top10" ~ lbl_int_net,
      TRUE                              ~ lbl_oth_net
    ),
    bridge_tier = factor(bridge_tier, levels = c(lbl_dir_net, lbl_int_net, lbl_oth_net)),
    node_size = dplyr::case_when(
      bridge_tier_raw == "direct_cross" ~ 4.2,
      bridge_tier_raw == "internal_top10" ~ 3.2,
      TRUE                              ~ 1.3
    )
  )

bridge_label_nodes <- lay_bridge_net %>%
  dplyr::filter(fips %in% direct_bridge_fips)

bridge_palette_net <- stats::setNames(
  c("#D95F02", "#1B9E77", "#D3D3D3"),
  c(lbl_dir_net, lbl_int_net, lbl_oth_net)
)

p_vis2_bridges <- ggraph::ggraph(lay_bridge_net) +
  ggraph::geom_edge_link(
    alpha = 0.06,
    linewidth = 0.22,
    color = "#B0B0B0"
  ) +
  ggraph::geom_node_point(
    data = dplyr::filter(lay_bridge_net, bridge_tier_raw == "other_node"),
    ggplot2::aes(color = bridge_tier),
    size = 1.3,
    alpha = 0.55
  ) +
  ggraph::geom_node_point(
    data = dplyr::filter(lay_bridge_net, bridge_tier_raw == "internal_top10"),
    ggplot2::aes(color = bridge_tier),
    size = 3.2,
    alpha = 0.95
  ) +
  ggraph::geom_node_point(
    data = dplyr::filter(lay_bridge_net, bridge_tier_raw == "direct_cross"),
    ggplot2::aes(color = bridge_tier),
    size = 4.4,
    alpha = 1
  ) +
  ggrepel::geom_label_repel(
    data = bridge_label_nodes,
    ggplot2::aes(x = x, y = y, label = county_label),
    size = 3.1,
    fontface = "bold",
    color = "#111111",
    fill = scales::alpha("white", 0.95),
    segment.color = "#D95F02",
    segment.size = 0.7,
    box.padding = 0.45,
    point.padding = 0.3,
    nudge_x = 0.6,
    min.segment.length = 0,
    max.overlaps = Inf,
    seed = 2026
  ) +
  ggplot2::scale_color_manual(
    values = bridge_palette_net,
    drop = FALSE,
    name = NULL
  ) +
  ggplot2::guides(
    color = ggplot2::guide_legend(override.aes = list(size = 3.8, alpha = 1))
  ) +
  ggplot2::labs(
    title = "Top-10 Weighted Betweenness Counties in the Top-10 Union Backbone",
    subtitle = "Same layout as community network | Highlighting direct cross-community candidates vs. internal Top-10 bridges",
    caption = stringr::str_wrap(
      paste0(
        "Weighted betweenness on the Top-10 Union backbone (3,204 backbone nodes; inverse SCI weights). ",
        "Only Holt (MO), Richardson (NE), and Pawnee (NE) hold direct cross-community backbone edges; ",
        "other Top-10 betweenness backbone nodes route primarily within communities."
      ),
      width = 135
    )
  ) +
  ggplot2::theme_void() +
  ggplot2::theme(
    plot.background = ggplot2::element_rect(fill = "white", color = NA),
    panel.background = ggplot2::element_rect(fill = "white", color = NA),
    legend.background = ggplot2::element_rect(fill = "white", color = NA),
    legend.position = "bottom",
    legend.direction = "vertical",
    legend.text = ggplot2::element_text(color = "#222222"),
    plot.title = ggplot2::element_text(face = "bold", size = 14, color = "#111111"),
    plot.subtitle = ggplot2::element_text(size = 10, color = "#333333"),
    plot.caption = ggplot2::element_text(
      size = 8.5,
      color = "#333333",
      hjust = 0,
      lineheight = 1.2,
      margin = ggplot2::margin(t = 10, b = 8)
    ),
    plot.margin = ggplot2::margin(t = 12, r = 16, b = 20, l = 12)
  )

# Export directly to PNG without printing to the RStudio pane
ggplot2::ggsave(
  "outputs/figures/05_backbone_bridges.png",
  plot = p_vis2_bridges,
  width = 12,
  height = 8.8,
  dpi = 300,
  bg = "white"
)