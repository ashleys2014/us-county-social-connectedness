# Patterns of Social Connectedness Across Urban and Rural U.S. Counties

This repository examines county-level social connectedness across **3,204 U.S. counties and county equivalents** using **Meta’s Social Connectedness Index (SCI)** paired with the **USDA Economic Research Service 2023 Rural–Urban Continuum Codes (RUCC)**.

## Repository Structure

```text
├── index.Rmd                       # Primary R Markdown report
├── index.html                      # Knitted HTML report
├── Data_Inspection.R               # Loads and inspects raw SCI and 2023 RUCC datasets
├── Build_Graphs.R                  # Builds node table and Top-10 Union backbone graph
├── Network_analysis.R              # Computes weighted strength and inverse-SCI distances
├── Community_Analysis.R            # Runs Louvain community detection and summary metrics
├── Bridge_Analysis.R               # Compares full-network strength and backbone betweenness
├── Network_Visualizations.R        # Generates backbone network figures
├── Map_Visualizations.R            # Generates county-level spatial maps
├── analysis/
│   ├── graph_build_log.txt         # Graph construction verification log
│   └── phase2_log.txt              # Strength and distance calculation log
├── data/
│   ├── Ruralurbancontinuumcodes2023.csv
│   └── processed/                  # Saved graph objects and summary tables (.rds)
│       ├── graph_full.rds
│       ├── graph_top10.rds
│       ├── nodes_df.rds
│       ├── counties_comm.rds
│       ├── bridge_metrics.rds
│       ├── top10_strength.rds
│       └── top10_betweenness.rds
├── docs/
│   └── Project proposal (1).pdf    # Initial project proposal
└── outputs/
    └── figures/                    # Exported PNG network and map visualizations
```
    
## Data Sources
    
1. [Humanitarian Data Exchange (HDX)](https://data.humdata.org/dataset/social-connectedness-index)    
2. [USDA Economic Research Service 2023 Rural–Urban Continuum Codes](https://www.ers.usda.gov/data-products/rural-urban-continuum-codes)

## How to Run

1. Open the project in RStudio with the repository root as the working directory.
2. Ensure required R packages are installed (`data.table`, `tidyverse`, `igraph`, `tidygraph`, `ggraph`, `ggplot2`, `ggrepel`, `sf`, `tigris`).
3. Run the pipeline scripts in order (`Data_Inspection.R` → `Build_Graphs.R` → `Network_analysis.R` → `Community_Analysis.R` → `Bridge_Analysis.R` → `Network_Visualizations.R` / `Map_Visualizations.R`) or knit `index.Rmd` to generate `index.html`.
```
