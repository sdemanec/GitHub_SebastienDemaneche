
####################################################################################################
# AUTHOR: Sebastien Demaneche
# PROJECT: DATA INCOMPLETENESS RISK ANALYSIS
#
# SCRIPT: 04_hcpc_reference_2020.R
# PURPOSE: Hierarchical clustering on principal components - Reference 2020
#
# VERSION: 2026-12-09
# 
# DESCRIPTION:
#   Perform HCPC on the reference PCA.
#   Extract individual clusters and cluster centroids.
#   Save reference clustering objects, figures and tables.
#
# IMPORTANT:
#    Number of clusters remains fixed at 7 (see config)
####################################################################################################

# ================================================================================================
# 1. INITIALISATION
# ================================================================================================

message("\n============================================")
message(" HCPC REFERENCE 2020 - START")
message("============================================")

source("./R/common/config.R")
source("./R/common/function.R")

# ================================================================================================
# 2. LOAD AND VALIDATE PCA MODEL
# ================================================================================================

pca_file <- file.path(DIR_RESULTS, "DATA_ref2020_resPCA.RDS")
if (!file.exists(pca_file)) {
  stop("PCA model not found. Run 03_pca_reference_2020.R first.")
}

res.pca_DATA_ref2020 <- readRDS(pca_file)

if (is.null(res.pca_DATA_ref2020$ind$coord)) {
  stop("Individual PCA coordinates are missing.")
}

message(
  "PCA model loaded: ",
  nrow(res.pca_DATA_ref2020$ind$coord),
  " individuals."
)


# ================================================================================================
# 3. HCPC CALCULATION
# ================================================================================================

message("\nCalculating HCPC...")

# Historical parameter preserved
res.hcpc_DATA_ref2020 <- FactoMineR::HCPC(
  res.pca_DATA_ref2020,
  nb.clust = N_CLUSTERS,
  graph = FALSE
)

message("HCPC successfully calculated.")

# ================================================================================================
# 4. SAVE HCPC MODEL
# ================================================================================================

save_rds(res.hcpc_DATA_ref2020,
         file.path(DIR_RESULTS, "DATA_ref2020_resHCPC.RDS"))

# ================================================================================================
# 5. INDIVIDUAL COORDINATES AND CLUSTERS
# ================================================================================================

message("\nExtracting individual coordinates...")

# Original individual coordinates and cluster assignments
res.hcpc_DATA_ref2020_cor <- as.data.frame(
  res.hcpc_DATA_ref2020$call$X
)
print(head(res.hcpc_DATA_ref2020_cor))

required_dimensions <- paste0("Dim.", 1:5)
if (!all(required_dimensions %in% colnames(res.hcpc_DATA_ref2020_cor))) {
  stop("Expected PCA dimensions are missing from HCPC results.")
}

if (!"clust" %in% colnames(res.hcpc_DATA_ref2020_cor)) {
  stop("Cluster assignments are missing from HCPC results.")
}

# Preserve individual identifiers
res.hcpc_DATA_ref2020_cor$Country_area <- rownames(
  res.hcpc_DATA_ref2020_cor
)

# Retain the five dimensions and cluster
res.hcpc_DATA_ref2020_cor <- res.hcpc_DATA_ref2020_cor[
  ,
  c(required_dimensions, "clust", "Country_area")
]
print(head(res.hcpc_DATA_ref2020_cor))

# Reference country-to-cluster correspondence
REF_clust_DataRef2020 <- unique(
  res.hcpc_DATA_ref2020_cor[
    ,
    c("Country_area", "clust")
  ]
)

REF_clust_DataRef2020 <- REF_clust_DataRef2020[
  order(REF_clust_DataRef2020$Country_area),
]

rownames(REF_clust_DataRef2020) <- NULL
print(head(REF_clust_DataRef2020))
print(dim(REF_clust_DataRef2020))

# ================================================================================================
# 6. CLUSTER CENTROIDS
# ================================================================================================

message("\nCalculating cluster centroids...")

res.hcpc_DATA_ref2020_corclust <- stats::aggregate(
  res.hcpc_DATA_ref2020_cor[
    ,
    required_dimensions,
    drop = FALSE
  ],
  by = list(
    clust = res.hcpc_DATA_ref2020_cor$clust
  ),
  FUN = function(x) mean(x, na.rm = TRUE)
)

res.hcpc_DATA_ref2020_corclust <- res.hcpc_DATA_ref2020_corclust[
  order(res.hcpc_DATA_ref2020_corclust$clust),
]

rownames(res.hcpc_DATA_ref2020_corclust) <-
  as.character(res.hcpc_DATA_ref2020_corclust$clust)

# Preserve historical object structure
res.hcpc_DATA_ref2020_corclust$clust <-
  as.character(res.hcpc_DATA_ref2020_corclust$clust)

res.hcpc_DATA_ref2020_corclust <-
  res.hcpc_DATA_ref2020_corclust[
    ,
    c(required_dimensions, "clust")
  ]

print(head(res.hcpc_DATA_ref2020_corclust))
print(dim(res.hcpc_DATA_ref2020_corclust))

# ================================================================================================
# 7. CONSOLIDATED INDIVIDUALS AND CENTROIDS
# ================================================================================================

res.hcpc_DATA_ref2020_cor_plot <- res.hcpc_DATA_ref2020_cor[
  ,
  c(required_dimensions, "clust")
]

res.hcpc_DATA_ref2020_cor_plot$clust <-
  as.character(res.hcpc_DATA_ref2020_cor_plot$clust)

res.hcpc_DATA_ref2020_corf <- rbind(
  res.hcpc_DATA_ref2020_cor_plot,
  res.hcpc_DATA_ref2020_corclust
)

res.hcpc_DATA_ref2020_corf <-
  res.hcpc_DATA_ref2020_corf[
    order(res.hcpc_DATA_ref2020_corf$clust),
  ]

print(head(res.hcpc_DATA_ref2020_corf[
  res.hcpc_DATA_ref2020_corf$clus == "1",
]))
print(head(res.hcpc_DATA_ref2020_corf))
print(dim(res.hcpc_DATA_ref2020_corf))

# ================================================================================================
# 8. HCPC DESCRIPTIVE TABLES
# ================================================================================================

res.hcpc_DATA_ref2020_desc.var <-
  res.hcpc_DATA_ref2020$desc.var
res.hcpc_DATA_ref2020_desc.var

save_rds(res.hcpc_DATA_ref2020_desc.var,
         file.path(DIR_RESULTS, "DATA_ref2020_resHCPC_descvar.RDS"))

# ================================================================================================
# 9. EXPORT TABLES
# ================================================================================================

save_csv(REF_clust_DataRef2020,
         file.path(DIR_TABLES,"REF_clust_DataRef2020.csv"))
save_rds(REF_clust_DataRef2020,
         file.path(DIR_RESULTS,"REF_clust_DataRef2020.RDS"))

save_csv(res.hcpc_DATA_ref2020_cor,
         file.path(DIR_TABLES,"DATA_ref2020_resHCPC_cor.csv"))
save_rds(res.hcpc_DATA_ref2020_cor,
         file.path(DIR_RESULTS,"DATA_ref2020_resHCPC_cor.RDS"))

save_csv(res.hcpc_DATA_ref2020_corclust,
         file.path(DIR_TABLES,"DATA_ref2020_resHCPC_corclust.csv"))
save_rds(res.hcpc_DATA_ref2020_corclust,
         file.path(DIR_RESULTS,"DATA_ref2020_resHCPC_corclust.RDS"))

save_csv(res.hcpc_DATA_ref2020_corf,
         file.path(DIR_TABLES,"DATA_ref2020_resHCPC_corf.csv"),
         row.names = TRUE)
save_rds(res.hcpc_DATA_ref2020_corf,
         file.path(DIR_RESULTS,"DATA_ref2020_resHCPC_corf.RDS"))

# ================================================================================================
# 10. HCPC FIGURES
# ================================================================================================

message("\nGenerating HCPC figures...")

# Cluster maps - axes 1 and 2
png(
  file.path(DIR_FIGURES, "plot.HCPC_ref2020_axes12.png"),
  width = 1200,
  height = 1000,
  res = 150
)

plot(
  res.hcpc_DATA_ref2020,
  axes = c(1, 2),
  choice = "map",
  draw.tree = FALSE
)

dev.off()

# Dendrogram
p_hcpc_dend <- factoextra::fviz_dend(
  res.hcpc_DATA_ref2020,
  cex = 0.7,
  palette = PCA_PALETTE_REF,
  rect = TRUE,
  rect_fill = TRUE,
  rect_border = "#000000",
  labels_track_height = 500
)
p_hcpc_dend

ggplot2::ggsave(
  file.path(DIR_FIGURES, "HCPC_reference_2020_dendrogam.png"),
  plot = p_hcpc_dend,
  width = 14,
  height = 10,
  dpi = 300
)

# Cluster map
p_hcpc_cluster <- factoextra::fviz_cluster(
  res.hcpc_DATA_ref2020,
  repel = TRUE,
  show.clust.cent = TRUE,
  palette = PCA_PALETTE_REF,
  ggtheme = ggplot2::theme_minimal(),
  main = "Map reference clusters 2020"
)
p_hcpc_cluster

ggplot2::ggsave(
  file.path(DIR_FIGURES, "HCPC_reference_2020_cluster_map.png"),
  plot = p_hcpc_cluster,
  width = 12,
  height = 9,
  dpi = 300
)

# Individual cluster map with convex hulls
ggpubr::show_point_shapes() 
p_hcpc_hull <- ggpubr::ggscatter(
  res.hcpc_DATA_ref2020_corf,
  "Dim.1",
  "Dim.2",
  color = "clust",
  size = 5,
  palette = PCA_PALETTE_REF,
  shape = "clust",
  label = rownames(res.hcpc_DATA_ref2020_corf),
  font.label = 12,
  repel = TRUE,
  ellipse = FALSE,
  ellipse.type = "convex",
  ellipse.alpha = 0.2,
  ellipse.level = 0.95,
  mean.point = FALSE,
  main = "Map reference clusters 2020",
  xlab = "Dim1 (36.2%)",
  ylab = "Dim2 (15.5%)",
  ggtheme = ggplot2::theme_minimal()
) +
  ggforce::geom_mark_hull(
    data = res.hcpc_DATA_ref2020_cor,
    ggplot2::aes(
      x = Dim.1,
      y = Dim.2,
      group = clust,
      fill = clust,
      color = clust
    ),
    concavity = 4,
    expand = grid::unit(2, "mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend = FALSE
  ) +
  ggplot2::scale_shape_manual(values = c(1,2,3,4,5,6,7)) + 
  ggplot2::coord_cartesian(
    xlim = c(-125, 100),
    ylim = c(-80, 100)
  )
p_hcpc_hull

ggplot2::ggsave(
  file.path(DIR_FIGURES, "HCPC_reference_2020_cluster_map_convex.png"),
  plot = p_hcpc_hull,
  width = 12,
  height = 9,
  dpi = 300
)

# ================================================================================================
# 11. FINAL
# ================================================================================================

cleanMem()

message("\n============================================")
message(" HCPC REFERENCE 2020 - COMPLETED")
message("============================================")
