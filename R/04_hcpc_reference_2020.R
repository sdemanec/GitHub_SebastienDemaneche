
####################################################################################################
# 04_hcpc_reference_2020.R
#
# PROJECT  : MULTIVARIATE DATA INCOMPLETENESS RISK ANALYSIS
# PURPOSE  : Hierarchical clustering on principal components - Reference 2020
# AUTHOR   : Sebastien Demaneche
# VERSION  : 2.0.0
#
# DESCRIPTION:
#   Perform HCPC on the reference PCA.
#   Extract individual clusters and cluster centroids.
#   Save reference clustering objects, figures and tables.
#
# IMPORTANT:
#   Number of clusters remains fixed at 7.
####################################################################################################


# ================================================================================================
# 1. INITIALISATION
# ================================================================================================

message("\n============================================")
message(" HCPC REFERENCE 2020 - START")
message("============================================")

source("./R/common/config.R")
source("./R/common/function.R")

dir.create("./Results", recursive = TRUE, showWarnings = FALSE)
dir.create("./Outputs/Figures", recursive = TRUE, showWarnings = FALSE)
dir.create("./Outputs/Tables", recursive = TRUE, showWarnings = FALSE)
dir.create("./control", recursive = TRUE, showWarnings = FALSE)

# ================================================================================================
# 2. LOAD AND VALIDATE PCA MODEL
# ================================================================================================

pca_file <- "./Results/DATA_ref2020_resPCA.RDS"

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
  nb.clust = 7,
  graph = FALSE
)

message("HCPC successfully calculated.")

# ================================================================================================
# 4. SAVE HCPC MODEL
# ================================================================================================

saveRDS(
  res.hcpc_DATA_ref2020,
  "./Results/DATA_ref2020_resHCPC.RDS"
)

# ================================================================================================
# 5. INDIVIDUAL COORDINATES AND CLUSTERS
# ================================================================================================

message("\nExtracting individual coordinates...")

# Original individual coordinates and cluster assignments
res.hcpc_DATA_ref2020_cor <- as.data.frame(
  res.hcpc_DATA_ref2020$call$X
)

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

# Restore individual and centroid labels
# Existing naming convention is retained
rownames(res.hcpc_DATA_ref2020_corf) <- c(
  rownames(res.hcpc_DATA_ref2020_cor_plot),
  rownames(res.hcpc_DATA_ref2020_corclust)
)

# ================================================================================================
# 8. HCPC DESCRIPTIVE TABLES
# ================================================================================================

res.hcpc_DATA_ref2020_desc.var <-
  res.hcpc_DATA_ref2020$desc.var

# Save complete descriptive statistics
saveRDS(
  res.hcpc_DATA_ref2020_desc.var,
  "./Results/DATA_ref2020_HCPC_descriptive_variables.RDS"
)


# ================================================================================================
# 9. EXPORT TABLES
# ================================================================================================

write.csv2(
  REF_clust_DataRef2020,
  "./Outputs/Tables/HCPC_reference_2020_country_clusters.csv",
  row.names = FALSE
)

write.csv2(
  res.hcpc_DATA_ref2020_cor,
  "./Outputs/Tables/HCPC_reference_2020_individuals.csv",
  row.names = FALSE
)

write.csv2(
  res.hcpc_DATA_ref2020_corclust,
  "./Outputs/Tables/HCPC_reference_2020_centroids.csv",
  row.names = TRUE
)

write.csv2(
  res.hcpc_DATA_ref2020_corf,
  "./Outputs/Tables/HCPC_reference_2020_individuals_centroids.csv",
  row.names = TRUE
)

# Cluster population
cluster_population <- as.data.frame(
  table(res.hcpc_DATA_ref2020_cor$clust)
)

colnames(cluster_population) <- c(
  "Cluster",
  "Number_of_individuals"
)

write.csv2(
  cluster_population,
  "./Outputs/Tables/HCPC_reference_2020_cluster_population.csv",
  row.names = FALSE
)

# ================================================================================================
# 10. HCPC FIGURES
# ================================================================================================

message("\nGenerating HCPC figures...")

# Cluster maps - axes 1 and 2
png(
  "./Outputs/Figures/HCPC_reference_2020_axes12.png",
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

# Cluster maps - axes 1 and 3
png(
  "./Outputs/Figures/HCPC_reference_2020_axes13.png",
  width = 1200,
  height = 1000,
  res = 150
)

plot(
  res.hcpc_DATA_ref2020,
  axes = c(1, 3),
  choice = "map",
  draw.tree = FALSE
)

dev.off()

# Dendrogram
p_hcpc_dend <- factoextra::fviz_dend(
  res.hcpc_DATA_ref2020,
  cex = 0.7,
  palette = c(
    "#000000", "#FF0000", "#00FF00", "#0000FF",
    "#25FDE9", "#DF73FF", "#9E9E9E"
  ),
  rect = TRUE,
  rect_fill = TRUE,
  rect_border = "#000000",
  labels_track_height = 500
)

ggplot2::ggsave(
  "./Outputs/Figures/HCPC_reference_2020_dendrogram.png",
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
  palette = c(
    "#000000", "#FF0000", "#00FF00", "#0000FF",
    "#25FDE9", "#DF73FF", "#9E9E9E"
  ),
  ggtheme = ggplot2::theme_minimal(),
  main = "Reference clusters 2020"
)

ggplot2::ggsave(
  "./Outputs/Figures/HCPC_reference_2020_cluster_map.png",
  plot = p_hcpc_cluster,
  width = 12,
  height = 9,
  dpi = 300
)


# Individual cluster map with convex hulls
p_hcpc_hull <- ggpubr::ggscatter(
  res.hcpc_DATA_ref2020_corf,
  "Dim.1",
  "Dim.2",
  color = "clust",
  size = 5,
  palette = c(
    "#000000", "#FF0000", "#00FF00", "#0000FF",
    "#25FDE9", "#DF73FF", "#9E9E9E"
  ),
  shape = "clust",
  label = rownames(res.hcpc_DATA_ref2020_corf),
  font.label = 12,
  repel = TRUE,
  ellipse = FALSE,
  mean.point = FALSE,
  main = "Reference clusters 2020",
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
  ggplot2::coord_cartesian(
    xlim = c(-125, 100),
    ylim = c(-80, 100)
  )

ggplot2::ggsave(
  "./Outputs/Figures/HCPC_reference_2020_convex_hulls.png",
  plot = p_hcpc_hull,
  width = 12,
  height = 9,
  dpi = 300
)

# ================================================================================================
# 11. CONTROL REPORT
# ================================================================================================

hcpc_control <- data.frame(
  Indicator = c(
    "Number of individuals",
    "Number of clusters requested",
    "Number of clusters obtained",
    "Number of cluster centroids",
    "Missing cluster assignments"
  ),
  Value = c(
    nrow(res.hcpc_DATA_ref2020_cor),
    7,
    length(unique(res.hcpc_DATA_ref2020_cor$clust)),
    nrow(res.hcpc_DATA_ref2020_corclust),
    sum(is.na(res.hcpc_DATA_ref2020_cor$clust))
  )
)

write.csv2(
  hcpc_control,
  "./_control/HCPC_reference_2020_control.csv",
  row.names = FALSE
)

# ================================================================================================
# 12. SAVE OBJECTS REQUIRED FOR 2025 PROJECTION
# ================================================================================================

saveRDS(
  REF_clust_DataRef2020,
  "./Results/REF_clust_DataRef2020.RDS"
)

saveRDS(
  res.hcpc_DATA_ref2020_corclust,
  "./Results/HCPC_reference_2020_centroids.RDS"
)

saveRDS(
  res.hcpc_DATA_ref2020_corf,
  "./Results/HCPC_reference_2020_plot_data.RDS"
)


# ================================================================================================
# 13. FINAL CONTROLS
# ================================================================================================

if (anyDuplicated(REF_clust_DataRef2020$Country_area)) {
  stop("Duplicate country identifiers in reference cluster correspondence.")
}

if (anyNA(REF_clust_DataRef2020$clust)) {
  warning("Some reference individuals have no cluster assignment.")
}

message("\nCluster distribution:")
print(table(res.hcpc_DATA_ref2020_cor$clust))

cleanMem()

message("\n============================================")
message(" HCPC REFERENCE 2020 - COMPLETED")
message("============================================")

# ### hcpc DATA_ref2020 & sauvegarde
# res.hcpc_DATA_ref2020 = HCPC(res.pca_DATA_ref2020,nb.clust = 7)
# saveRDS(res.hcpc_DATA_ref2020,"./Results/DATA_ref2020_resHCPC.RDS")
# 
# ### TABLES RESULTS HCPC DATA_ref2020
# res.hcpc_DATA_ref2020_desc.var <- res.hcpc_DATA_ref2020$desc.var
# res.hcpc_DATA_ref2020_desc.var
# 
# res.hcpc_DATA_ref2020_cor <- res.hcpc_DATA_ref2020$call$X
# res.hcpc_DATA_ref2020_cor <- as.data.frame(res.hcpc_DATA_ref2020_cor[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")])
# res.hcpc_DATA_ref2020_cor$Country_area <- row.names(res.hcpc_DATA_ref2020_cor)
# head(res.hcpc_DATA_ref2020_cor)
# 
# #### LINKS between COUNTRY_AREA_ano and Clust
# head(res.hcpc_DATA_ref2020_cor)
# REF_clust_DataRef2020 <- res.hcpc_DATA_ref2020_cor[,c("Country_area","clust")]
# head(REF_clust_DataRef2020)
# REF_clust_DataRef2020 <- unique(REF_clust_DataRef2020)
# REF_clust_DataRef2020 <- as.data.frame(REF_clust_DataRef2020)
# head(REF_clust_DataRef2020)
# dim(REF_clust_DataRef2020)
# 
# INTER <- data.table(res.hcpc_DATA_ref2020_cor)
# table(INTER$clust)
# res.hcpc_DATA_ref2020_corclust <- INTER[,.(Dim.1=mean(Dim.1,na.rm=TRUE),Dim.2=mean(Dim.2,na.rm=TRUE),Dim.3=mean(Dim.3,na.rm=TRUE),
#                         Dim.4=mean(Dim.4,na.rm=TRUE),Dim.5=mean(Dim.5,na.rm=TRUE)),(clust)]
# res.hcpc_DATA_ref2020_corclust <- res.hcpc_DATA_ref2020_corclust[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]
# res.hcpc_DATA_ref2020_corclust <- data.frame(res.hcpc_DATA_ref2020_corclust)
# res.hcpc_DATA_ref2020_corclust <- res.hcpc_DATA_ref2020_corclust[order(res.hcpc_DATA_ref2020_corclust$clust),]
# dim(res.hcpc_DATA_ref2020_corclust)
# table(res.hcpc_DATA_ref2020_corclust$clust)
# res.hcpc_DATA_ref2020_corclust$clust <- as.character(res.hcpc_DATA_ref2020_corclust$clust)
# table(res.hcpc_DATA_ref2020_corclust$clust)
# head(res.hcpc_DATA_ref2020_corclust)
# res.hcpc_DATA_ref2020_corclust <- as.data.frame(res.hcpc_DATA_ref2020_corclust[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")])
# row.names(res.hcpc_DATA_ref2020_corclust)<-res.hcpc_DATA_ref2020_corclust$clust
# res.hcpc_DATA_ref2020_corclust
# rm(INTER)
# cleanMem()
# 
# colnames(res.hcpc_DATA_ref2020_cor)
# colnames(res.hcpc_DATA_ref2020_corclust)
# head(res.hcpc_DATA_ref2020_cor)
# head(res.hcpc_DATA_ref2020_corclust)
# res.hcpc_DATA_ref2020_cor <- as.data.frame(res.hcpc_DATA_ref2020_cor[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")])
# colnames(res.hcpc_DATA_ref2020_cor)
# colnames(res.hcpc_DATA_ref2020_corclust)
# head(res.hcpc_DATA_ref2020_cor)
# head(res.hcpc_DATA_ref2020_corclust)
# 
# res.hcpc_DATA_ref2020_corf <- rbind(res.hcpc_DATA_ref2020_cor,res.hcpc_DATA_ref2020_corclust)
# res.hcpc_DATA_ref2020_corf <- res.hcpc_DATA_ref2020_corf[order(res.hcpc_DATA_ref2020_corf$clust),]
# table(res.hcpc_DATA_ref2020_corf$clust)
# head(res.hcpc_DATA_ref2020_corf)
# 
# ### FIGURES RESULTS HCPC DATA_ref2020
# png("plot.HCPC_axes12.png", width = 1200, height = 1000, res = 150)
# plot(res.hcpc_DATA_ref2020,axes=c(1,2),choice="map",draw.tree=FALSE)
# dev.off()
# img <- readPNG("plot.HCPC_axes12.png")
# grid.newpage()
# grid.raster(img)
# 
# png("plot.HCPC_axes13.png", width = 1200, height = 1000, res = 150)
# plot(res.hcpc_DATA_ref2020,axes=c(1,3),choice="map",draw.tree=FALSE)
# dev.off()
# img <- readPNG("plot.HCPC_axes13.png")
# grid.newpage()
# grid.raster(img)
# 
# fviz_dend <- fviz_dend(res.hcpc_DATA_ref2020, 
#           cex = 0.7,                     # Taille du text
#           #palette = "jco",               # Palette de couleur ?ggpubr::ggpar
#           palette = c("#000000", "#FF0000", "#00FF00", "#0000FF",
#                       "#25FDE9", "#DF73FF", "#9E9E9E"),
#           rect = TRUE, rect_fill = TRUE, # Rectangle autour des groupes
#           rect_border = c("#000000"),           # Couleur du rectangle
#           labels_track_height = 500      # Augment l'espace pour le texte
# )
# fviz_dend
# 
# fviz_cluster <- fviz_cluster(res.hcpc_DATA_ref2020,
#              repel = TRUE,            # Evite le chevauchement des textes
#              show.clust.cent = TRUE, # Montre le centre des clusters
#              #palette = "jco",         # Palette de couleurs, voir ?ggpubr::ggpar
#              palette = c("#000000", "#FF0000", "#00FF00", "#0000FF",
#                          "#25FDE9", "#DF73FF", "#9E9E9E", "#D1B606"),
#              ggtheme = theme_minimal(),
#              main = "Cluster map"
# )
# fviz_cluster

# ggpubr::show_point_shapes() 
# p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_corf, "Dim.1", "Dim.2", 
#                        color="clust", size = 5, 
#                        palette = c("#000000", "#FF0000", "#00FF00", "#0000FF","#25FDE9", "#DF73FF", "#9E9E9E"), 
#                        shape = "clust",
#                        point = "point" %in% c("point", "text"), 
#                        label = rownames(res.hcpc_DATA_ref2020_corf), 
#                        font.label = 12, repel = TRUE, 
#                        ellipse = FALSE, ellipse.type = "convex", 
#                        ellipse.alpha = 0.2, ellipse.level = 0.95, 
#                        mean.point=FALSE, 
#                        main = "Clusters map init", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)", 
#                        ggtheme = theme_minimal() ) 
# p <- p + 
#   geom_mark_hull(
#     data = res.hcpc_DATA_ref2020_cor,
#     aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust), 
#     concavity = 4,
#     expand = unit(2, "mm"),
#     alpha = 0.15, 
#     linewidth = 0.05,
#     show.legend = FALSE
#   ) + 
#   scale_shape_manual(values = c(1,2,3,4,5,6,7)) + 
#   coord_cartesian( 
#     xlim = c(-125, 100), 
#     ylim = c(-80, 100))
# p
