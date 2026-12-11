
####################################################################################################
# AUTHOR: Sebastien Demaneche
# PROJECT: DATA INCOMPLETENESS RISK ANALYSIS
#
# SCRIPT: 05_project_new_year.R
# PURPOSE: 
#   Project new-year observations (2025) onto the 2020 reference PCA.
#   Assign projected observations to the existing 2020 HCPC clusters.
#
# VERSION: 2026-12-09
# 
# IMPORTANT:
#   - The reference PCA is NOT recalculated.
#   - Missing values are imputed using 2025 variable means.
#   - New observations inherit the cluster of their corresponding
#     2020 reference country.
####################################################################################################
# ================================================================================================
# 1. INITIALIZATION
# ================================================================================================

source("./R/common/config.R")
source("./R/common/function.R")

message("Starting projection of new-year data...")

# ================================================================================================
# 2. LOAD REFERENCE OBJECTS
# ================================================================================================

res.pca_DATA_ref2020 <- readRDS(
  file.path(DIR_RESULTS,"DATA_ref2020_resPCA.RDS")
)
res.pca_DATA_ref2020

res.hcpc_DATA_ref2020 <- readRDS(
  file.path(DIR_RESULTS,"DATA_ref2020_resHCPC.RDS")
)
res.hcpc_DATA_ref2020

REF_clust_DataRef2020 <- readRDS(
  file.path(DIR_RESULTS,"REF_clust_DataRef2020.RDS")
)
REF_clust_DataRef2020

message("Reference PCA and HCPC successfully loaded.")

# ================================================================================================
# 3. LOAD NEW DATA
# ================================================================================================

New_DATA_PCA <- readRDS(
  file.path(DIR_RESULTS,"New_DATA_PCA.RDS")
)
New_DATA_PCA
New_DATA_PCA <- as.data.frame(New_DATA_PCA)

if (is.null(rownames(New_DATA_PCA))) {
  stop("New_DATA_PCA must have country identifiers as row names.")
}

if (anyDuplicated(rownames(New_DATA_PCA))) {
  stop("Duplicate country identifiers found in New_DATA_PCA.")
}

# Check variable compatibility with reference PCA

reference_variables <- rownames(res.pca_DATA_ref2020$var$coord)
reference_variables

if (!all(reference_variables %in% colnames(New_DATA_PCA))) {
  stop("New data do not contain all reference PCA variables.")
}

New_DATA_PCA <- New_DATA_PCA[, reference_variables, drop = FALSE]

# ================================================================================================
# 4. MISSING VALUE IMPUTATION
# ================================================================================================

message("Imputing missing values using 2025 variable means...")

head(New_DATA_PCA[is.na(New_DATA_PCA$'CL1_1-9'),])
New_DATA_PCA <- impute_missing_values (New_DATA_PCA,PCA_VARIABLES[-1])$data
head(New_DATA_PCA[is.na(New_DATA_PCA$'CL1_1-9'),])

if (anyNA(New_DATA_PCA)) {
  stop("Missing values remain after imputation.")
}

# ================================================================================================
# 5. PROJECT NEW DATA ON REFERENCE PCA 2020
# ================================================================================================

message("Projecting 2025 observations onto reference PCA 2020...")

res.predict_New_DATA <- project_new_data( res.pca_DATA_ref2020,
                  New_DATA_PCA
)
res.predict_New_DATA

save_rds(res.predict_New_DATA,
         file.path(DIR_RESULTS, "New_DATA_respredict.RDS"))

# Extract projected coordinates

res.predict_New_DATA_cor <- as.data.frame(
  res.predict_New_DATA$coord
)

res.predict_New_DATA_cor$Country_area <- rownames(
  res.predict_New_DATA_cor
)
print(head(res.predict_New_DATA_cor))

save_csv(
  res.predict_New_DATA_cor,
  file.path(DIR_TABLES, "New_DATA_respredict_cor.csv"))

save_rds(
  res.predict_New_DATA_cor,
  file.path(DIR_RESULTS, "New_DATA_respredict_cor.RDS"))

# ================================================================================================
# 6. MATCH NEW OBSERVATIONS WITH REFERENCE CLUSTERS
# ================================================================================================

message("Matching projected observations with reference clusters...")

# Special correspondence rules for 2025 data #################################################################
res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C10_MBS",]$Country_area <- "C10_MBS_S1"
res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C5_NAO",]$Country_area <- "C5_NAO_S1"
res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C8_MBS",]$Country_area <- "C8_MBS_S1"
##############################################################################################################

# Cluster RefData2020 attribution

res.predict_New_DATA_cor <- assign_reference_clusters(res.predict_New_DATA_cor,
                          REF_clust_DataRef2020)
res.predict_New_DATA_cor

# Restore Special correspondence rules for 2025 data #################################################################
res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C10_MBS_S1",]$Country_area <- "C10_MBS"
res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C5_NAO_S1",]$Country_area <- "C5_NAO"
res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C8_MBS_S1",]$Country_area <- "C8_MBS"
##############################################################################################################

# Identify projected observations

res.predict_New_DATA_cor$clust <- paste0(
  res.predict_New_DATA_cor$clust,
  "new"
)

res.predict_New_DATA_cor$Country_area <- paste0(
  res.predict_New_DATA_cor$Country_area,
  "new"
)

rownames(res.predict_New_DATA_cor) <- res.predict_New_DATA_cor$Country_area

res.predict_New_DATA_cor <- res.predict_New_DATA_cor[
  ,
  c("Dim.1", "Dim.2", "Dim.3", "Dim.4", "Dim.5",
    "Country_area", "clust")
]
res.predict_New_DATA_cor <- res.predict_New_DATA_cor[
  order(res.predict_New_DATA_cor$clust),
]
print(head(res.predict_New_DATA_cor))

save_csv(res.predict_New_DATA_cor,
         file.path(DIR_TABLES, "res.predict_New_DATA_cor.csv"))
save_rds(res.predict_New_DATA_cor,
         file.path(DIR_TABLES, "res.predict_New_DATA_cor.RDS"))

# ================================================================================================
# 7. CALCULATE NEW CLUSTER CENTROIDS
# ================================================================================================

message("Calculating projected cluster centroids...")

projected_individuals <- res.predict_New_DATA_cor[
  ,
  c("Dim.1", "Dim.2", "Dim.3", "Dim.4", "Dim.5", "clust")
]

projected_individuals <- projected_individuals[
  projected_individuals$clust != "Xnew",
]

res.predict_New_DATA_corclust <- aggregate(
  projected_individuals[
    ,
    c("Dim.1", "Dim.2", "Dim.3", "Dim.4", "Dim.5")
  ],
  by = list(clust = projected_individuals$clust),
  FUN = function(x) mean(x, na.rm = TRUE)
)

rownames(res.predict_New_DATA_corclust) <- (
  res.predict_New_DATA_corclust$clust
)

print(head(res.predict_New_DATA_corclust))

# Combine projected individuals and centroids

res.predict_New_DATA_cor <- 
  res.predict_New_DATA_cor[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]
res.predict_New_DATA_corclust <- 
  res.predict_New_DATA_corclust[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]
print(head(res.predict_New_DATA_cor))
print(head(res.predict_New_DATA_corclust))

res.predict_New_DATA_corf <- rbind(
  res.predict_New_DATA_cor,
  res.predict_New_DATA_corclust
)

res.predict_New_DATA_corf <- res.predict_New_DATA_corf[
  order(res.predict_New_DATA_corf$clust),
]
print(head(res.predict_New_DATA_corf))

save_csv(res.predict_New_DATA_corclust,
         file.path(DIR_TABLES, "New_DATA_respredict_corclust.csv"))
save_csv(res.predict_New_DATA_corf,
         file.path(DIR_TABLES, "New_DATA_respredict_corf.csv"))

save_rds(res.predict_New_DATA_corclust,
         file.path(DIR_RESULTS, "New_DATA_respredict_corclust.RDS"))
save_rds(res.predict_New_DATA_corf,
         file.path(DIR_RESULTS, "New_DATA_respredict_corf.RDS"))

# ================================================================================================
# 8. COMBINE REFERENCE AND PROJECTED DATA
# ================================================================================================

message("Combining reference and projected observations...")

res.hcpc_DATA_ref2020_cor <- readRDS(
  file.path(DIR_RESULTS, "DATA_ref2020_resHCPC_cor.RDS"))
print(head(res.hcpc_DATA_ref2020_cor))

# Remove unidentified new observations from comparison plots
print(table(res.predict_New_DATA_cor$clust))
res.predict_New_DATA_cor <- res.predict_New_DATA_cor[
  !(res.predict_New_DATA_cor$clust == "Xnew"),
]
print(table(res.predict_New_DATA_cor$clust))

res.hcpc_DATA_ref2020_cor <- res.hcpc_DATA_ref2020_cor[,
                                  c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]
print(head(res.hcpc_DATA_ref2020_cor))

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor <- rbind(
  res.hcpc_DATA_ref2020_cor,
  res.predict_New_DATA_cor
)

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust <-
  as.character(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust)

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor <- (
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
    order(
      res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust
    ),
  ]
)
print(head(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor))
print(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("1","1new"),
])

save_csv(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor,
         file.path(DIR_TABLES,
                   "res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor.csv"))
save_rds(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor,
         file.path(DIR_RESULTS,
                   "res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor.RDS"))

res.hcpc_DATA_ref2020_corf <- readRDS(
  file.path(DIR_RESULTS, "DATA_ref2020_resHCPC_corf.RDS"))
print(head(DATA_ref2020_resHCPC_corf))

# Remove unidentified new observations from comparison plots
print(table(res.predict_New_DATA_corf$clust))
res.predict_New_DATA_corf <- res.predict_New_DATA_corf[
  !(res.predict_New_DATA_corf$clust == "Xnew"),
]
print(table(res.predict_New_DATA_corf$clust))

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf <- rbind(
  res.hcpc_DATA_ref2020_corf,
  res.predict_New_DATA_corf
)

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf <- (
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
    order(
      res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust
    ),
  ]
)
print(head(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf))
print(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("1","1new"),
])

save_csv(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf,
         file.path(DIR_TABLES,
                   "res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf.csv"))
save_rds(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf,
         file.path(DIR_RESULTS,
                   "res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf.RDS"))

# ================================================================================================
# 9. GRAPHICAL COMPARISON
# ================================================================================================

message("Generating comparison figures...")


ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf,
  "Dim.1",
  "Dim.2",
  color = "clust",
  size = 5,
  palette = PCA_PALETTE_PROJ,
  shape = "clust",
  point = "point" %in% c("point", "text"), 
  label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf),
  font.label = 12,
  repel = TRUE,
  ellipse = FALSE,
  ellipse.type = "convex",
  ellipse.alpha = 0.2, 
  ellipse.level = 0.95,
  mean.point = FALSE,
  main = "Clusters map: reference 2020 and new data projected",
  xlab = "Dim1 (36.2%)",
  ylab = "Dim2 (15.5%)",
  ggtheme = ggplot2::theme_minimal()
)

p <- p +
  ggforce::geom_mark_hull(
    data = res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor,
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
  ggplot2::scale_shape_manual(values = c(1,1,2,2,3,3,4,4,5,5,6,7,7,8,8)) +
  ggplot2::coord_cartesian(
    xlim = c(-125, 100),
    ylim = c(-80, 100)
  )

ggplot2::ggsave(
  file.path(DIR_FIGURES, "ref2020_newdata_clusters_comparison.png"),
  plot = p,
  width = 12,
  height = 10,
  dpi = 150
)

print(p)

######### ICI ICI ICI 20261211 ###################

# ================================================================================================
# 10. CLUSTER-SPECIFIC FIGURES
# ================================================================================================

cluster_colors <- list(
  "1" = c("#000000", "#404040"),
  "2" = c("#FF0000", "#B22222"),
  "3" = c("#00FF00", "#228B22"),
  "4" = c("#0000FF", "#1F3A93"),
  "5" = c("#25FDE9", "#168A8A"),
  "6" = c("#DF73FF", "#DF73FF"),
  "7" = c("#9E9E9E", "#666666")
)

cluster_limits <- list(
  "1" = list(x = c(-125, 0), y = c(-80, 100)),
  "2" = list(x = c(-125, 0), y = c(-80, 100)),
  "3" = list(x = c(-75, 50), y = c(-40, 60)),
  "4" = list(x = c(-125, 100), y = c(-80, 100)),
  "5" = list(x = c(-100, 80), y = c(0, 100)),
  "6" = list(x = c(-125, 100), y = c(-80, 100)),
  "7" = list(x = c(0, 100), y = c(-40, 60))
)

cluster_shapes <- c(1, 2, 3, 4, 5, 6, 7)

for (cluster_id in names(cluster_colors)) {
  
  cluster_individuals <- comparison_data[
    comparison_data$clust %in% c(
      cluster_id,
      paste0(cluster_id, "new")
    ),
  ]
  
  cluster_reference_points <- reference_final[
    reference_final$clust == cluster_id,
  ]
  
  if (nrow(cluster_individuals) == 0) next
  
  p_cluster <- ggpubr::ggscatter(
    cluster_individuals,
    "Dim.1",
    "Dim.2",
    color = "clust",
    size = 5,
    palette = cluster_colors[[cluster_id]],
    shape = "clust",
    label = rownames(cluster_individuals),
    font.label = 12,
    repel = TRUE,
    ellipse = FALSE,
    mean.point = FALSE,
    main = paste("Cluster", cluster_id, "- reference 2020 / projected 2025"),
    xlab = "Dim1 (36.2%)",
    ylab = "Dim2 (15.5%)",
    ggtheme = ggplot2::theme_minimal()
  )
  
  if (nrow(cluster_reference_points) >= 3) {
    
    p_cluster <- p_cluster +
      ggforce::geom_mark_hull(
        data = cluster_reference_points,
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
      )
  }
  
  p_cluster <- p_cluster +
    ggplot2::coord_cartesian(
      xlim = cluster_limits[[cluster_id]]$x,
      ylim = cluster_limits[[cluster_id]]$y
    )
  
  ggplot2::ggsave(
    file.path(
      PATH_FIGURES,
      paste0("2020_2025_cluster_", cluster_id, ".png")
    ),
    plot = p_cluster,
    width = 12,
    height = 10,
    dpi = 150
  )
  
  print(p_cluster)
}

# ================================================================================================
# 12. FINALIZATION
# ================================================================================================

cleanMem()

message("--------------------------------------------------")
message("2025 projection successfully completed.")
message("Reference PCA: 2020")
message("Projection year: 2025")
message("PCA recalculation: NO")
message("Cluster assignment: based on 2020 reference")
message("Figures saved in: ", PATH_FIGURES)
message("Tables saved in: ", PATH_TABLES)
message("Results saved in: ", PATH_RESULTS)
message("--------------------------------------------------")




# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf1 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("1","1new"),]
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor1 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("1","1new"),]
# ggpubr::show_point_shapes()
# p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf1, "Dim.1", "Dim.2",
#                        color="clust", size = 5, 
#                        palette = c("#000000","#404040"),
#                        shape = "clust",
#                        point = "point" %in% c("point", "text"), 
#                        label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf1),
#                        font.label = 12, repel = TRUE,
#                        ellipse = FALSE, ellipse.type = "convex",
#                        ellipse.alpha = 0.2, ellipse.level = 0.95,
#                        mean.point=FALSE,
#                        main = "Clusters1 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
#                        ggtheme = theme_minimal()
# )
# p <- p +  
#   geom_mark_hull(
#     data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor1,
#     aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
#     concavity = 4,
#     expand = unit(2,"mm"),
#     alpha = 0.15,
#     linewidth = 0.05,
#     show.legend = FALSE
#   ) + 
#   scale_shape_manual(values = c(1,1)) +
#   coord_cartesian(
#     xlim = c(-125,0),
#     ylim = c(-80,100))
# p
# 
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf2 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("2","2new"),]
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor2 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("2","2new"),]
# ggpubr::show_point_shapes()
# p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf2, "Dim.1", "Dim.2",
#                        color="clust", size = 5, 
#                        palette = c("#FF0000","#B22222"),
#                        shape = "clust",
#                        point = "point" %in% c("point", "text"), 
#                        label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf2),
#                        font.label = 12, repel = TRUE,
#                        ellipse = FALSE, ellipse.type = "convex",
#                        ellipse.alpha = 0.2, ellipse.level = 0.95,
#                        mean.point=FALSE,
#                        main = "Clusters2 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
#                        ggtheme = theme_minimal()
# )
# p <- p +  
#   geom_mark_hull(
#     data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor2,
#     aes(x = Dim.1, y = Dim.2, group = clust, fill = clust, color=clust),
#     concavity = 4,
#     expand = unit(2,"mm"),
#     alpha = 0.15,
#     linewidth = 0.05,
#     show.legend=FALSE
#   ) + 
#   scale_shape_manual(values = c(2,2)) +
#   coord_cartesian(
#     xlim = c(-125,0),
#     ylim = c(-80,100))
# p
# 
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf3 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("3","3new"),]
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor3 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("3","3new"),]
# ggpubr::show_point_shapes()
# p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf3, "Dim.1", "Dim.2",
#                        color="clust", size = 5, 
#                        palette = c("#00FF00","#228B22"),
#                        shape = "clust",
#                        point = "point" %in% c("point", "text"), 
#                        label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf3),
#                        font.label = 12, repel = TRUE,
#                        ellipse = FALSE, ellipse.type = "convex",
#                        ellipse.alpha = 0.2, ellipse.level = 0.95,
#                        mean.point=FALSE,
#                        main = "Clusters3 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
#                        ggtheme = theme_minimal()
# )
# p <- p +  
#   geom_mark_hull(
#     data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor3,
#     aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
#     concavity = 4,
#     expand = unit(2,"mm"),
#     alpha = 0.15,
#     linewidth = 0.05,
#     show.legend=FALSE
#   ) + 
#   scale_shape_manual(values = c(3,3))+
#   coord_cartesian(
#     xlim = c(-75,50),
#     ylim = c(-40,60))
# p
# 
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf4 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("4","4new"),]
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor4 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("4","4new"),]
# ggpubr::show_point_shapes()
# p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf4, "Dim.1", "Dim.2",
#                        color="clust", size = 5, 
#                        palette = c("#0000FF","#1F3A93"),
#                        shape = "clust",
#                        point = "point" %in% c("point", "text"), 
#                        label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf4),
#                        font.label = 12, repel = TRUE,
#                        ellipse = FALSE, ellipse.type = "convex",
#                        ellipse.alpha = 0.2, ellipse.level = 0.95,
#                        mean.point=FALSE,
#                        main = "Clusters4 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
#                        ggtheme = theme_minimal()
# )
# p <- p +  
#   geom_mark_hull(
#     data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor4,
#     aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
#     concavity = 4,
#     expand = unit(2,"mm"),
#     alpha = 0.15,
#     linewidth = 0.05,
#     show.legend=FALSE
#   ) + 
#   scale_shape_manual(values = c(4,4))+
#   coord_cartesian(
#     xlim = c(-125,100),
#     ylim = c(-80,100))
# p
# 
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf5 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("5","5new"),]
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor5 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("5","5new"),]
# ggpubr::show_point_shapes()
# p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf5, "Dim.1", "Dim.2",
#                        color="clust", size = 5, 
#                        palette = c("#25FDE9","#168A8A"),
#                        shape = "clust",
#                        point = "point" %in% c("point", "text"), 
#                        label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf5),
#                        font.label = 12, repel = TRUE,
#                        ellipse = FALSE, ellipse.type = "convex",
#                        ellipse.alpha = 0.2, ellipse.level = 0.95,
#                        mean.point=FALSE,
#                        main = "Clusters5 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
#                        ggtheme = theme_minimal()
# )
# p <- p +  
#   geom_mark_hull(
#     data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor5,
#     aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
#     concavity = 4,
#     expand = unit(2,"mm"),
#     alpha = 0.15,
#     linewidth = 0.05,
#     show.legend=FALSE
#   ) + 
#   scale_shape_manual(values = c(5,5))+
#   coord_cartesian(
#     xlim = c(-100,80),
#     ylim = c(0,100))
# p
# 
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf6 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("6","6new"),]
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor6 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("6","6new"),]
# ggpubr::show_point_shapes()
# p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf6, "Dim.1", "Dim.2",
#                        color="clust", size = 5, 
#                        palette = c("#DF73FF","#DF73FF"),
#                        shape = "clust",
#                        point = "point" %in% c("point", "text"), 
#                        label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf6),
#                        font.label = 12, repel = TRUE,
#                        ellipse = FALSE, ellipse.type = "convex",
#                        ellipse.alpha = 0.2, ellipse.level = 0.95,
#                        mean.point=FALSE,
#                        main = "Clusters6 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
#                        ggtheme = theme_minimal()
# )
# p <- p +  
#   geom_mark_hull(
#     data = res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor6,
#     aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
#     concavity = 4,
#     expand = unit(2,"mm"),
#     alpha = 0.15,
#     linewidth = 0.05,
#     show.legend=FALSE
#   ) + 
#   scale_shape_manual(values = c(6,6))+
#   coord_cartesian(
#     xlim = c(-125,100),
#     ylim = c(-80,100))
# p
# 
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf7 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("7","7new"),]
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor7 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("7","7new"),]
# ggpubr::show_point_shapes()
# p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf7, "Dim.1", "Dim.2",
#                        color="clust", size = 5, 
#                        palette = c("#9E9E9E","#666666"),
#                        shape = "clust",
#                        point = "point" %in% c("point", "text"), 
#                        label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf7),
#                        font.label = 12, repel = TRUE,
#                        ellipse = FALSE, ellipse.type = "convex",
#                        ellipse.alpha = 0.2, ellipse.level = 0.95,
#                        mean.point=FALSE,
#                        main = "Clusters7 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
#                        ggtheme = theme_minimal()
# )
# p <- p +  
#   geom_mark_hull(
#     data = res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor7,
#     aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
#     concavity = 4,
#     expand = unit(2,"mm"),
#     alpha = 0.15,
#     linewidth = 0.05,
#     show.legend=FALSE
#   ) + 
#   scale_shape_manual(values = c(7,7))+
#   coord_cartesian(
#     xlim = c(0,100),
#     ylim = c(-40,60))
# p
