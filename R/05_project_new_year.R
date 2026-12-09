
####################################################################################################
# AUTHOR: Sebastien Demaneche
# PROJECT: MULTIVARIATE DATA INCOMPLETENESS RISK ANALYSIS
#
# SCRIPT: 05_project_new_year.R
# PURPOSE:
#   Project new-year observations (2025) onto the 2020 reference PCA.
#   Assign projected observations to the existing 2020 HCPC clusters.
#
# IMPORTANT:
#   - The reference PCA is NOT recalculated.
#   - Missing values are imputed using 2025 variable means.
#   - New observations inherit the cluster of their corresponding
#     2020 reference country.
#
# VERSION: 2026-12-09
####################################################################################################


# ================================================================================================
# 1. INITIALIZATION
# ================================================================================================

source("./R/common/config.R")
source("./R/common/function.R")

dir.create(PATH_RESULTS, recursive = TRUE, showWarnings = FALSE)
dir.create(PATH_FIGURES, recursive = TRUE, showWarnings = FALSE)
dir.create(PATH_TABLES, recursive = TRUE, showWarnings = FALSE)

message("Starting projection of new-year data...")

# ================================================================================================
# 2. LOAD REFERENCE OBJECTS
# ================================================================================================

res.pca_DATA_ref2020 <- readRDS(
  file.path(PATH_RESULTS, "DATA_ref2020_resPCA.RDS")
)

res.hcpc_DATA_ref2020 <- readRDS(
  file.path(PATH_RESULTS, "DATA_ref2020_resHCPC.RDS")
)

REF_clust_DataRef2020 <- readRDS(
  file.path(PATH_RESULTS, "REF_clust_DataRef2020.RDS")
)

message("Reference PCA and HCPC successfully loaded.")

# ================================================================================================
# 3. LOAD NEW DATA
# ================================================================================================

if (!exists("New_DATA_PCA")) {
  
  stop(
    "New_DATA_PCA not found. Run 02_prepare_newdata_projection.R first."
  )
}

New_DATA_PCA <- as.data.frame(New_DATA_PCA)

if (is.null(rownames(New_DATA_PCA))) {
  stop("New_DATA_PCA must have country identifiers as row names.")
}

if (anyDuplicated(rownames(New_DATA_PCA))) {
  stop("Duplicate country identifiers found in New_DATA_PCA.")
}

# Check variable compatibility with reference PCA

reference_variables <- rownames(res.pca_DATA_ref2020$var$coord)

if (!all(reference_variables %in% colnames(New_DATA_PCA))) {
  stop("New data do not contain all reference PCA variables.")
}

New_DATA_PCA <- New_DATA_PCA[, reference_variables, drop = FALSE]

# ================================================================================================
# 4. MISSING VALUE IMPUTATION
# ================================================================================================

message("Imputing missing values using 2025 variable means...")

imputation_report <- data.frame(
  Variable = colnames(New_DATA_PCA),
  Missing_before = colSums(is.na(New_DATA_PCA)),
  Mean_2025 = NA_real_,
  Missing_after = NA_integer_
)

for (var in colnames(New_DATA_PCA)) {
  
  missing_index <- is.na(New_DATA_PCA[[var]])
  
  if (any(missing_index)) {
    
    mean_2025 <- mean(New_DATA_PCA[[var]], na.rm = TRUE)
    
    if (!is.finite(mean_2025)) {
      stop(
        paste(
          "Cannot impute variable:",
          var,
          "- all observations are missing."
        )
      )
    }
    
    New_DATA_PCA[[var]][missing_index] <- mean_2025
  }
  
  imputation_report$Mean_2025[
    imputation_report$Variable == var
  ] <- mean(New_DATA_PCA[[var]], na.rm = TRUE)
  
  imputation_report$Missing_after[
    imputation_report$Variable == var
  ] <- sum(is.na(New_DATA_PCA[[var]]))
}

if (anyNA(New_DATA_PCA)) {
  stop("Missing values remain after imputation.")
}

write.csv(
  imputation_report,
  file.path(PATH_TABLES, "2025_imputation_control.csv"),
  row.names = FALSE
)

# ================================================================================================
# 5. PROJECT NEW DATA ON REFERENCE PCA 2020
# ================================================================================================

message("Projecting 2025 observations onto reference PCA 2020...")

res.predict_New_DATA <- predict(
  res.pca_DATA_ref2020,
  newdata = New_DATA_PCA
)

saveRDS(
  res.predict_New_DATA,
  file.path(PATH_RESULTS, "New_DATA_respredict.RDS")
)

# Extract projected coordinates

res.predict_New_DATA_cor <- as.data.frame(
  res.predict_New_DATA$coord
)

res.predict_New_DATA_cor$Country_area <- rownames(
  res.predict_New_DATA_cor
)

write.csv(
  res.predict_New_DATA_cor,
  file.path(PATH_TABLES, "2025_PCA_coordinates.csv"),
  row.names = FALSE
)


# ================================================================================================
# 6. MATCH NEW OBSERVATIONS WITH REFERENCE CLUSTERS
# ================================================================================================

message("Matching projected observations with reference clusters...")

# Special correspondence rules from original script

special_names <- c(
  "C10_MBS" = "C10_MBS_S1",
  "C5_NAO"  = "C5_NAO_S1",
  "C8_MBS"  = "C8_MBS_S1"
)

country_original <- res.predict_New_DATA_cor$Country_area

country_matching <- ifelse(
  country_original %in% names(special_names),
  unname(special_names[country_original]),
  country_original
)

res.predict_New_DATA_cor$Country_area_matching <- country_matching

# Reference cluster attribution

cluster_reference <- REF_clust_DataRef2020[
  ,
  c("Country_area", "clust")
]

res.predict_New_DATA_cor$Country_area_matching <- as.character(
  res.predict_New_DATA_cor$Country_area_matching
)

cluster_reference$Country_area <- as.character(
  cluster_reference$Country_area
)

res.predict_New_DATA_cor <- merge(
  res.predict_New_DATA_cor,
  cluster_reference,
  by.x = "Country_area_matching",
  by.y = "Country_area",
  all.x = TRUE,
  sort = FALSE
)

# Restore original country identifiers

res.predict_New_DATA_cor$Country_area <- country_original[
  match(
    res.predict_New_DATA_cor$Country_area_matching,
    country_matching
  )
]

# Unmatched observations are identified as X

res.predict_New_DATA_cor$clust <- as.character(
  res.predict_New_DATA_cor$clust
)

res.predict_New_DATA_cor$clust[
  is.na(res.predict_New_DATA_cor$clust)
] <- "X"

# Identify projected observations

res.predict_New_DATA_cor$clust <- paste0(
  res.predict_New_DATA_cor$clust,
  "new"
)

rownames(res.predict_New_DATA_cor) <- paste0(
  res.predict_New_DATA_cor$Country_area,
  "new"
)

res.predict_New_DATA_cor <- res.predict_New_DATA_cor[
  ,
  c("Dim.1", "Dim.2", "Dim.3", "Dim.4", "Dim.5",
    "Country_area", "clust")
]

write.csv(
  res.predict_New_DATA_cor,
  file.path(PATH_TABLES, "2025_cluster_attribution.csv"),
  row.names = FALSE
)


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

# Combine projected individuals and centroids

res.predict_New_DATA_corf <- rbind(
  projected_individuals,
  res.predict_New_DATA_corclust
)

res.predict_New_DATA_corf <- res.predict_New_DATA_corf[
  order(res.predict_New_DATA_corf$clust),
]

saveRDS(
  res.predict_New_DATA_corf,
  file.path(PATH_RESULTS, "2025_projected_clusters.RDS")
)


# ================================================================================================
# 8. COMBINE REFERENCE AND PROJECTED DATA
# ================================================================================================

message("Combining reference and projected observations...")

reference_coordinates <- res.hcpc_DATA_ref2020$call$X

reference_coordinates <- as.data.frame(
  reference_coordinates
)

reference_coordinates <- reference_coordinates[
  ,
  c("Dim.1", "Dim.2", "Dim.3", "Dim.4", "Dim.5", "clust")
]

reference_coordinates$clust <- as.character(
  reference_coordinates$clust
)

reference_coordinates$Country_area <- rownames(
  reference_coordinates
)

reference_final <- reference_coordinates[
  ,
  c("Dim.1", "Dim.2", "Dim.3", "Dim.4", "Dim.5", "clust")
]

# Remove unidentified new observations from comparison plots

projected_final <- res.predict_New_DATA_corf[
  res.predict_New_DATA_corf$clust != "Xnew",
]

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf <- rbind(
  reference_final,
  projected_final
)

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf <- (
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
    order(
      res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust
    ),
  ]
)

saveRDS(
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf,
  file.path(PATH_RESULTS, "2020_2025_PCA_cluster_comparison.RDS")
)


# ================================================================================================
# 9. GRAPHICAL COMPARISON
# ================================================================================================

message("Generating comparison figures...")

comparison_data <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf

comparison_individuals <- comparison_data[
  !comparison_data$clust %in% paste0(1:7, "new"),
]

# Remove centroids from hull calculation

comparison_hulls <- reference_final

comparison_palette <- c(
  "#000000", "#404040",
  "#FF0000", "#B22222",
  "#00FF00", "#228B22",
  "#0000FF", "#1F3A93",
  "#25FDE9", "#168A8A",
  "#DF73FF", "#9E9E9E",
  "#666666"
)

# General cluster map

p_all <- ggpubr::ggscatter(
  comparison_data,
  "Dim.1",
  "Dim.2",
  color = "clust",
  size = 5,
  palette = comparison_palette,
  shape = "clust",
  label = rownames(comparison_data),
  font.label = 12,
  repel = TRUE,
  ellipse = FALSE,
  mean.point = FALSE,
  main = "Clusters map: reference 2020 and projected 2025",
  xlab = "Dim1 (36.2%)",
  ylab = "Dim2 (15.5%)",
  ggtheme = ggplot2::theme_minimal()
)

p_all <- p_all +
  ggforce::geom_mark_hull(
    data = comparison_hulls,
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
  file.path(PATH_FIGURES, "2020_2025_clusters_comparison.png"),
  plot = p_all,
  width = 12,
  height = 10,
  dpi = 150
)

print(p_all)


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
# 11. CONTROL REPORT
# ================================================================================================

control_report <- list(
  projection_year = 2025,
  reference_year = 2020,
  number_new_observations = nrow(New_DATA_PCA),
  number_missing_before_imputation = sum(imputation_report$Missing_before),
  number_missing_after_imputation = sum(is.na(New_DATA_PCA)),
  number_projected_observations = nrow(res.predict_New_DATA_cor),
  number_unassigned_clusters = sum(
    res.predict_New_DATA_cor$clust == "Xnew"
  ),
  cluster_distribution = table(
    res.predict_New_DATA_cor$clust
  ),
  reference_cluster_distribution = table(
    REF_clust_DataRef2020$clust
  )
)

saveRDS(
  control_report,
  file.path(PATH_RESULTS, "2025_projection_control_report.RDS")
)

capture.output(
  control_report,
  file = file.path(PATH_TABLES, "2025_projection_control_report.txt")
)

write.csv(
  as.data.frame(table(res.predict_New_DATA_cor$clust)),
  file.path(PATH_TABLES, "2025_cluster_distribution.csv"),
  row.names = FALSE
)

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

# #### Missing value imputation
# head(New_DATA_PCA)
# head(New_DATA_PCA[is.na(New_DATA_PCA$CL1_1.9),]) 
# Mean_ref <- colMeans(New_DATA_PCA,na.rm=TRUE)
# 
# for (var in
# c("CL1_ACT","CL1_1.9","CL1_10.49","CL1_50.99","CL1_100.149","CL1_p150",
# "CL2_ACT","CL2_1.9","CL2_10.49","CL2_50.99","CL2_100.149","CL2_p150",
# "CL3_ACT","CL3_1.9","CL3_10.49","CL3_50.99","CL3_100.149","CL3_p150",
#               "CL4_ACT","CL4_1.9","CL4_10.49","CL4_50.99","CL4_100.149","CL4_p150")) {
#   New_DATA_PCA[[var]][is.na(New_DATA_PCA[[var]])] <- Mean_ref[var]
# }
# head(New_DATA_PCA)
# head(New_DATA_PCA[is.na(New_DATA_PCA$CL1_1.9),])
# ####################################################################################
# 
# #### PREDICTION New DATA projection - REFERENCE 2020 DATA
# res.predict_New_DATA <- predict(res.pca_DATA_ref2020, newdata = New_DATA_PCA)
# res.predict_New_DATA
# saveRDS(res.predict_New_DATA,"./Results/New_DATA_respredict.RDS")
# 
# ### Coordinates New Data
# head(res.predict_New_DATA$coord)
# dim(res.predict_New_DATA$coord)
# res.predict_New_DATA_cor <- data.frame(res.predict_New_DATA$coord)
# head(res.predict_New_DATA_cor)
# res.predict_New_DATA_cor$Country_area <- row.names(res.predict_New_DATA_cor)
# head(res.predict_New_DATA_cor)
# 
# #### LINK Country_area New Data into Clust of Data reference 2020 -same link between Country area <-> Clust
# table(res.predict_New_DATA_cor$Country_area)
# table(REF_clust_DataRef2020$Country_area)
# 
# # Specific Data 2025 to have more link into a Cluster
# res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C10_MBS",]$Country_area <- "C10_MBS_S1"
# res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C5_NAO",]$Country_area <- "C5_NAO_S1"
# res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C8_MBS",]$Country_area <- "C8_MBS_S1"
# table(res.predict_New_DATA_cor$Country_area)
# table(REF_clust_DataRef2020$Country_area)
# ##############################################
# 
# res.predict_New_DATA_cor <- merge(res.predict_New_DATA_cor,REF_clust_DataRef2020,by=c("Country_area"),all.x=TRUE)
# head(res.predict_New_DATA_cor)
# 
# # Specific Data 2025 to have more link into a Cluster
# res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C10_MBS_S1",]$Country_area <- "C10_MBS"
# res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C5_NAO_S1",]$Country_area <- "C5_NAO"
# res.predict_New_DATA_cor[res.predict_New_DATA_cor$Country_area == "C8_MBS_S1",]$Country_area <- "C8_MBS"
# table(res.predict_New_DATA_cor$Country_area)
# table(REF_clust_DataRef2020$Country_area)
# ##############################################
# 
# res.predict_New_DATA_cor$clust <- as.character(res.predict_New_DATA_cor$clust)
# res.predict_New_DATA_cor[is.na(res.predict_New_DATA_cor$clust),]$clust <- "X"
# res.predict_New_DATA_cor$clust <- paste(as.character(res.predict_New_DATA_cor$clust),"new",sep="")
# table(res.predict_New_DATA_cor$clust)
# head(res.predict_New_DATA_cor)
# table(res.predict_New_DATA_cor$clust)
# row.names(res.predict_New_DATA_cor) <- paste(res.predict_New_DATA_cor$Country_area,"new",sep="")
# res.predict_New_DATA_cor <- res.predict_New_DATA_cor[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]
# head(res.predict_New_DATA_cor)
# table(res.predict_New_DATA_cor$clust)
# 
# INTER <- data.table(res.predict_New_DATA_cor)
# table(INTER$clust)
# res.predict_New_DATA_corclust <- INTER[,.(Dim.1=mean(Dim.1,na.rm=TRUE),Dim.2=mean(Dim.2,na.rm=TRUE),Dim.3=mean(Dim.3,na.rm=TRUE),
#                            Dim.4=mean(Dim.4,na.rm=TRUE),Dim.5=mean(Dim.5,na.rm=TRUE)),(clust)]
# res.predict_New_DATA_corclust <- res.predict_New_DATA_corclust[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]
# res.predict_New_DATA_corclust <- data.frame(res.predict_New_DATA_corclust)
# res.predict_New_DATA_corclust <- res.predict_New_DATA_corclust[order(res.predict_New_DATA_corclust$clust),]
# dim(res.predict_New_DATA_corclust)
# row.names(res.predict_New_DATA_corclust) <- res.predict_New_DATA_corclust$clust
# res.predict_New_DATA_corclust
# table(res.predict_New_DATA_corclust$clust)
# head(res.predict_New_DATA_corclust)
# dim(res.predict_New_DATA_corclust)
# 
# colnames(res.predict_New_DATA_cor)
# colnames(res.predict_New_DATA_corclust)
# res.predict_New_DATA_corf <- rbind(res.predict_New_DATA_cor,res.predict_New_DATA_corclust)
# res.predict_New_DATA_corf <- res.predict_New_DATA_corf[order(res.predict_New_DATA_corf$clust),]
# table(res.predict_New_DATA_corf$clust)
# head(res.predict_New_DATA_corf)
# 
# colnames(res.predict_New_DATA_corf)
# colnames(res.hcpc_DATA_ref2020_corf)
# head(res.predict_New_DATA_corf)
# head(res.hcpc_DATA_ref2020_corf)
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf <- rbind(res.hcpc_DATA_ref2020_corf,res.predict_New_DATA_corf)
# head(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf)
# table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust)
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[order(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust),]
# head(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf)
# table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust)
# 
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$Country_area <- row.names(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor)
# head(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor)
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor <- 
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
#     !(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$Country_area %in% 
#       c("1","2","3","4","5","6","7","1new","2new","3new","4new","5new","6new","7new","Xnew")),]
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor <- 
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[,c("Dim.1","Dim.2","Dim.3","Dim.4","Dim.5","clust")]
# 
# table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust)
# table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust)
# head(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor)
# head(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf)
# 
# #### figures 
# table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust)
# table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust)
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust <- as.character(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust)
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust <- as.character(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust)
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf <- 
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
#     !(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("Xnew")),]
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor <- 
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
#     !(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("Xnew")),]
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf <-
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
#     order(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust),]
# res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor <-
#   res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
#     order(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust),]
# table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust)
# table(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust)
# 
# 
# ggpubr::show_point_shapes()
# p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf, "Dim.1", "Dim.2",
#                        color="clust", size = 5, 
#                        palette = c("#000000","#404040","#FF0000","#B22222","#00FF00","#228B22",
#                                    "#0000FF","#1F3A93","#25FDE9","#168A8A","#DF73FF", "#9E9E9E","#666666"),
#                        shape = "clust",
#                        point = "point" %in% c("point", "text"), 
#                        label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf),
#                        font.label = 12, repel = TRUE,
#                        ellipse = FALSE, ellipse.type = "convex",
#                        ellipse.alpha = 0.2, ellipse.level = 0.95,
#                        mean.point=FALSE,
#                        main = "Clusters map init & new", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
#                        ggtheme = theme_minimal()
# )
# p <- p +  
#   geom_mark_hull(
#     data = res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor,
#     aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
#     concavity = 4,
#     expand = unit(2,"mm"),
#     alpha = 0.15,
#     linewidth = 0.05,
#     show.legend = FALSE
#   ) + 
#   scale_shape_manual(values = c(1,1,2,2,3,3,4,4,5,5,6,7,7,8,8)) +
#   coord_cartesian(
#     xlim = c(-125,100),
#     ylim = c(-80,100))
# p

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf1 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("1","1new"),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor1 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("1","1new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf1, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#000000","#404040"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf1),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters1 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor1,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend = FALSE
  ) + 
  scale_shape_manual(values = c(1,1)) +
  coord_cartesian(
    xlim = c(-125,0),
    ylim = c(-80,100))
p

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf2 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("2","2new"),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor2 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("2","2new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf2, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#FF0000","#B22222"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf2),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters2 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor2,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust, color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend=FALSE
  ) + 
  scale_shape_manual(values = c(2,2)) +
  coord_cartesian(
    xlim = c(-125,0),
    ylim = c(-80,100))
p

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf3 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("3","3new"),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor3 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("3","3new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf3, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#00FF00","#228B22"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf3),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters3 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor3,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend=FALSE
  ) + 
  scale_shape_manual(values = c(3,3))+
  coord_cartesian(
    xlim = c(-75,50),
    ylim = c(-40,60))
p

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf4 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("4","4new"),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor4 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("4","4new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf4, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#0000FF","#1F3A93"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf4),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters4 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor4,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend=FALSE
  ) + 
  scale_shape_manual(values = c(4,4))+
  coord_cartesian(
    xlim = c(-125,100),
    ylim = c(-80,100))
p

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf5 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("5","5new"),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor5 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("5","5new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf5, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#25FDE9","#168A8A"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf5),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters5 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data=res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor5,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend=FALSE
  ) + 
  scale_shape_manual(values = c(5,5))+
  coord_cartesian(
    xlim = c(-100,80),
    ylim = c(0,100))
p

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf6 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("6","6new"),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor6 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("6","6new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf6, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#DF73FF","#DF73FF"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf6),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters6 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data = res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor6,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend=FALSE
  ) + 
  scale_shape_manual(values = c(6,6))+
  coord_cartesian(
    xlim = c(-125,100),
    ylim = c(-80,100))
p

res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf7 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf$clust %in% c("7","7new"),]
res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor7 <- res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor[
  res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor$clust %in% c("7","7new"),]
ggpubr::show_point_shapes()
p <- ggpubr::ggscatter(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf7, "Dim.1", "Dim.2",
                       color="clust", size = 5, 
                       palette = c("#9E9E9E","#666666"),
                       shape = "clust",
                       point = "point" %in% c("point", "text"), 
                       label = rownames(res.hcpc_DATA_ref2020_vs_res.predict_New_Data_corf7),
                       font.label = 12, repel = TRUE,
                       ellipse = FALSE, ellipse.type = "convex",
                       ellipse.alpha = 0.2, ellipse.level = 0.95,
                       mean.point=FALSE,
                       main = "Clusters7 map", xlab = "Dim1 (36.2%)", ylab = "Dim2 (15.5%)",
                       ggtheme = theme_minimal()
)
p <- p +  
  geom_mark_hull(
    data = res.hcpc_DATA_ref2020_vs_res.predict_New_Data_cor7,
    aes(x = Dim.1, y = Dim.2, group = clust, fill = clust,color=clust),
    concavity = 4,
    expand = unit(2,"mm"),
    alpha = 0.15,
    linewidth = 0.05,
    show.legend=FALSE
  ) + 
  scale_shape_manual(values = c(7,7))+
  coord_cartesian(
    xlim = c(0,100),
    ylim = c(-40,60))
p
