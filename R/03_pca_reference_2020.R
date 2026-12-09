

####################################################################################################
# 03_pca_reference_2020.R
#
# PROJECT  : MULTIVARIATE DATA INCOMPLETENESS RISK ANALYSIS
# PURPOSE  : PCA calculation - Reference data 2020
# AUTHOR   : Sebastien Demaneche
# VERSION  : 2.0.0
#
# DESCRIPTION:
#   Calculate the reference PCA using 2020 data.
#   Save PCA model, figures and statistical tables.
#
# IMPORTANT:
#   PCA parameters are deliberately unchanged to preserve reproducibility.
####################################################################################################


# ================================================================================================
# 1. INITIALISATION
# ================================================================================================

message("\n============================================")
message(" PCA REFERENCE 2020 - START")
message("============================================")

# Load project configuration and functions
source("./R/common/config.R")
source("./R/common/function.R")

# Create output directories
dir.create("./Results", recursive = TRUE, showWarnings = FALSE)
dir.create("./Outputs/Figures", recursive = TRUE, showWarnings = FALSE)
dir.create("./Outputs/Tables", recursive = TRUE, showWarnings = FALSE)
dir.create("./control", recursive = TRUE, showWarnings = FALSE)


# ================================================================================================
# 2. DATA VALIDATION
# ================================================================================================

if (!exists("DATA_ref2020_PCA")) {
  stop("DATA_ref2020_PCA is missing. Run 01_prepare_data_reference_2020.R first.")
}

if (!is.data.frame(DATA_ref2020_PCA)) {
  stop("DATA_ref2020_PCA must be a data.frame.")
}

if (nrow(DATA_ref2020_PCA) == 0) {
  stop("Reference dataset is empty.")
}

if (anyDuplicated(rownames(DATA_ref2020_PCA))) {
  stop("Duplicate individual identifiers detected.")
}

if (anyDuplicated(colnames(DATA_ref2020_PCA))) {
  stop("Duplicate variable names detected.")
}

if (anyNA(DATA_ref2020_PCA)) {
  stop("Missing values detected in reference PCA data.")
}

if (!is.numeric(DATA_ref2020_PCA$Year)) {
  stop("Year must remain numeric or be explicitly converted before PCA.")
}

message("Number of individuals: ", nrow(DATA_ref2020_PCA))
message("Number of variables: ", ncol(DATA_ref2020_PCA))


# ================================================================================================
# 3. PCA CALCULATION
# ================================================================================================

message("\nCalculating PCA...")

# Historical parameters preserved
res.pca_DATA_ref2020 <- FactoMineR::PCA(
  DATA_ref2020_PCA,
  scale.unit = FALSE,
  ncp = 5,
  graph = FALSE,
  quali.sup = 1
)

message("PCA successfully calculated.")

# ================================================================================================
# 4. SAVE PCA MODEL
# ================================================================================================

saveRDS(
  res.pca_DATA_ref2020,
  "./Results/DATA_ref2020_resPCA.RDS"
)

message("PCA model saved.")

# ================================================================================================
# 5. PCA FIGURES
# ================================================================================================

message("\nGenerating PCA figures...")

# Variables factor map
pca_var <- factoextra::fviz_pca_var(
  res.pca_DATA_ref2020,
  title = "Variables factor map (PCA)"
)

ggplot2::ggsave(
  "./Outputs/Figures/PCA_variables_map.png",
  plot = pca_var,
  width = 10,
  height = 8,
  dpi = 300
)

# Variables - axes 1 and 2
png(
  "./Outputs/Figures/PCA_variables_axes12.png",
  width = 1200,
  height = 1000,
  res = 150
)

plot(
  res.pca_DATA_ref2020,
  axes = c(1, 2),
  choix = "var",
  lim.cos2.var = 0.02
)

dev.off()


# Variables - axes 1 and 3
png(
  "./Outputs/Figures/PCA_variables_axes13.png",
  width = 1200,
  height = 1000,
  res = 150
)

plot(
  res.pca_DATA_ref2020,
  axes = c(1, 3),
  choix = "var",
  lim.cos2.var = 0
)

dev.off()

# Individuals - axes 1 and 2
png(
  "./Outputs/Figures/PCA_individuals_axes12.png",
  width = 1200,
  height = 1000,
  res = 150
)

plot(
  res.pca_DATA_ref2020,
  axes = c(1, 2),
  choix = "ind",
  lim.cos2.var = 0
)

dev.off()


# ================================================================================================
# 6. PCA STATISTICAL TABLES
# ================================================================================================

message("\nExporting PCA tables...")

# Variable correlations
res.pca_DATA_ref2020cor <- as.data.frame(
  res.pca_DATA_ref2020$var$cor
)

# Eigenvalues
res.pca_DATA_ref2020eig <- as.data.frame(
  res.pca_DATA_ref2020$eig
)

# Export correlations
write.csv2(
  res.pca_DATA_ref2020cor,
  "./Outputs/Tables/PCA_reference_2020_correlations.csv",
  row.names = TRUE
)

# Export eigenvalues
write.csv2(
  res.pca_DATA_ref2020eig,
  "./Outputs/Tables/PCA_reference_2020_eigenvalues.csv",
  row.names = TRUE
)

# Correlations sorted by dimensions
for (dimension in paste0("Dim.", 1:3)) {
  
  if (dimension %in% colnames(res.pca_DATA_ref2020cor)) {
    
    sorted_cor <- res.pca_DATA_ref2020cor[
      order(
        res.pca_DATA_ref2020cor[[dimension]],
        decreasing = TRUE
      ),
      ,
      drop = FALSE
    ]
    
    write.csv2(
      sorted_cor,
      paste0(
        "./Outputs/Tables/PCA_reference_2020_correlations_",
        dimension,
        ".csv"
      ),
      row.names = TRUE
    )
  }
}


# ================================================================================================
# 7. CONTROL REPORT
# ================================================================================================

pca_control <- data.frame(
  Indicator = c(
    "Number of individuals",
    "Number of variables",
    "Number of principal components",
    "Scale unit",
    "Supplementary qualitative variable",
    "Missing values"
  ),
  Value = c(
    nrow(DATA_ref2020_PCA),
    ncol(DATA_ref2020_PCA),
    5,
    FALSE,
    "Year",
    sum(is.na(DATA_ref2020_PCA))
  )
)

write.csv2(
  pca_control,
  "./_control/PCA_reference_2020_control.csv",
  row.names = FALSE
)


# ================================================================================================
# 8. END OF SCRIPT
# ================================================================================================

cleanMem()

message("\n============================================")
message(" PCA REFERENCE 2020 - COMPLETED")
message("============================================")

# ### PCA DATA_ref2020 & sauvegarde
# head(DATA_ref2020_PCA)
# dim(DATA_ref2020_PCA)
# colnames(DATA_ref2020_PCA)
# res.pca_DATA_ref2020 = PCA(DATA_ref2020_PCA,scale.unit=F,ncp=5,graph=T,
#                      quali.sup=c(1))
# saveRDS(res.pca_DATA_ref2020,"./Results/DATA_ref2020_resPCA.RDS")
# 
# ### FIGURES RESULTS PCA DATA_ref2020
# fviz_pca_var <- fviz_pca_var(res.pca_DATA_ref2020,
#              title = "Variables factor map (PCA)")
# fviz_pca_var
# plot.PCA_axes12 <- plot.PCA(res.pca_DATA_ref2020, axes=c(1,2), choix="var",lim.cos2.var = 0.02)
# plot.PCA_axes12
# plot.PCA_axes13 <- plot.PCA(res.pca_DATA_ref2020, axes=c(1,3), choix="var",lim.cos2.var = 0)
# plot.PCA_axes13
# plot.PCA_ind <- plot.PCA(res.pca_DATA_ref2020, axes=c(1,2), choix="ind",lim.cos2.var = 0)
# plot.PCA_ind
# 
# ### TABLES RESULTS PCA DATA_ref2020
# res.pca_DATA_ref2020cor <- data.frame(res.pca_DATA_ref2020$var$cor)
# head(res.pca_DATA_ref2020cor)
# res.pca_DATA_ref2020cor[order(-res.pca_DATA_ref2020cor$Dim.1),]
# res.pca_DATA_ref2020cor[order(-res.pca_DATA_ref2020cor$Dim.2),]
# res.pca_DATA_ref2020cor[order(-res.pca_DATA_ref2020cor$Dim.3),]
# res.pca_DATA_ref2020eig <- data.frame(res.pca_DATA_ref2020$eig)
# res.pca_DATA_ref2020eig
