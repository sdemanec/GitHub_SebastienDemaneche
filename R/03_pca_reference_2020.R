
####################################################################################################
# AUTHOR: Sebastien Demaneche
# PROJECT: DATA INCOMPLETENESS RISK ANALYSIS
#
# SCRIPT: 03_pca_reference_2020.R
# PURPOSE: PCA Calculation - Reference data 2020
#
# VERSION: 2026-12-09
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

# ================================================================================================
# 2. LOAD COUNTRY ANONYMISATION REFERENCE & VALIDATION
# ================================================================================================

DATA_ref2020_PCA <- readRDS(
  file.path(DIR_RESULTS, "DATA_ref2020_PCA.RDS")
)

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

message("Number of individuals: ", nrow(DATA_ref2020_PCA))
message("Number of variables: ", ncol(DATA_ref2020_PCA))

# ================================================================================================
# 3. PCA CALCULATION
# ================================================================================================

message("\nCalculating PCA...")

# Historical parameters preserved
res.pca_DATA_ref2020 <- FactoMineR::PCA(
  DATA_ref2020_PCA,
  scale.unit = PCA_SCALE_UNIT,
  ncp = N_COMPONENTS,
  graph = TRUE,
  quali.sup = QUALITATIVE_VARIABLES
)

message("PCA successfully calculated.")

# ================================================================================================
# 4. SAVE PCA MODEL
# ================================================================================================

save_rds(res.pca_DATA_ref2020,
         file.path(DIR_RESULTS, "DATA_ref2020_resPCA.RDS"))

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
pca_var

ggplot2::ggsave(
  file.path(DIR_FIGURES, "PCA_variables_map.png"),
  plot = pca_var,
  width = 10,
  height = 8,
  dpi = 300
)

# Variables - axes 1 and 2
png(
  file.path(DIR_FIGURES, "PCA_variables_axes12.png"),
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


# Individuals - axes 1 and 2
png(
  file.path(DIR_FIGURES, "PCA_individuals_axes12.png"),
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

print(res.pca_DATA_ref2020cor[order(-res.pca_DATA_ref2020cor$Dim.1),])
print(res.pca_DATA_ref2020cor[order(-res.pca_DATA_ref2020cor$Dim.2),])
     
# Eigenvalues
res.pca_DATA_ref2020eig <- as.data.frame(
  res.pca_DATA_ref2020$eig
)
print(res.pca_DATA_ref2020eig)

# Export correlations
save_csv(res.pca_DATA_ref2020cor,
         file.path(DIR_TABLES, "res.pca_DATA_ref2020cor.csv"),
         row.names = TRUE)

# Export eigenvalues
save_csv(res.pca_DATA_ref2020eig,
         file.path(DIR_TABLES, "res.pca_DATA_ref2020eig.csv"),
         row.names = TRUE)

# ================================================================================================
# 8. END OF SCRIPT
# ================================================================================================

cleanMem()

message("\n============================================")
message(" PCA REFERENCE 2020 - COMPLETED")
message("============================================")
