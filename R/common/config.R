
# ============================================================
# PROJECT : DATA INCOMPLETENESS RISK ANALYSIS
# AUTHOR  : Sebastien Demaneche
# PURPOSE : Reference PCA 2020 and projection of a new year
# VERSION : 2.0.0
# ============================================================

# -------------------------------------------------------------------
# 1. PROJECT PARAMETERS
# -------------------------------------------------------------------

PROJECT_NAME <- "Data Incompleteness Risk Analysis"
PROJECT_AUTHOR <- "Sebastien Demaneche"

REFERENCE_YEAR <- 2020
PROJECTION_YEAR <- 2025

N_COMPONENTS <- 5
N_CLUSTERS <- 7

PCA_SCALE_UNIT <- FALSE

# -------------------------------------------------------------------
# 2. PROJECT DIRECTORIES
# -------------------------------------------------------------------

DIR_CONFIG <- "config"
DIR_R <- "R"
DIR_DATA <- "Data"

DIR_DATA_REFERENCE <- file.path(
  DIR_DATA, "reference_2020"
)

DIR_DATA_NEW <- file.path(
  DIR_DATA, "new_data"
)

DIR_DATA_COUNTRIES <- file.path(
  DIR_DATA, "reference_countries"
)

DIR_OUTPUTS <- "outputs"

DIR_FIGURES <- file.path(
  DIR_OUTPUTS, "figures"
)

DIR_TABLES <- file.path(
  DIR_OUTPUTS, "tables"
)

DIR_RESULTS <- "results"

DIR_RESULTS_REFERENCE <- file.path(
  DIR_RESULTS, "reference_2020"
)

DIR_RESULTS_PROJECTION <- file.path(
  DIR_RESULTS, "projections"
)

DIR_REPORTS <- "reports"

# -------------------------------------------------------------------
# 3. INPUT FILES
# -------------------------------------------------------------------

FILE_COUNTRIES <- file.path(
  DIR_DATA_COUNTRIES,
  "Ref_Transcoding_Countriesanonymised.csv"
)

FILE_REFERENCE <- file.path(
  DIR_DATA_REFERENCE,
  "Perc_of_vessels_complet_basisData2020.csv"
)

FILE_PROJECTION <- file.path(
  DIR_DATA_NEW,
  "Perc_of_vessels_complet_2025.csv"
)

# -------------------------------------------------------------------
# 4. OUTPUT FILES
# -------------------------------------------------------------------

FILE_PCA_REFERENCE <- file.path(
  DIR_RESULTS_REFERENCE,
  "DATA_ref2020_resPCA.RDS"
)

FILE_HCPC_REFERENCE <- file.path(
  DIR_RESULTS_REFERENCE,
  "DATA_ref2020_resHCPC.RDS"
)

FILE_PROJECTION <- file.path(
  DIR_RESULTS_PROJECTION,
  "New_DATA_respredict.RDS"
)

FILE_CLUSTER_REFERENCE <- file.path(
  DIR_RESULTS_REFERENCE,
  "REF_clust_DataRef2020.RDS"
)

# -------------------------------------------------------------------
# 5. PCA VARIABLES
# -------------------------------------------------------------------

PCA_VARIABLES <- c(
  "Year",
  "CL1_ACT", "CL1_1.9", "CL1_10.49",
  "CL1_50.99", "CL1_100.149", "CL1_p150",
  
  "CL2_ACT", "CL2_1.9", "CL2_10.49",
  "CL2_50.99", "CL2_100.149", "CL2_p150",
  
  "CL3_ACT", "CL3_1.9", "CL3_10.49",
  "CL3_50.99", "CL3_100.149", "CL3_p150",
  
  "CL4_ACT", "CL4_1.9", "CL4_10.49",
  "CL4_50.99", "CL4_100.149", "CL4_p150"
)

QUALITATIVE_VARIABLES <- 1

# -------------------------------------------------------------------
# 6. PACKAGES
# -------------------------------------------------------------------

REQUIRED_PACKAGES <- c(
  "lubridate",
  "data.table",
  "FactoMineR",
  "factoextra",
  "ggforce",
  "ggplot2",
  "ggpubr",
  "png",
  "grid"
)

# -------------------------------------------------------------------
# 7. IMPORT PARAMETERS
# -------------------------------------------------------------------

CSV_SEPARATOR <- ";"
CSV_DECIMAL <- "."

# -------------------------------------------------------------------
# 8. GRAPH PARAMETERS
# -------------------------------------------------------------------

PCA_PALETTE <- c(
  "#000000",
  "#FF0000",
  "#00FF00",
  "#0000FF",
  "#25FDE9",
  "#DF73FF",
  "#9E9E9E"
)

# -------------------------------------------------------------------
# 9. REPRODUCIBILITY
# -------------------------------------------------------------------

RANDOM_SEED <- 123

options(
  stringsAsFactors = FALSE
)

# ################################################################################################################
# # Auteur: Sebastien Demaneche
# # MULTIVARITA DATA INCOMPLETENESS RISK ANALYSIS
# # REFERENCE DATA 2020 - NEW DATA projected on the 2020reference
# # Version 20261208
# ################################################################################################################
# 
# 
# library (lubridate)
# library(data.table)
# 
# library(FactoMineR)
# library(factoextra)
# library(ggforce)
# 
# library(png)
# library(grid)