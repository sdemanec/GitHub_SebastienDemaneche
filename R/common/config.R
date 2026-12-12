
# ============================================================
# PROJECT : DATA INCOMPLETENESS RISK ANALYSIS
# AUTHOR  : Sebastien Demaneche
# PURPOSE : Reference PCA 2020 and projection of a new year on the 2020reference
# VERSION : 2.0.0 - 20261209
# ============================================================

# -------------------------------------------------------------------
# 1. PROJECT PARAMETERS
# -------------------------------------------------------------------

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
  DIR_DATA, "Data_ref2020"
)
DIR_DATA_NEW <- file.path(
  DIR_DATA, "New_Data"
)
DIR_REF_COUNTRIESANO <- file.path(
  DIR_DATA, "Ref_Countriesanonymised"
)

DIR_OUTPUTS <- "outputs"
DIR_FIGURES <- file.path(
  DIR_OUTPUTS, "figures"
)
DIR_TABLES <- file.path(
  DIR_OUTPUTS, "tables"
)

DIR_RESULTS <- "Results"

# -------------------------------------------------------------------
# 3. INPUT FILES
# -------------------------------------------------------------------

REF_COUNTRIESANO <- file.path(
  DIR_REF_COUNTRIESANO,
  "Ref_Transcoding_Countriesanonymised.csv"
)

FILE_DATA_REFERENCE <- file.path(
  DIR_DATA_REFERENCE,
  "Perc_of_vessels_complet_basisData2020.csv"
)

FILE_DATA_NEW <- file.path(
  DIR_DATA_NEW,
  "Perc_of_vessels_complet_2025.csv"
)

# -------------------------------------------------------------------
# 4. VARIABLES
# -------------------------------------------------------------------

PCA_VARIABLES <- c(
  "Year",
  "CL1_ACT", "CL1_1-9", "CL1_10-49",
  "CL1_50-99", "CL1_100-149", "CL1_p150",
  
  "CL2_ACT", "CL2_1-9", "CL2_10-49",
  "CL2_50-99", "CL2_100-149", "CL2_p150",
  
  "CL3_ACT", "CL3_1-9", "CL3_10-49",
  "CL3_50-99", "CL3_100-149", "CL3_p150",
  
  "CL4_ACT", "CL4_1-9", "CL4_10-49",
  "CL4_50-99", "CL4_100-149", "CL4_p150"
)

METADATA_VARIABLES <- c(
  "Country_area_ano",
  "Year",
  "Year_max",
  "Scientific_estimates",
  "LSF"
)

QUALITATIVE_VARIABLES <- "Year"

# -------------------------------------------------------------------
# 5. PACKAGES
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
# 6. IMPORT PARAMETERS
# -------------------------------------------------------------------

CSV_SEPARATOR <- ";"
CSV_DECIMAL <- "."

# -------------------------------------------------------------------
# 7. GRAPH PARAMETERS
# -------------------------------------------------------------------

PCA_PALETTE_REF <- c(
  "#000000",
  "#FF0000",
  "#00FF00",
  "#0000FF",
  "#25FDE9",
  "#DF73FF",
  "#9E9E9E"
)

PCA_PALETTE_PROJ <- c(
  "#000000", "#404040",
  "#FF0000", "#B22222",
  "#00FF00", "#228B22",
  "#0000FF", "#1F3A93",
  "#25FDE9", "#168A8A",
  "#DF73FF", "#DF73FF",
  "#9E9E9E", "#666666"
)

PCA_PALETTE_PROJ_CLUST <- list(
  "1" = c("#000000", "#404040"),
  "2" = c("#FF0000", "#B22222"),
  "3" = c("#00FF00", "#228B22"),
  "4" = c("#0000FF", "#1F3A93"),
  "5" = c("#25FDE9", "#168A8A"),
  "6" = c("#DF73FF", "#DF73FF"),
  "7" = c("#9E9E9E", "#666666")
)
