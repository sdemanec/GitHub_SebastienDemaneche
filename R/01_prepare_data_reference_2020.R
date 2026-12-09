
####################################################################################################
# AUTHOR: Sebastien Demaneche
# PROJECT: DATA INCOMPLETENESS RISK ANALYSIS
#
# SCRIPT: 01_prepare_data_reference_2020.R
# PURPOSE: Prepare reference dataset 2020 for PCA.
#
# VERSION: 2026-12-09
####################################################################################################

# ================================================================================================
# 1. INITIALIZATION
# ================================================================================================

source("./R/common/config.R")
source("./R/common/function.R")

message("Preparing reference data 2020...")

# ================================================================================================
# 2. LOAD COUNTRY ANONYMISATION REFERENCE
# ================================================================================================

REF_TRSC_countriesano <- readRDS(
  file.path(DIR_RESULTS, "REF_TRSC_countriesano.RDS")
)

# ================================================================================================
# 3. READ REFERENCE DATA 2020
# ================================================================================================

DATA_ref2020 <- read_csv(FILE_REFERENCE)
print(head(DATA_ref2020))
message("2020Reference Dataset Dimensions: ", paste(dim(DATA_ref2020), collapse = " x "))

# ================================================================================================
# 4. VALIDATE INPUT DATA
# ================================================================================================

check_required_columns (DATA_ref2020,c("Country_area",
                                       "Year",
                                       "Year_max",
                                       "Scientific_estimates",
                                       "LSF",
                                       PCA_VARIABLES[-1]),
                        data_name = "Reference Data 2020")

# Check original country identifiers

if (anyNA(DATA_ref2020$Country_area)) {
  stop("Missing Country_area identifiers in reference data 2020.")
}

if (anyDuplicated(DATA_ref2020$Country_area)) {
  stop("Duplicate Country_area identifiers in reference data 2020.")
}

# ================================================================================================
# 5. MERGE WITH ANONYMISED COUNTRY REFERENCE
# ================================================================================================

DATA_ref2020 <- anonymise_countries(DATA_ref2020,REF_TRSC_countriesano)
print(head(DATA_ref2020))

# ================================================================================================
# 6. SELECT AND ORDER VARIABLES
# ================================================================================================

DATA_ref2020 <- prepare_country_data(DATA_ref2020)
print(head(DATA_ref2020))

# ================================================================================================
# 7. PREPARE PCA DATASET
# ================================================================================================

DATA_ref2020_PCA <- prepare_pca_data(DATA_ref2020)
print(head(DATA_ref2020_PCA))

# ================================================================================================
# 8. DATA TYPE AND MISSING VALUE CONTROLS
# ================================================================================================

check_pca_data (DATA_ref2020_PCA)

# ================================================================================================
# 9. SAVE PREPARED DATA
# ================================================================================================

saveRDS(
  DATA_ref2020,
  file.path(DIR_RESULTS, "DATA_ref2020_prepared.RDS")
)

saveRDS(
  DATA_ref2020_PCA,
  file.path(DIR_RESULTS, "DATA_ref2020_PCA.RDS")
)

write.csv(
  DATA_ref2020,
  file.path(DIR_TABLES, "DATA_ref2020_prepared.csv"),
  row.names = FALSE
)

write.csv(
  DATA_ref2020_PCA,
  file.path(DIR_TABLES, "DATA_ref2020_PCA.csv"),
  row.names = TRUE
)

# ================================================================================================
# 10. FINALIZATION
# ================================================================================================

message("Reference dataset 2020 successfully prepared.")
message("Individuals: ", nrow(DATA_ref2020_PCA))
message("PCA variables: ", ncol(DATA_ref2020_PCA))
message("Missing values: ", sum(is.na(DATA_ref2020_PCA)))

cleanMem()